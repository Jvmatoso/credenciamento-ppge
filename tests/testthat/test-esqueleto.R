# Testes do esqueleto: o app existe, carrega e exige as credenciais.
# Usa só credenciais fictícias, definidas para o próprio teste.

raiz_app <- normalizePath(testthat::test_path("..", ".."))

carregar_app <- function() {
  env <- new.env(parent = globalenv())
  for (f in list.files(file.path(raiz_app, "R"), "\\.R$", full.names = TRUE)) {
    sys.source(f, envir = env, keep.source = FALSE)
  }
  source(file.path(raiz_app, "app.R"), local = env, encoding = "UTF-8")$value
}

test_that("CONFIG existe e é uma lista", {
  expect_true(exists("CONFIG"))
  expect_type(CONFIG, "list")
})

test_that("app.R existe e vira um shiny.appobj", {
  expect_true(file.exists(file.path(raiz_app, "app.R")))
  withr::local_envvar(APP_USUARIO = "usuario_teste", APP_SENHA = "senha_teste",
                      APP_DB = withr::local_tempfile(fileext = ".sqlite"),
                      APP_GITHUB_TOKEN = NA, APP_GITHUB_REPO = NA)
  expect_s3_class(shiny::shinyAppFile(file.path(raiz_app, "app.R")), "shiny.appobj")
  expect_s3_class(carregar_app(), "shiny.appobj")
})

test_that("app.R para sem APP_USUARIO/APP_SENHA", {
  withr::local_envvar(APP_USUARIO = NA, APP_SENHA = NA)
  expect_error(carregar_app(), "APP_USUARIO")
})
