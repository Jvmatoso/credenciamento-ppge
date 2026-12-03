# Carrega só a lógica que não depende de Shiny.
raiz <- testthat::test_path("..", "..")
for (f in c("config.R", "aliases.R", "lattes.R", "match.R", "regras.R", "captcha.R")) {
  source(file.path(raiz, "R", f), encoding = "UTF-8")
}
