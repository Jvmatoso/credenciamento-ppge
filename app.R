# Credenciamento Docente PPGE: só junta UI + server.
# Os arquivos em R/ são carregados automaticamente pelo Shiny.

library(shiny)
library(bslib)
library(shinymanager)

options(shiny.maxRequestSize = CONFIG$upload_max_mb * 1024^2)

# Base do SJR (notas, revistas, ISSN) na memória, lida uma vez ao subir.
BASE_SJR <- carregar_base_sjr()

# Login único: credenciais vêm de APP_USUARIO e APP_SENHA (.Renviron ou secrets).
credenciais <- local({
  usuario <- Sys.getenv("APP_USUARIO")
  senha   <- Sys.getenv("APP_SENHA")
  if (!nzchar(usuario) || !nzchar(senha)) {
    stop("Defina APP_USUARIO e APP_SENHA no .Renviron ou nos secrets da hospedagem.")
  }
  data.frame(
    user = usuario,
    password = scrypt::hashPassword(senha),
    is_hashed_password = TRUE,
    stringsAsFactors = FALSE
  )
})

# app.sqlite: baixa do repositório privado no GitHub (se configurado) e cria
# as tabelas. SYNC fica NULL quando a sincronização está desligada.
SYNC <- iniciar_app_db(CONFIG$app_db)
persistir <- function(docente, resultado) {
  registrar_avaliacao(docente, resultado, CONFIG$app_db, SYNC)
}

ui <- page_navbar(
  title = "Credenciamento Docente PPGE",
  theme = bs_theme(version = 5),
  nav_panel("Avaliar",       mod_avaliar_ui("avaliar")),
  nav_panel("Buscar",        mod_buscar_ui("buscar")),
  nav_panel("Onde publicar", mod_onde_publicar_ui("onde_publicar")),
  nav_panel("Tutorial",      mod_tutorial_ui("tutorial"))
)

server <- function(input, output, session) {
  secure_server(check_credentials = check_credentials(credenciais))
  avaliacao <- mod_avaliar_server("avaliar", BASE_SJR, persistir)
  mod_buscar_server("buscar", BASE_SJR)
  mod_onde_publicar_server("onde_publicar", BASE_SJR, avaliacao)
  mod_tutorial_server("tutorial")
}

shinyApp(secure_app(ui, language = "pt-BR"), server)
