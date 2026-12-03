# Módulo da aba "Buscar": nota de uma revista pelo nome ou ISSN.

mod_buscar_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::card(
    bslib::card_header("Buscar revista"),
    shiny::p("Digite o nome da revista (ou parte dele) ou o ISSN para ver a nota dela."),
    shiny::textInput(ns("termo"), NULL, width = "100%",
                     placeholder = "Ex.: Annals of Statistics ou 0090-5364"),
    shiny::uiOutput(ns("aviso")),
    DT::DTOutput(ns("resultado"))
  )
}

mod_buscar_server <- function(id, base) {
  shiny::moduleServer(id, function(input, output, session) {
    termo <- shiny::debounce(shiny::reactive(input$termo), 400)

    achadas <- shiny::reactive({
      shiny::req(base, nzchar(trimws(termo())))
      buscar_revista(termo(), base$revistas, base$issn)
    })

    output$aviso <- shiny::renderUI({
      if (is.null(base)) {
        return(shiny::div(class = "alert alert-warning",
                          "Base do SJR ainda não carregada (data/sjr.sqlite)."))
      }
      shiny::req(nzchar(trimws(termo())))
      if (nrow(achadas()) == 0) {
        shiny::div(class = "alert alert-secondary",
                   "Nenhuma revista encontrada. Revista fora do SJR vale 0.")
      }
    })

    output$resultado <- DT::renderDT({
      r <- achadas()
      shiny::req(nrow(r) > 0)
      tabela <- data.frame(
        Revista = r$titulo,
        Nota = round(r$nota, 3),
        `Posição na área` = ifelse(is.na(r$rank), "sem SJR", paste0(r$rank, "ª de ", r$n)),
        `Área (melhor nota)` = ifelse(is.na(r$area), "-", r$area),
        `Maior SJR 2022-2025` = r$sjr_max,
        check.names = FALSE
      )
      DT::datatable(tabela, rownames = FALSE, selection = "none",
                    options = list(dom = "tp", pageLength = 10,
                                   language = list(paginate = list(previous = "Anterior", `next` = "Próxima"))))
    })
  })
}
