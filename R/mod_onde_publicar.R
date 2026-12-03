# Módulo da aba "Onde publicar": simula a pontuação com um artigo novo.
# Usa o Lattes e as licenças já informados na aba Avaliar (não pede de novo).
# A lógica vem de regras.R (simular_publicacao, nota_necessaria, ...).

# Texto da nota necessária para um artigo novo.
texto_necessaria <- function(necessaria) {
  if (necessaria <= 0) return("Você já atinge a pontuação; um artigo novo só a aumenta.")
  if (necessaria > 1 + CONFIG$tolerancia) {
    return(paste0("Nenhuma revista sozinha basta: faltariam ", formatar_numero(necessaria),
                  " pontos com um artigo só (a nota máxima é 1). Serão precisos mais artigos."))
  }
  paste0("Um artigo novo numa revista de nota ", formatar_numero(necessaria),
         " ou mais leva você à pontuação mínima.")
}

# Área mais frequente entre as revistas dos artigos (para sugerir na lista).
area_frequente <- function(artigos, notas) {
  if (is.null(artigos) || nrow(artigos) == 0) return(NULL)
  a <- notas$area[match(as.character(artigos$sourceid), as.character(notas$sourceid))]
  a <- a[!is.na(a)]
  if (length(a) == 0) return(NULL)
  names(sort(table(a), decreasing = TRUE))[1]
}

mod_onde_publicar_ui <- function(id) {
  ns <- shiny::NS(id)
  ano <- CONFIG$ano_final_janela

  passo_situacao <- bslib::card(
    fill = FALSE,
    bslib::card_header(shiny::strong("1. Sua situação hoje")),
    shiny::uiOutput(ns("situacao")),
    shiny::uiOutput(ns("aceitos"))
  )

  passo_revista <- bslib::card(
    fill = FALSE,
    bslib::card_header(shiny::strong("2. Simule uma revista")),
    shiny::p("Digite o nome da revista (ou parte dele) ou o ISSN e clique numa revista da lista.",
             paste0("O artigo novo entra como publicado em ", ano, ".")),
    shiny::textInput(ns("termo"), NULL, width = "100%",
                     placeholder = "Ex.: Annals of Statistics ou 0090-5364"),
    shiny::uiOutput(ns("aviso_busca")),
    DT::DTOutput(ns("achadas"), fill = FALSE),
    shiny::uiOutput(ns("simulacao"))
  )

  passo_area <- bslib::card(
    fill = FALSE,
    bslib::card_header(shiny::strong("3. Revistas de uma área com nota suficiente")),
    shiny::uiOutput(ns("escolha_area")),
    DT::DTOutput(ns("suficientes"), fill = FALSE)
  )

  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, lg = c(5, 7)), fill = FALSE,
    passo_situacao,
    shiny::div(passo_revista, passo_area)
  )
}

#   base:      lista de carregar_base_sjr() (NULL se a base não existe)
#   avaliacao: o que mod_avaliar_server() devolve (docente, artigos, extensoes)
mod_onde_publicar_server <- function(id, base, avaliacao) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    sem_base <- shiny::div(class = "alert alert-warning",
                           "Base do SJR ainda não carregada (data/sjr.sqlite).")

    artigos <- shiny::reactive(avaliacao$artigos())
    ext <- shiny::reactive(avaliacao$extensoes())

    atual <- shiny::reactive({
      shiny::req(base)
      a <- artigos()
      avaliar(if (is.null(a)) artigos_vazios() else a, base$notas,
              ext()$licencas, ext()$pcd)
    })
    necessaria <- shiny::reactive(nota_necessaria(atual()))

    # 1. Situação atual --------------------------------------------------------
    output$situacao <- shiny::renderUI({
      if (is.null(base)) return(sem_base)
      r <- atual()
      sem_lattes <- is.null(artigos())
      shiny::tagList(
        if (sem_lattes) shiny::div(
          class = "alert alert-info",
          "Envie o currículo na aba Avaliar para simular com os seus artigos.",
          "Sem ele, a simulação parte de pontuação zero.")
        else shiny::h5(avaliacao$docente()$nome),
        bslib::layout_column_wrap(
          width = "160px", fill = FALSE,
          bslib::value_box(max_height = "140px",
            title = "Pontuação hoje", value = formatar_numero(r$pontuacao),
            shiny::p(paste("Mínimo:", formatar_numero(CONFIG$pontuacao_minima, 2))),
            theme = if (r$credenciado) "success" else "primary"
          ),
          bslib::value_box(max_height = "140px",
            title = "Nota que falta",
            value = if (necessaria() > 1 + CONFIG$tolerancia) "> 1"
                    else formatar_numero(max(necessaria(), 0))
          )
        ),
        shiny::p(class = "mt-2", texto_necessaria(necessaria())),
        shiny::p(class = "small text-muted",
                 paste0("A janela e as licenças são as informadas na aba Avaliar (",
                        min(r$janela), " a ", max(r$janela), ")."))
      )
    })

    # Artigos aceitos: candidatos que ainda não contam
    aceitos <- shiny::reactive({
      shiny::req(base, artigos())
      simular_aceitos(artigos(), base$notas, ext()$licencas, ext()$pcd)
    })

    output$aceitos <- shiny::renderUI({
      shiny::req(nrow(aceitos()) > 0)
      shiny::tagList(
        shiny::h5(class = "mt-3", "Seus artigos aceitos"),
        shiny::p(class = "small text-muted",
                 paste0("Ainda não contam. Pontuação se cada um fosse publicado em ",
                        CONFIG$ano_final_janela, ":")),
        DT::DTOutput(ns("tabela_aceitos"), fill = FALSE)
      )
    })

    output$tabela_aceitos <- DT::renderDT({
      s <- aceitos()
      a <- artigos()[s$linha, ]
      dt_simples(data.frame(
        `Título` = a$titulo,
        Revista = ifelse(is.na(a$revista_sjr), a$periodico, a$revista_sjr),
        Nota = round(s$nota, 3),
        `Nova pontuação` = round(s$pontuacao, 3),
        `Situação` = ifelse(s$credenciado, "Credenciado", "Não credenciado"),
        check.names = FALSE
      ))
    })

    # 2. Simular uma revista -------------------------------------------------
    termo <- shiny::debounce(shiny::reactive(input$termo), 400)

    achadas <- shiny::reactive({
      shiny::req(base, nzchar(trimws(termo())))
      buscar_revista(termo(), base$revistas, base$issn)
    })

    output$aviso_busca <- shiny::renderUI({
      if (is.null(base)) return(sem_base)
      shiny::req(nzchar(trimws(termo())))
      if (nrow(achadas()) == 0) {
        shiny::div(class = "alert alert-secondary",
                   "Nenhuma revista encontrada. Revista fora do SJR vale 0.")
      }
    })

    output$achadas <- DT::renderDT({
      r <- achadas()
      shiny::req(nrow(r) > 0)
      dt_simples(data.frame(
        Revista = r$titulo,
        Nota = round(r$nota, 3),
        `Área (melhor nota)` = ifelse(is.na(r$area), "-", r$area),
        Basta = ifelse(nota_basta(r$nota, necessaria()), "Sim", "Não"),
        check.names = FALSE
      ), selecao = "single")
    })

    escolhida <- shiny::reactive({
      i <- input$achadas_rows_selected
      shiny::req(length(i) == 1, i <= nrow(achadas()))
      achadas()[i, ]
    })

    simulacao <- shiny::reactive({
      simular_publicacao(artigos(), base$notas, escolhida()$sourceid,
                         ext()$licencas, ext()$pcd)
    })

    output$simulacao <- shiny::renderUI({
      shiny::req(base, nrow(achadas()) > 0)
      if (length(input$achadas_rows_selected) != 1) {
        return(shiny::p(class = "text-muted mt-2", "Clique numa revista para simular."))
      }
      s <- simulacao()
      d <- s$depois
      shiny::tagList(
        shiny::h5(class = "mt-3", escolhida()$titulo),
        bslib::layout_column_wrap(
          width = "160px", fill = FALSE,
          bslib::value_box(max_height = "140px",
            title = "Nota da revista", value = formatar_numero(s$nota_revista)),
          bslib::value_box(max_height = "140px",
            title = "Nova pontuação", value = formatar_numero(d$pontuacao),
            shiny::p(paste0("+", formatar_numero(s$ganho), " em relação a hoje")),
            theme = "primary"),
          bslib::value_box(max_height = "140px",
            title = "Situação",
            value = if (d$credenciado) "Credenciado" else "Não credenciado",
            theme = if (d$credenciado) "success" else "danger")
        ),
        if (s$ganho <= CONFIG$tolerancia) shiny::p(
          class = "small text-muted",
          paste0("A nota não sobe: a revista não supera nenhum dos ", CONFIG$max_artigos,
                 " artigos que já contam.")),
        shiny::h6(class = "mt-3", paste("Os", CONFIG$max_artigos, "artigos que contariam")),
        DT::DTOutput(ns("tabela_simulada"), fill = FALSE)
      )
    })

    output$tabela_simulada <- DT::renderDT({
      d <- simulacao()$depois$artigos
      d <- d[d$conta, ]
      d <- d[order(-d$nota), ]
      titulo <- if (is.null(d$titulo)) rep(NA, nrow(d)) else d$titulo
      revista <- if (is.null(d$revista_sjr)) rep(NA, nrow(d))
                 else ifelse(is.na(d$revista_sjr), d$periodico, d$revista_sjr)
      titulo[d$simulado] <- "Artigo novo (simulado)"
      revista[d$simulado] <- escolhida()$titulo
      dt_simples(data.frame(`Título` = titulo, Ano = d$ano, Revista = revista,
                            Nota = round(d$nota, 3), check.names = FALSE))
    })

    # 3. Revistas de uma área com nota suficiente ------------------------------
    areas <- if (is.null(base)) character() else sort(unique(stats::na.omit(base$revistas$area)))

    output$escolha_area <- shiny::renderUI({
      if (is.null(base)) return(sem_base)
      n <- necessaria()
      if (n <= 0 || n > 1 + CONFIG$tolerancia) {
        return(shiny::p(class = "text-muted", texto_necessaria(n)))
      }
      sugerida <- area_frequente(artigos(), base$notas)
      shiny::tagList(
        shiny::p(paste0("Revistas com nota ", formatar_numero(n), " ou mais na área escolhida ",
                        "(área em que a revista tem a melhor nota).")),
        shiny::selectInput(ns("area"), "Área", choices = areas, width = "100%",
                           selected = c(shiny::isolate(input$area), sugerida)[1])
      )
    })

    output$suficientes <- DT::renderDT({
      n <- necessaria()
      shiny::req(base, input$area, n > 0, n <= 1 + CONFIG$tolerancia)
      r <- revistas_suficientes(base$revistas, input$area, n)
      t <- data.frame(
        Revista = r$titulo,
        Nota = round(r$nota, 3),
        `Posição na área` = paste0(r$rank, "ª de ", r$n),
        sjr = r$sjr_max,
        check.names = FALSE
      )
      names(t)[4] <- paste0("Maior SJR ", CONFIG$sjr_ano_inicial, "-", CONFIG$sjr_ano_final)
      dt_simples(t)
    })
  })
}
