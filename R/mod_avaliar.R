# Módulo da aba "Avaliar": Lattes -> licenças -> pontuação.
# A lógica vem de lattes.R, match.R, regras.R e captcha.R; aqui só a interface.
# Das licenças, só os anos de extensão aplicados são gravados, nunca o tipo
# nem o motivo (LGPD).

ROTULOS_LICENCA <- stats::setNames(
  CONFIG$tipos_licenca[c("parental", "saude")],
  c("Maternidade ou paternidade", "Saúde ou outra licença")
)

licencas_vazias <- function() {
  data.frame(tipo = character(), ano_inicio = integer(), meses = numeric())
}

formatar_numero <- function(x, digitos = 3) {
  formatC(x, format = "f", digits = digitos, decimal.mark = ",")
}

# Descrição, em português, de como o artigo foi casado com o SJR.
rotulo_casamento <- function(metodo, sourceid) {
  r <- c(issn = "Pelo ISSN", nome = "Pelo nome",
         aproximado = "Nome parecido: confirme acima")[metodo]
  manual <- metodo == "manual"
  r[manual] <- ifelse(is.na(sourceid[manual]), "Não está no SJR (nota 0)",
                      "Confirmado por você")
  unname(r)
}

# Por que o artigo conta ou não conta.
rotulo_situacao <- function(artigos) {
  aceito <- artigos$tipo == CONFIG$tipos_artigo[["nao_conta"]]
  ifelse(artigos$conta, "Conta na nota",
    ifelse(aceito, "Aceito, ainda não publicado: não conta",
      ifelse(!artigos$na_janela, "Fora da janela de anos",
             paste("Na janela, mas fora dos", CONFIG$max_artigos, "de maior nota"))))
}

# Tabela dos artigos para a tela e para o Excel (artigos = avaliar()$artigos).
tabela_artigos <- function(artigos) {
  data.frame(
    `Título` = artigos$titulo,
    Ano = artigos$ano,
    `Periódico no Lattes` = artigos$periodico,
    `Revista no SJR` = ifelse(is.na(artigos$revista_sjr), "-", artigos$revista_sjr),
    Nota = round(artigos$nota, 3),
    Casamento = rotulo_casamento(artigos$metodo, artigos$sourceid),
    `Situação` = rotulo_situacao(artigos),
    check.names = FALSE
  )
}

# Versão curta para a tela: uma coluna de revista (a do SJR ou, fora dele, a
# do Lattes) e, se `situacao` for FALSE, sem a coluna Situação.
tabela_tela <- function(artigos, situacao = TRUE) {
  t <- tabela_artigos(artigos)
  t$`Revista no SJR` <- ifelse(is.na(artigos$revista_sjr), artigos$periodico,
                               artigos$revista_sjr)
  names(t)[names(t) == "Revista no SJR"] <- "Revista"
  t[, setdiff(names(t), c("Periódico no Lattes", if (!situacao) "Situação"))]
}

# Os que contam primeiro (maior nota), depois os demais por ano.
ordenar_artigos <- function(artigos) {
  artigos[order(!artigos$conta, -artigos$nota * artigos$conta, -artigos$ano), ]
}

dt_simples <- function(df, selecao = "none", ...) {
  DT::datatable(df, rownames = FALSE, selection = selecao, ...,
                options = list(dom = if (nrow(df) > 10) "tp" else "t", pageLength = 10, scrollX = TRUE,
                               language = list(
                                 emptyTable = "Nenhum item.",
                                 paginate = list(previous = "Anterior", `next` = "Próxima"))))
}

mod_avaliar_ui <- function(id) {
  ns <- shiny::NS(id)
  anos <- as.character(seq(CONFIG$licenca_ano_inicial, CONFIG$licenca_ano_final))
  periodo <- paste(CONFIG$licenca_ano_inicial, "a", CONFIG$licenca_ano_final)

  passo_lattes <- bslib::card(
    bslib::card_header(shiny::strong("1. Envie seu currículo Lattes")),
    shiny::p("Na Plataforma Lattes, abra seu currículo e baixe-o em XML (vem um arquivo .zip).",
             "Envie aqui o .zip ou o .xml, com até ", CONFIG$upload_max_mb, " MB."),
    shiny::fileInput(ns("arquivo"), NULL, width = "100%",
                     accept = paste0(".", CONFIG$upload_extensoes),
                     buttonLabel = "Escolher arquivo", placeholder = "Nenhum arquivo"),
    shiny::uiOutput(ns("aviso_arquivo"))
  )

  passo_licencas <- bslib::card(
    bslib::card_header(shiny::strong(paste0("2. Licenças de ", periodo, " (se houver)"))),
    shiny::p(class = "text-muted",
             "Licenças iniciadas de ", periodo, " ampliam a janela de anos dos artigos.",
             "Pule este passo se não tirou licença."),
    bslib::layout_columns(
      col_widths = c(7, 5),
      shiny::selectInput(ns("tipo"), "Tipo", choices = ROTULOS_LICENCA),
      shiny::selectInput(ns("ano"), "Ano de início", choices = anos)
    ),
    shiny::conditionalPanel(
      sprintf("input['%s'] == '%s'", ns("tipo"), CONFIG$tipos_licenca[["saude"]]),
      shiny::numericInput(ns("meses"), "Duração em meses (somando todas as partes)",
                          value = NA, min = 1, step = 1)
    ),
    shiny::actionButton(ns("adicionar"), "Adicionar licença", icon = shiny::icon("plus"),
                        class = "btn-outline-primary"),
    DT::DTOutput(ns("tabela_licencas"), fill = FALSE),
    shiny::uiOutput(ns("remover_licenca")),
    shiny::hr(),
    shiny::checkboxInput(ns("pcd"), width = "100%", paste(
      "Sou pessoa com deficiência, ou tenho cônjuge ou dependente com deficiência",
      "ou condição que exija cuidados contínuos.")),
    shiny::uiOutput(ns("verificacao"))
  )

  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, lg = c(5, 7)), fill = FALSE,
    shiny::div(passo_lattes, passo_licencas),
    bslib::card(
      fill = FALSE,
      bslib::card_header(shiny::strong("3. Resultado")),
      shiny::uiOutput(ns("resultado"))
    )
  )
}

# persistir: function(docente, resultado) que grava a avaliação, ou NULL para
# não gravar (testes).
mod_avaliar_server <- function(id, base, persistir = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    saude <- CONFIG$tipos_licenca[["saude"]]

    docente    <- shiny::reactiveVal(NULL)   # list(nome, id_lattes)
    artigos    <- shiny::reactiveVal(NULL)   # saída de casar_artigos()
    erro       <- shiny::reactiveVal(NULL)
    versao     <- shiny::reactiveVal(0)      # muda a cada Lattes enviado
    licencas   <- shiny::reactiveVal(licencas_vazias())
    verificado <- shiny::reactiveVal(FALSE)
    captcha    <- shiny::reactiveVal(novo_captcha())
    precisa    <- shiny::reactiveVal(FALSE)

    # 1. Lattes ------------------------------------------------------------
    shiny::observeEvent(input$arquivo, {
      f <- input$arquivo
      msg <- if (is.null(base)) "A base do SJR ainda não foi carregada (data/sjr.sqlite)."
             else validar_upload(f$name, f$size)
      l <- NULL
      if (is.null(msg)) {
        l <- tryCatch(ler_lattes(f$datapath), error = function(e) e)
        if (inherits(l, "error")) msg <- conditionMessage(l)
      }
      erro(msg)
      if (!is.null(msg)) {
        docente(NULL)
        artigos(NULL)
        return()
      }
      docente(l[c("nome", "id_lattes")])
      artigos(casar_artigos(l$artigos, base))
      versao(versao() + 1)
    })

    output$aviso_arquivo <- shiny::renderUI({
      if (is.null(base)) {
        return(shiny::div(class = "alert alert-warning",
                          "Base do SJR ainda não carregada (data/sjr.sqlite)."))
      }
      if (!is.null(erro())) {
        return(shiny::div(class = "alert alert-danger", role = "alert", erro()))
      }
      if (!is.null(artigos())) {
        n <- sum(artigos()$tipo == CONFIG$tipos_artigo[["conta"]])
        shiny::div(class = "alert alert-success",
                   paste0("Currículo lido: ", n, " artigo(s) publicado(s)."))
      }
    })

    # 2. Licenças ------------------------------------------------------------
    shiny::observeEvent(input$adicionar, {
      nova <- data.frame(
        tipo = input$tipo, ano_inicio = as.integer(input$ano),
        meses = if (input$tipo == saude) as.numeric(input$meses) else NA_real_
      )
      todas <- rbind(licencas(), nova)
      problema <- tryCatch({ anos_licencas(todas); NULL },
                           error = function(e) conditionMessage(e))
      if (!is.null(problema)) {
        shiny::showNotification(problema, type = "error")
        return()
      }
      licencas(todas)
      if (input$tipo == saude) verificado(FALSE)   # nova licença de saúde: verificar de novo
      shiny::updateNumericInput(session, "meses", value = NA)
    })

    output$tabela_licencas <- DT::renderDT({
      l <- licencas()
      shiny::req(nrow(l) > 0)
      dt_simples(data.frame(
        Tipo = names(ROTULOS_LICENCA)[match(l$tipo, ROTULOS_LICENCA)],
        `Ano de início` = l$ano_inicio,
        `Duração` = ifelse(l$tipo == saude, paste(l$meses, "mes(es)"), "-"),
        check.names = FALSE
      ), selecao = "single")
    })

    output$remover_licenca <- shiny::renderUI({
      shiny::req(nrow(licencas()) > 0)
      shiny::div(
        class = "d-flex align-items-center gap-2 mt-2",
        shiny::actionButton(ns("remover"), "Remover a selecionada", class = "btn-sm btn-outline-danger"),
        shiny::span(class = "text-muted small",
                    paste("Janela atual:", tamanho_janela_aplicada(), "anos."))
      )
    })

    shiny::observeEvent(input$remover, {
      i <- input$tabela_licencas_rows_selected
      if (length(i) == 0) {
        shiny::showNotification("Clique numa licença da tabela para selecioná-la.", type = "warning")
        return()
      }
      licencas(licencas()[-i, , drop = FALSE])
    })

    shiny::observeEvent(input$pcd, if (isTRUE(input$pcd)) verificado(FALSE))

    # Captcha + declaração: só para saúde e PcD --------------------------------
    shiny::observe(precisa(precisa_verificacao(licencas(), isTRUE(input$pcd))))

    output$captcha_img <- shiny::renderImage({
      arquivo <- tempfile(fileext = ".png")
      desenhar_captcha(captcha(), arquivo)
      list(src = arquivo, contentType = "image/png", width = 260, height = 90,
           alt = "Imagem com letras e números distorcidos para verificação")
    }, deleteFile = TRUE)

    output$verificacao <- shiny::renderUI({
      shiny::req(precisa())
      if (verificado()) {
        return(shiny::div(class = "alert alert-success mt-2",
                          "Verificação feita: as extensões de saúde e PcD foram aplicadas."))
      }
      shiny::div(
        class = "border rounded p-3 mt-2 bg-light",
        shiny::strong("Confirme para aplicar a extensão de saúde ou PcD"),
        shiny::p(class = "small mb-2",
                 "Digite o texto da imagem e marque a declaração. Sem isso, a janela não é ampliada por esses motivos."),
        shiny::imageOutput(ns("captcha_img"), width = "260px", height = "90px", inline = TRUE),
        shiny::actionLink(ns("outro_captcha"), "Gerar outra imagem", icon = shiny::icon("rotate")),
        shiny::textInput(ns("resposta"), "Texto da imagem", width = "260px"),
        shiny::checkboxInput(ns("declaracao"), width = "100%", paste(
          "Declaro, sob as penas da lei, que as informações sobre licença de saúde",
          "e/ou deficiência que prestei são verdadeiras.")),
        shiny::actionButton(ns("confirmar"), "Confirmar", class = "btn-primary")
      )
    })

    shiny::observeEvent(input$outro_captcha, captcha(novo_captcha()))

    shiny::observeEvent(input$confirmar, {
      if (!isTRUE(input$declaracao)) {
        shiny::showNotification("Marque a declaração de veracidade.", type = "warning")
        return()
      }
      if (!conferir_captcha(input$resposta, captcha())) {
        captcha(novo_captcha())
        shiny::updateTextInput(session, "resposta", value = "")
        shiny::showNotification("O texto não confere. Tente de novo com a nova imagem.", type = "error")
        return()
      }
      verificado(TRUE)
    })

    # 3. Avaliação -----------------------------------------------------------
    extensoes <- shiny::reactive(
      extensoes_aplicadas(licencas(), isTRUE(input$pcd), verificado())
    )
    tamanho_janela_aplicada <- shiny::reactive(
      tamanho_janela(extensoes()$licencas, extensoes()$pcd)
    )
    resultado <- shiny::reactive({
      shiny::req(artigos())
      avaliar(artigos(), base$notas, extensoes()$licencas, extensoes()$pcd)
    })

    # Casamentos por nome parecido: o docente confirma ou recusa, e a nota
    # recalcula na hora. O id dos botões leva a versão do Lattes enviado.
    pendentes <- shiny::reactive({
      shiny::req(artigos())
      which(artigos()$confirmar)
    })
    id_aprox <- function(i) paste0("aprox_", shiny::isolate(versao()), "_", i)

    shiny::observe({
      p <- pendentes()
      respostas <- lapply(p, function(i) input[[id_aprox(i)]])
      feitas <- !vapply(respostas, is.null, logical(1))
      if (!any(feitas)) return()
      shiny::isolate({
        a <- artigos()
        for (k in which(feitas)) {
          i <- p[k]
          id <- if (respostas[[k]] == "sim") a$sourceid[i] else NA
          a <- definir_revista(a, i, id, base)
        }
        artigos(a)
      })
    })

    ui_confirmacao <- function(a, p) {
      itens <- lapply(p, function(i) {
        shiny::div(
          class = "border-start border-warning border-3 ps-2 mb-2",
          shiny::div(shiny::strong("No Lattes: "), a$periodico[i]),
          shiny::div(shiny::strong("No SJR: "), a$revista_sjr[i]),
          shiny::radioButtons(ns(id_aprox(i)), "É a mesma revista?", inline = TRUE,
                              selected = character(0),
                              choices = c("Sim" = "sim", "Não, é outra" = "nao"))
        )
      })
      shiny::div(class = "alert alert-warning",
                 shiny::p(shiny::strong("Confira estas revistas."),
                          "Elas foram achadas por nome parecido; enquanto não responder, contam como a revista do SJR."),
                 itens)
    }

    output$resultado <- shiny::renderUI({
      if (is.null(artigos())) {
        return(shiny::p(class = "text-muted",
                        "Envie o currículo no passo 1 para ver a pontuação."))
      }
      r <- resultado()
      ext <- extensoes()
      anos <- range(r$janela)
      n_anos <- length(r$janela)
      pendente_verif <- precisa() && !verificado()

      shiny::tagList(
        shiny::h4(docente()$nome),
        bslib::layout_column_wrap(
          width = "180px", fill = FALSE,
          bslib::value_box(max_height = "150px",
            title = "Pontuação", value = formatar_numero(r$pontuacao),
            shiny::p(paste("Mínimo:", formatar_numero(CONFIG$pontuacao_minima, 2))),
            theme = "primary"
          ),
          bslib::value_box(max_height = "150px",
            title = "Situação",
            value = if (r$credenciado) "Credenciado" else "Não credenciado",
            shiny::p(if (r$credenciado) "Atinge a pontuação." else "Não atinge a pontuação."),
            theme = if (r$credenciado) "success" else "danger"
          ),
          bslib::value_box(max_height = "150px",
            title = "Janela de anos", value = paste(anos[1], "a", anos[2]),
            shiny::p(paste0(n_anos, " anos",
                            if (n_anos > CONFIG$janela_base) " (ampliada pelas licenças)" else ""))
          )
        ),
        if (pendente_verif) shiny::div(
          class = "alert alert-info",
          "Você informou licença de saúde ou PcD: a janela só é ampliada por esses motivos",
          "depois da verificação no passo 2."),
        if (length(pendentes()) > 0) ui_confirmacao(artigos(), pendentes()),
        shiny::h5(paste("Os", CONFIG$max_artigos, "artigos de maior nota (formam a pontuação)")),
        shiny::p(class = "small text-muted",
                 "A nota é a da revista (0 a 1) pela posição do seu maior SJR de ",
                 CONFIG$sjr_ano_inicial, " a ", CONFIG$sjr_ano_final, " na área. Revista fora do SJR vale 0."),
        DT::DTOutput(ns("tabela_conta"), fill = FALSE),
        shiny::h5(class = "mt-4", "Demais artigos"),
        DT::DTOutput(ns("tabela_demais"), fill = FALSE),
        shiny::downloadButton(ns("baixar"), "Baixar em Excel", class = "btn-outline-secondary mt-3")
      )
    })

    artigos_ordenados <- shiny::reactive(ordenar_artigos(resultado()$artigos))

    output$tabela_conta <- DT::renderDT({
      a <- artigos_ordenados()
      dt_simples(tabela_tela(a[a$conta, ], situacao = FALSE))
    })

    output$tabela_demais <- DT::renderDT({
      a <- artigos_ordenados()
      dt_simples(tabela_tela(a[!a$conta, ]))
    })

    output$baixar <- shiny::downloadHandler(
      filename = function() "avaliacao_credenciamento.xlsx",
      content = function(arquivo) {
        r <- resultado()
        resumo <- data.frame(
          Item = c("Docente", "Pontuação", "Pontuação mínima", "Situação",
                   "Janela", "Anos de extensão aplicados"),
          Valor = c(docente()$nome, formatar_numero(r$pontuacao),
                    formatar_numero(CONFIG$pontuacao_minima, 2),
                    if (r$credenciado) "Credenciado" else "Não credenciado",
                    paste(min(r$janela), "a", max(r$janela)),
                    length(r$janela) - CONFIG$janela_base)
        )
        writexl::write_xlsx(list(Resumo = resumo,
                                 Artigos = tabela_artigos(artigos_ordenados())), arquivo)
      }
    )

    # Gravação: quando o resultado fica parado por salvar_espera_ms (o docente
    # terminou de mexer nas licenças e confirmações), grava se mudou desde a
    # última gravação nesta sessão. Erro na gravação não atrapalha o docente.
    if (!is.null(persistir)) {
      resultado_estavel <- shiny::debounce(resultado, CONFIG$salvar_espera_ms)
      ultima <- NULL
      shiny::observe({
        r <- resultado_estavel()
        d <- docente()
        assinatura <- list(chave_docente(d), r$pontuacao, r$janela,
                           r$artigos$sourceid, r$artigos$conta)
        if (identical(assinatura, ultima)) return()
        ok <- tryCatch({ persistir(d, r); TRUE }, error = function(e) {
          warning("Avaliação não gravada: ", conditionMessage(e), call. = FALSE)
          FALSE
        })
        if (ok) ultima <<- assinatura
      })
    }

    # Para a aba Onde publicar: o Lattes e as extensões já informados aqui.
    list(docente = docente, artigos = artigos, extensoes = extensoes)
  })
}
