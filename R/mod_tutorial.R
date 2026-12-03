# Módulo da aba "Tutorial": como usar o app e como a nota é calculada.
# Todos os números vêm de CONFIG (R/config.R), para o texto acompanhar as regras.

# Exemplo da nota da revista (quartil empírico acumulado) para o tutorial.
exemplo_nota <- function(n = 200, posicao = 150) {
  paste0("Exemplo: numa área com ", n, " revistas, uma revista cujo SJR é maior ou igual ao de ",
         posicao, " delas (contando ela mesma) tem nota ", posicao, "/", n, " = ",
         formatar_numero(posicao / n, 2), ".")
}

secao_tutorial <- function(titulo, icone, ...) {
  bslib::accordion_panel(titulo, icon = shiny::icon(icone), ...)
}

mod_tutorial_ui <- function(id) {
  ns <- shiny::NS(id)
  c_ <- CONFIG
  minimo <- formatar_numero(c_$pontuacao_minima, 2)
  janela <- paste(c_$ano_final_janela - c_$janela_base + 1, "a", c_$ano_final_janela)
  sjr <- paste(c_$sjr_ano_inicial, "a", c_$sjr_ano_final)
  licencas <- paste(c_$licenca_ano_inicial, "a", c_$licenca_ano_final)
  anos_pcd <- c_$teto_pcd - c_$janela_base

  bslib::card(
    fill = FALSE,
    bslib::card_header(shiny::strong("Como usar o app")),
    shiny::p(
      "Em três passos: baixe seu currículo Lattes em XML, envie na aba ",
      shiny::strong("Avaliar"), " e informe as licenças que tirou. O app calcula a pontuação e diz se ",
      "você atinge o mínimo de ", shiny::strong(minimo), " para o credenciamento."
    ),
    bslib::accordion(
      id = ns("secoes"), open = "1. Baixar o currículo Lattes em XML",

      secao_tutorial("1. Baixar o currículo Lattes em XML", "download",
        shiny::tags$ol(
          shiny::tags$li("Entre na Plataforma Lattes (lattes.cnpq.br) com seu CPF e senha, em ",
                         shiny::em("Atualizar currículo"), "."),
          shiny::tags$li("No menu do currículo, clique em ", shiny::strong("Exportar"), "."),
          shiny::tags$li("Escolha o formato ", shiny::strong("XML"), " e confirme. O navegador baixa um arquivo ",
                         shiny::code(".zip"), "."),
          shiny::tags$li("Não precisa descompactar: envie o ", shiny::code(".zip"), " (ou o ",
                         shiny::code(".xml"), " de dentro dele) na aba Avaliar. Limite de ",
                         c_$upload_max_mb, " MB.")
        ),
        shiny::p(class = "text-muted small",
                 "Atualize o Lattes antes de exportar: o app só enxerga os artigos que estão lá.")
      ),

      secao_tutorial("2. Aba Avaliar: sua pontuação", "clipboard-check",
        shiny::tags$ol(
          shiny::tags$li(shiny::strong("Envie o currículo."), " O app lê seus artigos publicados e acha cada revista no SJR (",
                         "Scimago Journal Rank) pelo ISSN ou pelo nome."),
          shiny::tags$li(shiny::strong("Informe as licenças"), " iniciadas de ", licencas,
                         ", se houver (veja a seção 4). Pode adicionar várias; sem licença, pule este passo."),
          shiny::tags$li(shiny::strong("Veja o resultado:"), " pontuação, situação (credenciado ou não), janela de anos ",
                         "e a lista dos artigos que formaram a nota. O botão ", shiny::em("Baixar em Excel"),
                         " gera uma planilha com tudo.")
        ),
        shiny::div(class = "alert alert-warning small mb-0",
          shiny::strong("Revistas de nome parecido: "),
          "quando o app acha a revista só por um nome parecido, ela aparece num quadro amarelo para você ",
          "confirmar se é a mesma. Responda ", shiny::em("Sim"), " ou ", shiny::em("Não, é outra"),
          " e a nota se ajusta na hora."
        )
      ),

      secao_tutorial("3. Como a nota é calculada", "calculator",
        shiny::p(shiny::strong("Nota da revista (0 a 1)."),
                 " Para cada área do SJR, o app pega o maior SJR que a revista teve de ", sjr,
                 " e vê a posição dela entre as revistas da área: a nota é a fração das revistas da área com ",
                 "SJR menor ou igual ao dela. A melhor revista da área vale 1."),
        shiny::p(class = "text-muted", exemplo_nota()),
        shiny::tags$ul(
          shiny::tags$li("Revista em mais de uma área fica com a ", shiny::strong("maior"), " nota."),
          shiny::tags$li("Revista fora do SJR, ou sem SJR de ", sjr, ", vale 0."),
          shiny::tags$li("A nota é da revista: é a mesma para um artigo de qualquer ano da janela.")
        ),
        shiny::p(shiny::strong("Sua pontuação."),
                 " Contam os artigos publicados de ", janela, " (a janela). O app escolhe sozinho os ",
                 shiny::strong(c_$max_artigos), " de maior nota e soma as notas das revistas deles. ",
                 "Você está credenciado se a soma for ", shiny::strong(paste(minimo, "ou mais")), "."),
        shiny::p(class = "text-muted",
                 "Exemplo: notas 0,50 + 0,30 + 0,25 + 0,20 = 1,25: credenciado (o mínimo exato já basta). ",
                 "Toda nota conta, por menor que seja.")
      ),

      secao_tutorial("4. Licenças que ampliam a janela", "calendar-plus",
        shiny::p("Só contam licenças que ", shiny::strong(paste("começaram de", licencas)),
                 ". Cada ano de extensão recua o início da janela em 1 ano (ela sempre termina em ",
                 c_$ano_final_janela, "), e todas as extensões somam, sem limite."),
        shiny::tags$table(
          class = "table table-sm",
          shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Situação"), shiny::tags$th("Extensão"))),
          shiny::tags$tbody(
            shiny::tags$tr(shiny::tags$td("Maternidade ou paternidade"),
                           shiny::tags$td(paste0("+", c_$anos_por_parental, " anos por licença"))),
            shiny::tags$tr(shiny::tags$td("Saúde ou outra licença"),
                           shiny::tags$td(paste0("soma os meses de todas e arredonda para cima: 1 a ",
                                                 c_$meses_por_ano_saude, " meses = +1 ano, ",
                                                 c_$meses_por_ano_saude + 1, " a ", 2 * c_$meses_por_ano_saude,
                                                 " = +2, e assim por diante"))),
            shiny::tags$tr(shiny::tags$td("Pessoa com deficiência, ou cônjuge/dependente com deficiência ou que exija cuidados contínuos"),
                           shiny::tags$td(paste0("+", anos_pcd, " ano (janela de ", c_$teto_pcd, " anos)")))
          )
        ),
        shiny::p("A extensão só muda ", shiny::strong("quais artigos"),
                 " entram: um artigo antigo que passa a entrar recebe a nota da revista em ", sjr, "."),
        shiny::p(class = "text-muted small mb-0",
                 "Para licença de saúde e PcD, o app pede o texto de uma imagem e uma declaração de veracidade ",
                 "antes de ampliar a janela. Nenhum comprovante é pedido.")
      ),

      secao_tutorial("5. Aba Buscar: a nota de uma revista", "magnifying-glass",
        shiny::p("Digite o nome da revista (ou parte dele) ou o ISSN. Para cada revista achada, o app mostra a nota, ",
                 "a posição na área, a área que deu a melhor nota e o maior SJR de ", sjr, "."),
        shiny::p(class = "text-muted small mb-0",
                 "Se a revista não aparece, ela não está no SJR e vale 0.")
      ),

      secao_tutorial("6. Aba Onde publicar: simular um artigo novo", "lightbulb",
        shiny::p("Usa o currículo e as licenças já informados na aba Avaliar (sem currículo, parte de zero) e mostra:"),
        shiny::tags$ul(
          shiny::tags$li(shiny::strong("A nota que falta:"), " a nota de revista que um artigo novo precisa para você chegar a ",
                         minimo, "."),
          shiny::tags$li(shiny::strong("Seus artigos aceitos:"), " como ficaria a pontuação se cada um fosse publicado."),
          shiny::tags$li(shiny::strong("Simular uma revista:"), " escolha uma revista e veja a pontuação com um artigo nela, ",
                         "publicado em ", c_$ano_final_janela, "."),
          shiny::tags$li(shiny::strong("Revistas suficientes:"), " a lista das revistas de uma área cuja nota basta.")
        )
      ),

      secao_tutorial("Dúvidas frequentes", "circle-question",
        shiny::tags$dl(
          shiny::tags$dt("Meu artigo aceito não aparece na nota."),
          shiny::tags$dd("Só artigos publicados contam. O aceito aparece na lista, mas não pontua; simule-o na aba Onde publicar."),
          shiny::tags$dt(paste0("Tenho artigo de ", c_$ano_final_janela + 1, ". Por que não conta?")),
          shiny::tags$dd(paste0("A janela termina em ", c_$ano_final_janela, ": artigos de ",
                                c_$ano_final_janela + 1, " em diante não contam.")),
          shiny::tags$dt("Posso escolher quais artigos entram?"),
          shiny::tags$dd(paste("Não: o app usa sempre os", c_$max_artigos, "de maior nota, que é o melhor para você.")),
          shiny::tags$dt("A revista do meu artigo foi achada errada."),
          shiny::tags$dd("Confira o ISSN e o nome do periódico no Lattes. Se foi achada por nome parecido, responda “Não, é outra” no quadro amarelo."),
          shiny::tags$dt("O que fica gravado?"),
          shiny::tags$dd("Seu nome, o id do Lattes, os artigos com as notas e a pontuação. Das licenças, só o número de anos de extensão, nunca o tipo ou o motivo.")
        )
      )
    )
  )
}

mod_tutorial_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
  })
}
