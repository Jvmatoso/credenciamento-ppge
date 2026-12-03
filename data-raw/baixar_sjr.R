# Confere os CSVs do SJR em data-raw/sjr_csv/ e diz quais ainda faltam.
#
# O scimagojr.com bloqueia download por script (desafio anti-robô) e não deixa
# baixar o ranking de todas as áreas de uma vez, então os arquivos são baixados
# à mão, no navegador: um por área e ano, só Journals. Este script gera
# data-raw/sjr_csv/faltam.html com um link por arquivo que falta: abra a
# página, clique em cada link, depois em "Download data" no site, e mova os
# CSVs baixados para data-raw/sjr_csv/ (qualquer nome).
#
# Rodar da raiz do projeto:  Rscript data-raw/baixar_sjr.R [ano_final [ano_inicial]]
# Sem argumentos, vale o período da nota: CONFIG$sjr_ano_inicial a sjr_ano_final.

# Página HTML com o link do ranking de cada (ano, área) que falta.
pagina_links <- function(faltam, destino) {
  codigo <- names(CONFIG$sjr_areas)[match(faltam$area, CONFIG$sjr_areas)]
  itens <- sprintf('<li><a href="%s">%d - %s</a></li>',
                   gsub("&", "&amp;", sprintf(CONFIG$sjr_url, codigo, faltam$ano), fixed = TRUE),
                   faltam$ano, gsub("&", "&amp;", faltam$area, fixed = TRUE))
  html <- c('<!doctype html><html lang="pt-BR"><meta charset="utf-8">',
            "<title>SJR: arquivos que faltam</title>",
            sprintf("<h1>Faltam %d arquivos do SJR</h1>", nrow(faltam)),
            "<p>Cada link abre o ranking da área. Confira o ano na página, ",
            "clique em <b>Download data</b> e mova o CSV baixado para ",
            "<code>data-raw/sjr_csv/</code>.</p>",
            "<ol>", itens, "</ol></html>")
  writeLines(enc2utf8(html), destino, useBytes = TRUE)
}

conferir_sjr <- function(pasta = "data-raw/sjr_csv", ano_final = CONFIG$sjr_ano_final,
                         ano_inicial = CONFIG$sjr_ano_inicial) {
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  tem_csv <- length(list.files(pasta, "\\.csv$", ignore.case = TRUE)) > 0
  sjr <- if (tem_csv) ler_pasta_sjr(pasta) else data.frame(ano = integer(), area = character())
  faltam <- faltantes_sjr(sjr, seq(ano_inicial, ano_final))
  pagina <- file.path(pasta, "faltam.html")
  if (nrow(faltam) == 0) {
    unlink(pagina)
    message("Completo: ", ano_inicial, " a ", ano_final, ", ",
            length(CONFIG$sjr_areas), " áreas por ano.")
  } else {
    pagina_links(faltam, pagina)
    message("Faltam ", nrow(faltam), " arquivo(s). Links em ", pagina)
  }
  invisible(faltam)
}

if (sys.nframe() == 0L) {
  for (f in c("config.R", "aliases.R", "match.R")) {
    source(file.path("R", f), encoding = "UTF-8")
  }
  source("data-raw/ler_sjr.R", encoding = "UTF-8")
  args <- as.integer(commandArgs(trailingOnly = TRUE))
  conferir_sjr(ano_final = if (length(args) > 0) args[1] else CONFIG$sjr_ano_final,
               ano_inicial = if (length(args) > 1) args[2] else CONFIG$sjr_ano_inicial)
}
