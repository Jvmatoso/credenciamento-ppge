# Leitura dos CSVs do SJR baixados à mão em data-raw/sjr_csv/.
# Usado por data-raw/construir_sqlite.Rmd (que faz a manipulação em SQL) e por
# data-raw/baixar_sjr.R (que confere o que falta).
#
# Entrada: um CSV por área e ano (Journals). O ano sai do cabeçalho; a área,
# da coluna Areas ou, se o arquivo não a tiver, do nome que o site dá ao
# arquivo ("... Subject Area - <área>.csv").

# Ano do SJR: o cabeçalho traz uma coluna "Total Docs. (<ano>)".
ano_do_csv <- function(colunas) {
  achado <- regmatches(colunas, regexpr("\\((\\d{4})\\)", colunas))
  if (length(achado) == 0) return(NA_integer_)
  as.integer(gsub("\\D", "", achado[1]))
}

# Área do arquivo: a única área do SJR presente em todas as linhas da coluna
# Areas; sem essa coluna, a que vem depois de "Subject Area - " no nome.
area_do_csv <- function(areas, arquivo) {
  if (!is.null(areas)) {
    listas <- lapply(strsplit(areas, ";", fixed = TRUE), function(a) unique(trimws(a)))
    contagem <- table(unlist(listas))
    comuns <- intersect(names(contagem)[contagem == length(listas)], CONFIG$sjr_areas)
    if (length(comuns) == 1) return(comuns)
  }
  nome <- sub("\\.csv$", "", basename(arquivo), ignore.case = TRUE)
  nome <- trimws(sub("^.*Subject Area - ", "", nome))
  if (nome %in% CONFIG$sjr_areas) nome else NA_character_
}

# Lê um CSV do SJR (uma área, um ano): `;` como separador, vírgula decimal.
ler_csv_sjr <- function(arquivo) {
  falha <- function(motivo) stop(basename(arquivo), ": ", motivo, call. = FALSE)
  bruto <- suppressWarnings(readr::read_delim(
    arquivo, delim = ";", col_types = readr::cols(.default = "c"), name_repair = "minimal",
    locale = readr::locale(encoding = "UTF-8"), progress = FALSE
  ))
  df <- tryCatch(
    renomear_por_alias(bruto, ALIASES_SJR, opcionais = c("sjr", "pais", "editora", "areas")),
    error = function(e) falha(paste("não parece um CSV do SJR.", conditionMessage(e)))
  )
  df <- as.data.frame(df[!is.na(df$sourceid) & !is.na(df$rank), , drop = FALSE])
  ano <- ano_do_csv(names(bruto))
  area <- area_do_csv(if (all(is.na(df$areas))) NULL else df$areas, arquivo)
  if (is.na(ano)) falha("não achei o ano no cabeçalho.")
  if (is.na(area)) falha("não identifiquei a área (o arquivo deve ser de uma única área).")
  df$areas <- NULL
  df$rank <- as.integer(df$rank)
  df$sjr <- readr::parse_number(df$sjr, locale = readr::locale(decimal_mark = ",", grouping_mark = "."))
  df$ano <- ano
  df$area <- area
  df
}

# Lê todos os CSVs da pasta; arquivo repetido (mesmo ano e área) é ignorado.
ler_pasta_sjr <- function(pasta) {
  arquivos <- list.files(pasta, "\\.csv$", full.names = TRUE, ignore.case = TRUE)
  if (length(arquivos) == 0) stop("Nenhum CSV do SJR em ", pasta)
  lidos <- lapply(arquivos, ler_csv_sjr)
  chave <- vapply(lidos, function(d) paste(d$ano[1], d$area[1]), character(1))
  if (anyDuplicated(chave)) {
    message("Repetidos, ignorados: ", paste(basename(arquivos[duplicated(chave)]), collapse = ", "))
  }
  dplyr::bind_rows(lidos[!duplicated(chave)])
}

# Combinações (ano, área) que ainda não estão em `sjr`.
faltantes_sjr <- function(sjr, anos) {
  todas <- expand.grid(area = unname(CONFIG$sjr_areas), ano = anos, stringsAsFactors = FALSE)
  todas[!paste(todas$ano, todas$area) %in% paste(sjr$ano, sjr$area), c("ano", "area")]
}

# Um ISSN por linha, já normalizado (sem hífen, X maiúsculo), com a mesma
# função que o app usa no ISSN do Lattes, para os dois lados casarem.
issn_por_linha <- function(sjr) {
  lista <- strsplit(ifelse(is.na(sjr$issn), "", sjr$issn), ",", fixed = TRUE)
  saida <- data.frame(sourceid = rep(sjr$sourceid, lengths(lista)),
                      issn = normalizar_issn(unlist(lista)))
  saida[!is.na(saida$issn), ]
}
