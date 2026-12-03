# Dicionário de sinônimos de tags do Lattes e de colunas do SJR.
# Novos formatos entram aqui.

# Colunas do CSV do SJR: nome interno -> nomes aceitos no arquivo.
ALIASES_SJR <- list(
  rank      = c("Rank"),
  sourceid  = c("Sourceid", "Source ID", "SourceId"),
  titulo    = c("Title"),
  issn      = c("Issn", "ISSN"),
  sjr       = c("SJR"),
  areas     = c("Areas", "Subject Areas"),
  pais      = c("Country"),
  editora   = c("Publisher")
)

# Renomeia as colunas de `df` para os nomes internos, sem diferenciar caixa,
# e devolve só elas. Coluna obrigatória ausente é erro.
renomear_por_alias <- function(df, aliases, opcionais = character()) {
  nomes <- tolower(trimws(names(df)))
  pos <- vapply(aliases, function(a) match(TRUE, nomes %in% tolower(a)), integer(1))
  faltam <- setdiff(names(aliases)[is.na(pos)], opcionais)
  if (length(faltam) > 0) {
    stop("Coluna(s) ausente(s): ", paste(faltam, collapse = ", "))
  }
  saida <- df[, pos[!is.na(pos)], drop = FALSE]
  names(saida) <- names(aliases)[!is.na(pos)]
  for (col in names(aliases)[is.na(pos)]) saida[[col]] <- NA_character_
  saida
}

# Tags e atributos do XML do Lattes: nome interno -> nomes aceitos.
# Vale o primeiro nome encontrado.
ALIASES_LATTES <- list(
  arquivo         = c("curriculo.xml"),   # nome do XML dentro do .zip
  # tags
  dados_gerais    = c("DADOS-GERAIS"),
  publicado       = c("ARTIGO-PUBLICADO"),
  aceito          = c("ARTIGO-ACEITO-PARA-PUBLICACAO"),
  dados_basicos   = c("DADOS-BASICOS-DO-ARTIGO", "DADOS-BASICOS-DO-ARTIGO-ACEITO"),
  detalhamento    = c("DETALHAMENTO-DO-ARTIGO", "DETALHAMENTO-DO-ARTIGO-ACEITO"),
  # atributos
  id_lattes       = c("NUMERO-IDENTIFICADOR"),
  nome            = c("NOME-COMPLETO"),
  titulo          = c("TITULO-DO-ARTIGO"),
  ano             = c("ANO-DO-ARTIGO"),
  doi             = c("DOI"),
  periodico       = c("TITULO-DO-PERIODICO-OU-REVISTA", "TITULO-DO-PERIODICO"),
  issn            = c("ISSN")
)

# XPath que casa qualquer uma das tags sinônimas, a partir de `eixo`.
xpath_alias <- function(tags, eixo = "//") {
  paste0(eixo, "*[", paste0("self::", tags, collapse = " or "), "]")
}

# Valor do primeiro atributo sinônimo presente em cada nó ("" e ausente -> NA).
attr_alias <- function(nos, nomes) {
  v <- NULL
  for (n in nomes) {
    novo <- trimws(xml2::xml_attr(nos, n))
    novo[!is.na(novo) & !nzchar(novo)] <- NA_character_
    v <- if (is.null(v)) novo else ifelse(is.na(v), novo, v)
  }
  v
}
