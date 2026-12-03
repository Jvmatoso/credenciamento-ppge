# Leitura do Lattes (.zip ou .xml) -> nome do docente + data.frame de artigos.
# Não depende de Shiny. Tags e atributos vêm de ALIASES_LATTES (R/aliases.R).

# XML do Lattes como raw. Do .zip lê só o curriculo.xml, sem extrair o resto
# nem gravar em disco. Zip ou XML é decidido pelo conteúdo, não pela extensão.
ler_bytes_lattes <- function(caminho) {
  if (!file.exists(caminho)) stop("Arquivo não encontrado.")
  assinatura <- readBin(caminho, "raw", 4)
  if (!identical(assinatura, as.raw(c(0x50, 0x4b, 0x03, 0x04)))) {
    return(readBin(caminho, "raw", file.size(caminho)))
  }
  conteudo <- utils::unzip(caminho, list = TRUE)
  i <- match(tolower(ALIASES_LATTES$arquivo), tolower(basename(conteudo$Name)))
  i <- i[!is.na(i)][1]
  if (is.na(i)) stop("O .zip não tem o arquivo curriculo.xml do Lattes.")
  tamanho <- conteudo$Length[i]
  if (tamanho > CONFIG$lattes_xml_max_mb * 1024^2) stop("O curriculo.xml é grande demais.")
  con <- unz(caminho, conteudo$Name[i], open = "rb")
  on.exit(close(con))
  readBin(con, "raw", tamanho)
}

# Documento XML, em ISO-8859-1, sem rede e sem entidades externas
# (as opções NOENT e DTDLOAD ficam de fora de propósito).
ler_xml_lattes <- function(caminho) {
  bytes <- ler_bytes_lattes(caminho)
  doc <- tryCatch(
    xml2::read_xml(bytes, encoding = "ISO-8859-1", options = c("NONET", "NOBLANKS")),
    error = function(e) stop("Não foi possível ler o XML do Lattes.", call. = FALSE)
  )
  if (inherits(xml2::xml_find_first(doc, xpath_alias(ALIASES_LATTES$dados_gerais)), "xml_missing")) {
    stop("O arquivo não parece um currículo Lattes.")
  }
  doc
}

# Artigos de um tipo de tag ("publicado" ou "aceito") -> data.frame.
artigos_do_tipo <- function(doc, tipo) {
  nos <- xml2::xml_find_all(doc, xpath_alias(ALIASES_LATTES[[tipo]]))
  basicos <- xml2::xml_find_first(nos, xpath_alias(ALIASES_LATTES$dados_basicos, "./"))
  detalhe <- xml2::xml_find_first(nos, xpath_alias(ALIASES_LATTES$detalhamento, "./"))
  data.frame(
    titulo    = attr_alias(basicos, ALIASES_LATTES$titulo),
    ano       = suppressWarnings(as.integer(attr_alias(basicos, ALIASES_LATTES$ano))),
    periodico = attr_alias(detalhe, ALIASES_LATTES$periodico),
    issn      = attr_alias(detalhe, ALIASES_LATTES$issn),
    doi       = attr_alias(basicos, ALIASES_LATTES$doi),
    tipo      = rep(CONFIG$tipos_artigo[[if (tipo == "publicado") "conta" else "nao_conta"]],
                    length(nos)),
    stringsAsFactors = FALSE
  )
}

# Lê o Lattes. Devolve lista com:
#   nome:      nome completo do docente
#   id_lattes: número identificador do currículo (NA se ausente)
#   artigos:   data.frame (titulo, ano, periodico, issn, doi, tipo); `tipo` é
#              "publicado" (ARTIGO-PUBLICADO) ou "aceito"
#              (ARTIGO-ACEITO-PARA-PUBLICACAO, não conta no credenciamento).
#              `issn` vem como está no XML; o casamento normaliza.
ler_lattes <- function(caminho) {
  doc <- ler_xml_lattes(caminho)
  raiz <- xml2::xml_root(doc)
  gerais <- xml2::xml_find_first(doc, xpath_alias(ALIASES_LATTES$dados_gerais))
  artigos <- rbind(artigos_do_tipo(doc, "publicado"), artigos_do_tipo(doc, "aceito"))
  list(
    nome      = attr_alias(gerais, ALIASES_LATTES$nome),
    id_lattes = attr_alias(raiz, ALIASES_LATTES$id_lattes),
    artigos   = artigos
  )
}

# Confere o arquivo enviado antes de ler: extensão e tamanho (CONFIG).
# Devolve NULL se está tudo certo ou a mensagem de erro, em português.
validar_upload <- function(nome, tamanho_bytes) {
  ext <- tolower(tools::file_ext(nome))
  if (!ext %in% CONFIG$upload_extensoes) {
    return(paste0("Envie o currículo Lattes em ",
                  paste0(".", CONFIG$upload_extensoes, collapse = " ou "),
                  ". O arquivo enviado é \"", basename(nome), "\"."))
  }
  if (is.na(tamanho_bytes) || tamanho_bytes > CONFIG$upload_max_mb * 1024^2) {
    return(paste0("O arquivo passa de ", CONFIG$upload_max_mb, " MB."))
  }
  if (tamanho_bytes == 0) return("O arquivo está vazio.")
  NULL
}
