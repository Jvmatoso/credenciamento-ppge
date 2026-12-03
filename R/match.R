# Casamento artigo -> sourceid do SJR: ISSN, nome exato, nome aproximado, manual.
# Não depende de Shiny.

# Nome normalizado do periódico: minúsculas, sem acento, sem pontuação,
# `&` vira `and`, sem `the` inicial.
normalizar_titulo <- function(x) {
  x <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  x <- gsub("&", " and ", tolower(x), fixed = TRUE)
  x <- gsub("[^a-z0-9]+", " ", x)
  sub("^the ", "", trimws(x))
}

# ISSN sem hífen, 8 caracteres, X maiúsculo; o que não for ISSN vira NA.
normalizar_issn <- function(x) {
  x <- toupper(gsub("[^0-9Xx]", "", as.character(x)))
  x[!grepl("^[0-9]{7}[0-9X]$", x)] <- NA_character_
  x
}

# Busca de revista por nome ou ISSN (aba Buscar).
#   termo:    texto digitado (parte do nome ou ISSN, com ou sem hífen)
#   revistas: journal + journal_nota (sourceid, titulo, title_norm, nota,
#             area, sjr_max, rank, n); revista sem nota vale 0
#   issn:     journal_issn (issn, sourceid)
# Nome: todas as palavras do termo precisam aparecer no nome normalizado;
# nome exato vem primeiro, depois os mais parecidos (Jaro-Winkler).
buscar_revista <- function(termo, revistas, issn, max = 20) {
  termo <- trimws(as.character(termo))
  if (length(termo) != 1 || is.na(termo) || !nzchar(termo)) return(revistas[0, ])

  num_issn <- normalizar_issn(termo)
  if (!is.na(num_issn)) {
    ids <- issn$sourceid[issn$issn == num_issn]
    return(revistas[revistas$sourceid %in% ids, ])
  }

  norm <- normalizar_titulo(termo)
  palavras <- strsplit(norm, " ", fixed = TRUE)[[1]]
  if (length(palavras) == 0) return(revistas[0, ])
  achou <- Reduce(`&`, lapply(palavras, function(p) {
    grepl(paste0("(^| )", p), revistas$title_norm)
  }))
  r <- revistas[achou, ]
  dist <- stringdist::stringdist(norm, r$title_norm, method = "jw")
  r <- r[order(r$title_norm != norm, dist, -r$nota), ]
  rownames(r) <- NULL
  head(r, max)
}

# Casa cada artigo com um periódico do SJR, nesta ordem:
#   "issn":       ISSN do Lattes (com ou sem hífen) em journal_issn;
#   "nome":       nome normalizado do periódico igual ao title_norm;
#   "aproximado": nome com Jaro-Winkler >= CONFIG$jw_minimo (pede confirmação);
#   "manual":     sem casamento (sourceid NA); o docente escolhe à mão
#                 (definir_revista) ou o periódico fica fora do SJR (nota 0).
#   artigos: data.frame com `periodico` e `issn` (saída de ler_lattes())
#   base:    lista de carregar_base_sjr() (usa `revistas` e `issn`)
# Devolve `artigos` com as colunas sourceid, revista_sjr, metodo,
# similaridade (Jaro-Winkler; 1 nos casamentos exatos) e confirmar.
casar_artigos <- function(artigos, base) {
  revistas <- base$revistas
  n <- nrow(artigos)
  id <- base$issn$sourceid[match(normalizar_issn(artigos$issn), base$issn$issn)]
  metodo <- ifelse(is.na(id), "manual", "issn")

  norm <- normalizar_titulo(artigos$periodico)
  norm[!is.na(norm) & !nzchar(norm)] <- NA_character_
  pend <- is.na(id) & !is.na(norm)
  por_nome <- revistas$sourceid[match(norm, revistas$title_norm)]
  achou <- pend & !is.na(por_nome)
  id[achou] <- por_nome[achou]
  metodo[achou] <- "nome"

  sim <- ifelse(is.na(id), NA_real_, 1)
  pend <- is.na(id) & !is.na(norm)
  if (any(pend)) {
    nomes <- unique(norm[pend])
    j <- stringdist::amatch(nomes, revistas$title_norm, method = "jw",
                            p = CONFIG$jw_prefixo, maxDist = 1 - CONFIG$jw_minimo + 1e-9)
    s <- stringdist::stringsim(nomes, revistas$title_norm[j], method = "jw",
                               p = CONFIG$jw_prefixo)
    ok <- !is.na(j) & s >= CONFIG$jw_minimo - CONFIG$tolerancia
    k <- match(norm, nomes[ok])
    achou <- pend & !is.na(k)
    id[achou] <- revistas$sourceid[j[ok]][k[achou]]
    sim[achou] <- s[ok][k[achou]]
    metodo[achou] <- "aproximado"
  }

  artigos$sourceid     <- id
  artigos$revista_sjr  <- revistas$titulo[match(id, revistas$sourceid)]
  artigos$metodo       <- metodo
  artigos$similaridade <- sim
  artigos$confirmar    <- metodo == "aproximado"
  artigos
}

# Escolha (ou confirmação) manual do periódico de artigos já casados.
#   linhas:   índices dos artigos; sourceid: periódico escolhido (NA = fora
#   do SJR, nota 0). Marca metodo "manual" e tira o pedido de confirmação.
definir_revista <- function(artigos, linhas, sourceid, base) {
  sourceid <- as.character(sourceid)
  if (any(!is.na(sourceid) & !sourceid %in% base$revistas$sourceid)) {
    stop("Periódico não encontrado no SJR.")
  }
  artigos$sourceid[linhas]     <- sourceid
  artigos$revista_sjr[linhas]  <- base$revistas$titulo[match(sourceid, base$revistas$sourceid)]
  artigos$metodo[linhas]       <- "manual"
  artigos$similaridade[linhas] <- NA_real_
  artigos$confirmar[linhas]    <- FALSE
  artigos
}
