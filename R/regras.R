# Regras de negócio: janela, nota da revista, avaliar().
# Não depende de Shiny. Limiares vêm de CONFIG (R/config.R).

# A nota de cada revista (0 a 1, Fn empírica do SJR na área) é calculada em
# SQL em data-raw/construir_sqlite.Rmd e chega pronta em journal_nota.

# Anos de extensão dadas pelas licenças (Artigo Y).
#   licencas: data.frame com `tipo` ("parental" ou "saude"), `ano_inicio` e
#             `meses` (obrigatório só na de saúde). NULL = nenhuma licença.
# Só contam licenças com início de licenca_ano_inicial a licenca_ano_final.
# Parental: +anos_por_parental por licença. Saúde: soma os meses de todas e
# arredonda para cima em anos. Sem teto.
anos_licencas <- function(licencas = NULL) {
  if (is.null(licencas) || nrow(licencas) == 0) return(0)
  tipo <- tolower(trimws(as.character(licencas$tipo)))
  invalidos <- unique(tipo[!tipo %in% CONFIG$tipos_licenca])
  if (length(invalidos) > 0) {
    stop("Tipo de licença desconhecido: ", paste(invalidos, collapse = ", "))
  }
  ano <- licencas$ano_inicio
  if (!is.numeric(ano) || anyNA(ano)) stop("Informe o ano de início de cada licença.")

  saude <- tipo == CONFIG$tipos_licenca[["saude"]]
  meses <- suppressWarnings(as.numeric(licencas$meses))
  m <- meses[saude]
  if (anyNA(m) || any(m < 1 | m %% 1 != 0)) {
    stop("Informe a duração de cada licença de saúde em meses inteiros (1 ou mais).")
  }

  no_periodo <- ano >= CONFIG$licenca_ano_inicial & ano <= CONFIG$licenca_ano_final
  n_parental <- sum(no_periodo & !saude)
  meses_saude <- sum(meses[no_periodo & saude])
  n_parental * CONFIG$anos_por_parental +
    ceiling(meses_saude / CONFIG$meses_por_ano_saude)
}

# Tamanho da janela em anos, já com as ampliações do Artigo Y.
# Licenças e PcD somam, sem teto geral.
tamanho_janela <- function(licencas = NULL, pcd = FALSE) {
  stopifnot(is.logical(pcd), length(pcd) == 1, !is.na(pcd))
  base <- CONFIG$janela_base
  ext_pcd <- if (pcd) min(base * CONFIG$fator_pcd, CONFIG$teto_pcd) - base else 0
  base + anos_licencas(licencas) + ext_pcd
}

# Anos da janela: `tamanho` anos terminando em ano_final_janela (inclusive).
# [CONFIRMADO] tamanho 4 -> 2022 a 2025; artigos de 2026 não contam.
anos_janela <- function(tamanho = CONFIG$janela_base, ano_final = CONFIG$ano_final_janela) {
  seq(ano_final - tamanho + 1, ano_final)
}

# Nota da revista de cada artigo; 0 se fora do SJR (ou sem SJR em 2022-2025).
# `notas` é a tabela journal_nota: colunas sourceid, nota. A nota não depende
# do ano do artigo.
nota_artigos <- function(sourceid, notas) {
  n <- notas$nota[match(as.character(sourceid), as.character(notas$sourceid))]
  n[is.na(n)] <- 0
  as.numeric(n)
}

# Pontuação S = soma das notas (todas contam, sem nota mínima).
pontuacao <- function(nota) sum(nota)

credenciado <- function(s) {
  s >= CONFIG$pontuacao_minima - CONFIG$tolerancia
}

# TRUE para artigo publicado, FALSE para aceito; outro valor (ou NA) é erro.
# Sem a coluna `tipo` (NULL), tudo é publicado.
eh_publicado <- function(tipo, n) {
  if (is.null(tipo)) return(rep(TRUE, n))
  tipo <- tolower(trimws(as.character(tipo)))
  invalidos <- unique(tipo[!tipo %in% CONFIG$tipos_artigo])
  if (length(invalidos) > 0) {
    stop("Tipo de artigo desconhecido: ", paste(invalidos, collapse = ", "))
  }
  tipo == CONFIG$tipos_artigo[["conta"]]
}

# Avalia um docente.
#   artigos:   data.frame com `ano` e `sourceid` (NA = periódico fora do SJR);
#              coluna opcional `tipo` ("publicado" ou "aceito"). Sem ela,
#              tudo é publicado. Aceito nunca entra na janela nem pontua;
#              outro valor dá erro.
#   notas:     journal_nota (sourceid, nota)
#   licencas:  data.frame de licenças (ver anos_licencas); o motivo da
#              licença de saúde nunca chega aqui (LGPD).
#   pcd:       TRUE se docente ou dependente com deficiência.
# Contam os max_artigos artigos de maior nota na janela, escolhidos pelo app
# (o docente não escolhe artigos).
# Devolve lista com janela, artigos (anotados), pontuacao e credenciado.
avaliar <- function(artigos, notas, licencas = NULL, pcd = FALSE) {
  anos <- anos_janela(tamanho_janela(licencas, pcd))

  artigos$nota <- nota_artigos(artigos$sourceid, notas)
  publicado <- eh_publicado(artigos$tipo, nrow(artigos))
  artigos$na_janela <- artigos$ano %in% anos & publicado

  elegiveis <- which(artigos$na_janela)
  melhores <- head(elegiveis[order(-artigos$nota[elegiveis])], CONFIG$max_artigos)
  artigos$conta <- seq_len(nrow(artigos)) %in% melhores

  s <- pontuacao(artigos$nota[artigos$conta])
  list(
    janela      = anos,
    artigos     = artigos,
    pontuacao   = s,
    credenciado = credenciado(s)
  )
}

# Licença de saúde e PcD só ampliam a janela depois do captcha e da
# declaração de veracidade (pedido do professor).
#   licencas:   data.frame de licenças (ver anos_licencas) ou NULL
#   pcd:        TRUE se o docente marcou PcD/cuidador
#   verificado: TRUE se o captcha e a declaração foram feitos
precisa_verificacao <- function(licencas = NULL, pcd = FALSE) {
  isTRUE(pcd) || (!is.null(licencas) && nrow(licencas) > 0 &&
    any(tolower(trimws(licencas$tipo)) == CONFIG$tipos_licenca[["saude"]]))
}

# Extensões que valem de fato: sem verificação, tira as licenças de saúde e o
# PcD; a parental vale sempre. Devolve list(licencas, pcd) para avaliar().
extensoes_aplicadas <- function(licencas = NULL, pcd = FALSE, verificado = FALSE) {
  if (isTRUE(verificado) || is.null(licencas)) {
    return(list(licencas = licencas, pcd = isTRUE(pcd) && isTRUE(verificado)))
  }
  saude <- tolower(trimws(licencas$tipo)) == CONFIG$tipos_licenca[["saude"]]
  list(licencas = licencas[!saude, , drop = FALSE], pcd = FALSE)
}

# Simulação da aba "Onde publicar" ---------------------------------------
# O artigo novo (ou o aceito que vier a ser publicado) entra como publicado no
# ano final da janela (CONFIG$ano_final_janela), o último ano que conta.

# Artigos sem nenhum publicado: ponto de partida de quem não enviou o Lattes.
artigos_vazios <- function() {
  data.frame(ano = integer(), sourceid = character(), tipo = character())
}

# `artigos` com um artigo novo, publicado na revista `sourceid` no ano final da
# janela. A coluna `simulado` marca a linha nova.
com_artigo_novo <- function(artigos, sourceid) {
  if (is.null(artigos)) artigos <- artigos_vazios()
  artigos$simulado <- rep(FALSE, nrow(artigos))
  novo <- artigos[NA_integer_, , drop = FALSE]
  novo$ano <- CONFIG$ano_final_janela
  novo$sourceid <- as.character(sourceid)
  if ("tipo" %in% names(novo)) novo$tipo <- CONFIG$tipos_artigo[["conta"]]
  novo$simulado <- TRUE
  artigos$sourceid <- as.character(artigos$sourceid)
  rbind(artigos, novo)
}

# `artigos` com os aceitos das linhas `i` publicados no ano final da janela.
publicar_aceitos <- function(artigos, i) {
  artigos$tipo[i] <- CONFIG$tipos_artigo[["conta"]]
  artigos$ano[i] <- CONFIG$ano_final_janela
  artigos
}

# Avaliação antes e depois de publicar um artigo novo na revista `sourceid`.
# Devolve list(antes, depois, nota_revista, ganho); antes e depois são saídas
# de avaliar().
simular_publicacao <- function(artigos, notas, sourceid, licencas = NULL, pcd = FALSE) {
  if (is.null(artigos)) artigos <- artigos_vazios()
  antes <- avaliar(artigos, notas, licencas, pcd)
  depois <- avaliar(com_artigo_novo(artigos, sourceid), notas, licencas, pcd)
  list(antes = antes, depois = depois,
       nota_revista = nota_artigos(sourceid, notas),
       ganho = depois$pontuacao - antes$pontuacao)
}

# Nota mínima de revista que UM artigo novo precisa para o docente chegar a
# CONFIG$pontuacao_minima. `resultado` é a saída de avaliar().
#   0 se já está credenciado (artigo novo nunca baixa a pontuação);
#   acima de 1 se nenhuma revista sozinha basta.
# O artigo novo fica com uma das max_artigos vagas, então soma-se a ele as
# max_artigos - 1 maiores notas que já estão na janela.
nota_necessaria <- function(resultado) {
  if (resultado$credenciado) return(0)
  a <- resultado$artigos
  notas <- sort(a$nota[a$na_janela], decreasing = TRUE)
  CONFIG$pontuacao_minima - sum(head(notas, CONFIG$max_artigos - 1))
}

# TRUE se a revista de nota `nota` basta para atingir `necessaria`.
nota_basta <- function(nota, necessaria) {
  nota >= necessaria - CONFIG$tolerancia
}

# Nova pontuação se cada artigo aceito fosse publicado no ano final da janela,
# um de cada vez. Devolve data.frame (linha, nota, pontuacao, credenciado),
# uma linha por aceito; `linha` aponta para `artigos`.
simular_aceitos <- function(artigos, notas, licencas = NULL, pcd = FALSE) {
  aceitos <- if (is.null(artigos)) integer() else which(!eh_publicado(artigos$tipo, nrow(artigos)))
  s <- vapply(aceitos, function(i) {
    avaliar(publicar_aceitos(artigos, i), notas, licencas, pcd)$pontuacao
  }, numeric(1))
  data.frame(linha = aceitos,
             nota = nota_artigos(artigos$sourceid[aceitos], notas),
             pontuacao = s,
             credenciado = credenciado(s))
}

# Revistas de uma área (a da melhor nota da revista) cuja nota basta para
# chegar a `necessaria`, da maior para a menor nota.
#   revistas: base$revistas (sourceid, titulo, nota, area, ...)
revistas_suficientes <- function(revistas, area, necessaria) {
  r <- revistas[!is.na(revistas$area) & revistas$area == area &
                  nota_basta(revistas$nota, necessaria), ]
  r <- r[order(-r$nota, r$titulo), ]
  rownames(r) <- NULL
  r
}
