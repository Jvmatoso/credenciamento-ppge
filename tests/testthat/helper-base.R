# Base do SJR fictícia (6 revistas), usada nos testes de casamento e da aba Avaliar.

criar_base_ficticia <- function() local({
  revistas <- data.frame(
    sourceid = c("1", "2", "3", "4", "5", "6"),
    titulo = c("Journal of Statistics", "Statistics and Computing",
               "Revista Brasileira de Estatistica", "Probability and Analysis",
               "Annals of Statistics", "Journal of Applied Probability"),
    nota = c(0.5, 1, 0.25, 0.75, 1, 0.5),
    area = c(rep("Mathematics", 5), "Decision Sciences"),
    rank = c(3L, 1L, 4L, 2L, 1L, 1L),
    n = c(rep(5L, 5), 2L),
    sjr_max = c(1.1, 3.2, 0.4, 2.0, 3.2, 0.9)
  )
  revistas$title_norm <- normalizar_titulo(revistas$titulo)
  list(notas = revistas[, c("sourceid", "nota", "area")], revistas = revistas,
       issn = data.frame(issn = c("12345678", "8765432X", "22222222"),
                         sourceid = c("1", "2", "4")))
})
