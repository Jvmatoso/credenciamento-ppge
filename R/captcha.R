# Captcha "normal": imagem com texto distorcido gerada no próprio app, só com
# os gráficos base do R (sem serviço externo nem chaves). O código fica no
# servidor; o navegador recebe só a imagem. Não depende de Shiny.

# Código aleatório com CONFIG$captcha_caracteres símbolos do alfabeto.
novo_captcha <- function(n = CONFIG$captcha_caracteres) {
  paste(sample(CONFIG$captcha_alfabeto, n, replace = TRUE), collapse = "")
}

# A resposta confere sem diferenciar caixa e ignorando espaços.
conferir_captcha <- function(resposta, codigo) {
  if (length(resposta) != 1 || is.na(resposta) || is.null(codigo)) return(FALSE)
  identical(toupper(gsub("\\s+", "", resposta)), toupper(codigo))
}

# Desenha o código em `arquivo` (PNG): letras com tamanho, inclinação, fonte
# e altura sorteadas, sobre linhas e pontos de ruído.
desenhar_captcha <- function(codigo, arquivo, largura = 260, altura = 90) {
  letras <- strsplit(codigo, "")[[1]]
  n <- length(letras)
  grDevices::png(arquivo, width = largura, height = altura, bg = "#f4f6f8")
  on.exit(grDevices::dev.off())
  op <- graphics::par(mar = c(0, 0, 0, 0))
  on.exit(graphics::par(op), add = TRUE, after = FALSE)
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))

  cores <- c("#1b3a5c", "#5c1b3a", "#1b5c3a", "#3a1b5c", "#5c3a1b")
  for (i in 1:6) {   # ruído: curvas
    x <- seq(0, 1, length.out = 50)
    y <- stats::runif(1, .2, .8) + stats::runif(1, .05, .2) *
      sin(x * stats::runif(1, 4, 12) + stats::runif(1, 0, 2 * pi))
    graphics::lines(x, y, col = grDevices::adjustcolor(sample(cores, 1), .45),
                    lwd = stats::runif(1, 1, 2.5))
  }
  graphics::points(stats::runif(150), stats::runif(150), pch = 16,
                   cex = stats::runif(150, .2, .6),
                   col = grDevices::adjustcolor(sample(cores, 150, TRUE), .5))

  x <- (seq_len(n) - .5) / n + stats::runif(n, -.03, .03)
  for (i in seq_len(n)) {
    graphics::text(x[i], .5 + stats::runif(1, -.15, .15), letras[i],
                   srt = stats::runif(1, -35, 35), cex = stats::runif(1, 2.6, 3.4),
                   family = sample(c("sans", "serif", "mono"), 1), font = 2,
                   col = sample(cores, 1))
  }
  # Uma curva por cima das letras
  x <- seq(0, 1, length.out = 80)
  graphics::lines(x, .5 + .12 * sin(x * stats::runif(1, 6, 10)),
                  col = grDevices::adjustcolor("#333333", .6), lwd = 2)
  invisible(arquivo)
}
