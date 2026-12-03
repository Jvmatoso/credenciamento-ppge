# Captcha em imagem gerado no próprio app.

test_that("código tem o tamanho e o alfabeto do CONFIG", {
  set.seed(1)
  for (i in 1:20) {
    cod <- novo_captcha()
    expect_equal(nchar(cod), CONFIG$captcha_caracteres)
    expect_true(all(strsplit(cod, "")[[1]] %in% CONFIG$captcha_alfabeto))
  }
})

test_that("resposta confere sem caixa e sem espaços", {
  expect_true(conferir_captcha(" ab 3cd ", "AB3CD"))
  expect_false(conferir_captcha("AB3CE", "AB3CD"))
  expect_false(conferir_captcha("", "AB3CD"))
  expect_false(conferir_captcha(NULL, "AB3CD"))
  expect_false(conferir_captcha(NA, "AB3CD"))
})

test_that("desenha um PNG", {
  f <- withr::local_tempfile(fileext = ".png")
  desenhar_captcha("AB3CD", f)
  expect_true(file.exists(f))
  expect_identical(readBin(f, "raw", 4), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
})
