# Limiares e tetos das regras de credenciamento.
# Nunca escrever esses números direto na lógica: usar sempre CONFIG$...
# Decisões provisórias (aguardando o professor) estão marcadas com [PROVISÓRIO].

CONFIG <- list(
  # Artigo X: pontuação
  # [CONFIRMADO 2026-11-19] sem nota mínima: toda nota de revista conta
  pontuacao_minima = 1.25,   # credenciado se S >= 1.25
  max_artigos      = 4,      # [CONFIRMADO] contam os 4 de maior nota (o app escolhe)
  janela_base      = 4,      # anos, terminando em ano_final_janela (inclusive)
  ano_final_janela = 2025,   # [CONFIRMADO] artigos de 2026 em diante não contam
  # [CONFIRMADO 2026-12-02] nota da revista = quartil empírico acumulado: Fn do
  #   maior SJR (2022-2025) na área = fração das revistas com SJR <= o dela

  # Artigo Y: ampliação da janela [CONFIRMADO em 2026-11-19]
  # Só contam licenças com ANO DE INÍCIO entre licenca_ano_inicial e
  # licenca_ano_final. Todas as extensões somam, SEM teto geral.
  licenca_ano_inicial = 2022,
  licenca_ano_final   = 2025,
  tipos_licenca    = c(parental = "parental", saude = "saude"),
  anos_por_parental = 2,     # maternidade/paternidade: +2 anos POR licença
  meses_por_ano_saude = 12,  # saúde: soma os meses de todas as licenças e
                             # arredonda para cima em anos
                             # (1-12 meses -> +1, 13-24 -> +2, ...)
  fator_pcd        = 1.5,    # PcD/cuidador: +50% sobre a janela base
  teto_pcd         = 5,      # ... a janela com PcD vai até 5 anos (+1 ano)
  tolerancia       = 1e-9,   # folga numérica nas comparações (1.25 exato passa)

  # [CONFIRMADO] janela termina em ano_final_janela (2025) e tem `tamanho`
  #   anos: base 2022 a 2025; cada ano de extensão recua o início em 1 ano
  # [CONFIRMADO] a nota é da REVISTA, fixa, e vale para o artigo de qualquer
  #   ano da janela: maior SJR da revista em 2022-2025 (sjr_ano_inicial a
  #   sjr_ano_final), comparado com o das demais revistas da mesma área; o
  #   Fn (posição do SJR na área) dá a nota. Não se baixa SJR de antes de 2022.
  # [CONFIRMADO] nota do docente = soma das 4 melhores notas de revista
  # [CONFIRMADO] revista em mais de uma área fica com a maior nota
  # [CONFIRMADO] os +50% do PcD são sobre a janela base e somam com as licenças
  # [PROVISÓRIO] artigos apenas aceitos não contam

  # [PROVISÓRIO] coluna `tipo` dos artigos aceita só estes dois valores (sem
  #   diferenciar caixa nem espaços); só "publicado" pontua, outro valor é erro
  tipos_artigo     = c(conta = "publicado", nao_conta = "aceito"),

  # Casamento com o SJR
  jw_minimo        = 0.95,   # Jaro-Winkler mínimo no casamento aproximado
  jw_prefixo       = 0.1,    # peso do prefixo comum (Winkler); 0 = Jaro puro

  # Dados SJR
  sjr_ano_inicial  = 2022,   # nota da revista: maior SJR de sjr_ano_inicial
  sjr_ano_final    = 2025,   # a sjr_ano_final
  sjr_url          = "https://www.scimagojr.com/journalrank.php?type=j&area=%s&year=%d",
  sjr_areas        = c(      # código da área no SJR -> nome (27 áreas)
    "1000" = "Multidisciplinary",
    "1100" = "Agricultural and Biological Sciences",
    "1200" = "Arts and Humanities",
    "1300" = "Biochemistry, Genetics and Molecular Biology",
    "1400" = "Business, Management and Accounting",
    "1500" = "Chemical Engineering",
    "1600" = "Chemistry",
    "1700" = "Computer Science",
    "1800" = "Decision Sciences",
    "1900" = "Earth and Planetary Sciences",
    "2000" = "Economics, Econometrics and Finance",
    "2100" = "Energy",
    "2200" = "Engineering",
    "2300" = "Environmental Science",
    "2400" = "Immunology and Microbiology",
    "2500" = "Materials Science",
    "2600" = "Mathematics",
    "2700" = "Medicine",
    "2800" = "Neuroscience",
    "2900" = "Nursing",
    "3000" = "Pharmacology, Toxicology and Pharmaceutics",
    "3100" = "Physics and Astronomy",
    "3200" = "Psychology",
    "3300" = "Social Sciences",
    "3400" = "Veterinary",
    "3500" = "Dentistry",
    "3600" = "Health Professions"
  ),

  # Upload
  upload_max_mb    = 5,
  upload_extensoes = c("zip", "xml"),
  lattes_xml_max_mb = 50,    # XML descompactado do .zip (contra zip bomb)

  # Persistência (app.sqlite e sincronização com o GitHub; ver R/db.R)
  app_db           = Sys.getenv("APP_DB", "app.sqlite"),   # caminho local
  salvar_espera_ms = 5000,   # grava a avaliação depois de 5 s sem mudanças
  sync_timeout_s   = 20,     # tempo máximo de cada chamada à API do GitHub

  # Captcha das extensões de licença de saúde e PcD (imagem gerada no app)
  # Alfabeto sem caracteres que se confundem (0/O, 1/I/l, 5/S, 2/Z, 8/B).
  captcha_caracteres = 5,
  captcha_alfabeto   = c(LETTERS[!LETTERS %in% c("O", "I", "S", "Z", "B")], 3:4, 6:7, 9)
)
