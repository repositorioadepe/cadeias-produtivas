raiz <- normalizePath(file.path(getwd(), "..", ".."))
Sys.setenv(PASTA_PROJETO = raiz)
for (f in c("00_utils.R", "12_cadeia_extras.R", "21_formacao.R", "32_conhecimento.R")) source(file.path(raiz, "R", f), encoding = "UTF-8")

test_that("elo conhecimento separa oferta na região, em outra região e sem mapa", {
  f <- tibble(ano = 2024, id_municipio = c("1", "2", "2"), tipo = c("Técnico", "Superior presencial", "Superior a distância"),
              curso = c("Fruticultura", "Agronomia", "Agronomia"), matriculas = c(10, 20, 999),
              cadeias = c("fruticultura", "fruticultura;coco", "fruticultura"), rd = c("A", "B", "B"))
  v <- tibble(rd = c("A", "C", "C", "C"), cadeia_id = c("fruticultura", "fruticultura", "joias", "gesso"),
              cadeia = c("Fruticultura", "Fruticultura", "Joias", "Gesso"), estagio = "Consolidada")
  r <- conhecimento_cadeia_rd(f, v, tibble(cadeia_id = c("fruticultura", "coco", "gesso")))
  s <- setNames(r$situacao, paste(r$cadeia_id, r$rd))
  expect_equal(s[["fruticultura A"]], "Com oferta na região")
  expect_equal(s[["fruticultura C"]], "Oferta só em outra região")
  expect_equal(s[["joias C"]], "Sem cursos mapeados para a cadeia")
  expect_equal(s[["gesso C"]], "Sem oferta no estado")
  expect_equal(unique(r$matriculas_pe[r$cadeia_id == "fruticultura"]), 30)  # sem o curso a distância
})
test_that("serviços de conhecimento usam classe e subclasse sem contar duas vezes", {
  r <- tibble(ano = 2025, id_municipio = "1", subclasse = c("7210000", "7490103", "7490104"),
              classe = c("72100", "74901", "74901"), vinculos = c(5, 7, 100), estabelecimentos = 1)
  s <- conhecimento_servicos_rd(r, ler_elo_conhecimento(), tibble(id_municipio = "1", rd = "A"))
  expect_equal(sum(s$emprego), 12)
})
