# =============================================================================
# Pacote de dados para pesquisadores (página "Baixar dados").
# Monta o dicionário de dados, o LEIA-ME e o zip com todos os indicadores
# a partir do catálogo em config/catalogo_dados.csv e das descrições de
# colunas em config/dicionario_colunas.csv. Roda depois das exportações.
# =============================================================================

montar_pacote_dados <- function(dependencias = NULL, pasta = caminho("site", "dados")) {
  catalogo <- readr::read_csv2(caminho("config", "catalogo_dados.csv"), show_col_types = FALSE)
  glossario <- readr::read_csv2(caminho("config", "dicionario_colunas.csv"), show_col_types = FALSE)
  catalogo <- catalogo[file.exists(file.path(pasta, catalogo$arquivo)), ]

  dic <- purrr::map_dfr(catalogo$arquivo[grepl("\\.csv$", catalogo$arquivo)], function(a) {
    d <- readr::read_csv2(file.path(pasta, a), n_max = 1000, show_col_types = FALSE, progress = FALSE)
    tibble::tibble(arquivo = a, coluna = names(d), tipo = vapply(d, function(x) class(x)[1], ""))
  }) %>%
    dplyr::left_join(glossario, by = "coluna") %>%
    dplyr::mutate(descricao = dplyr::coalesce(descricao, "")) %>%
    dplyr::select(arquivo, coluna, descricao, tipo)
  arq_dic <- file.path(pasta, "dicionario_dados.csv")
  readr::write_excel_csv2(dic, arq_dic)

  ano <- format(Sys.Date(), "%Y")
  leia <- c(
    "Repositório Público da ADEPE - Indicadores de cadeias produtivas de Pernambuco",
    "Agência de Desenvolvimento Econômico de Pernambuco (Adepe)",
    "Elaborado pela Diretoria Geral de Fomento, Inovação e Arranjos Produtivos",
    paste0("Pacote gerado em ", format(Sys.Date(), "%d/%m/%Y"), ". Site: https://repositorioadepe.github.io/cadeias-produtivas/dados.html"),
    "",
    "Formato: CSV em UTF-8, separador ponto e vírgula (;) e decimal vírgula (,).",
    "Abre direto no Excel em português. No R: readr::read_csv2(). No Python: pandas.read_csv(sep=\";\", decimal=\",\").",
    "dicionario_dados.csv descreve cada coluna de cada arquivo.",
    "Metodologia: https://repositorioadepe.github.io/cadeias-produtivas/metodologia.html",
    "",
    paste0("Como citar: AGÊNCIA DE DESENVOLVIMENTO ECONÔMICO DE PERNAMBUCO (ADEPE). Repositório Público da ADEPE: ",
           "indicadores de cadeias produtivas de Pernambuco. Recife: Adepe, ", ano,
           ". Disponível em: https://repositorioadepe.github.io/cadeias-produtivas. Acesso em: (data)."),
    "",
    "Os indicadores são derivados de bases públicas (RAIS, Novo CAGED, CNPJ, ComexStat, IBGE, INEP). Cite também a fonte original.",
    "",
    "Licença: os dados deste pacote estão sob a licença Creative Commons Atribuição 4.0 Internacional (CC BY 4.0).",
    "Podem ser copiados, adaptados e usados para qualquer fim, inclusive comercial, desde que a ADEPE seja citada como fonte.",
    "Texto da licença: https://creativecommons.org/licenses/by/4.0/legalcode.pt",
    "O código que gera os dados está sob a Licença MIT: https://github.com/repositorioadepe/cadeias-produtivas"
  )
  arq_leia <- file.path(pasta, "LEIA-ME.txt")
  writeLines(enc2utf8(leia), arq_leia, useBytes = TRUE)

  arq_zip <- file.path(pasta, "indicadores_adepe.zip")
  unlink(arq_zip)
  arquivos <- c(catalogo$arquivo, "dicionario_dados.csv", "LEIA-ME.txt")
  if (requireNamespace("zip", quietly = TRUE)) {
    zip::zipr(arq_zip, file.path(pasta, arquivos))
  } else {
    old <- setwd(pasta); on.exit(setwd(old), add = TRUE)
    utils::zip(basename(arq_zip), arquivos, flags = "-9jq")
  }
  c(arq_dic, arq_leia, arq_zip)
}
