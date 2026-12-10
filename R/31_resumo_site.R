# =============================================================================
# Resumo para o site da Adepe (resumo_site_adepe.json)
# O bloco HTML de emprego no site institucional lê este arquivo toda vez que
# a página abre, então os números de lá acompanham cada publicação mensal.
# Mesma conta do HTML: saldo do Novo CAGED com ajustes, cadeias com 1.000
# empregos ou mais, exportações sem contar duas vezes um produto que está em
# mais de uma cadeia, e as vocações por RD.
# =============================================================================

exportar_resumo_site <- function(dependencias = NULL, pasta = caminho("site", "dados")) {
  le <- function(a, ...) readr::read_csv2(file.path(pasta, a), show_col_types = FALSE, progress = FALSE, ...)
  nomes <- yaml::read_yaml(caminho("config", "cadeias.yml"))$cadeias
  nomes <- setNames(vapply(nomes, `[[`, "", "nome"), vapply(nomes, `[[`, "", "id"))
  nome <- function(id) ifelse(id %in% names(nomes), nomes[id], id)

  pe <- le("estoque_emprego_pe.csv") %>% mutate(data = as.character(data), ano = as.integer(substr(data, 1, 4)), m = as.integer(substr(data, 6, 7)))
  u <- pe[nrow(pe), ]
  anual <- pe %>% group_by(ano) %>% summarise(saldo = sum(saldo, na.rm = TRUE), .groups = "drop")
  sa <- function(a) anual$saldo[anual$ano == a]

  ec <- le("emprego_cadeia_municipio.csv", col_select = c("ano", "emprego_estado"))
  rais_ano <- max(ec$ano); rais <- ec$emprego_estado[ec$ano == rais_ano][1]

  ini12 <- pe$data[nrow(pe) - 11]
  g <- le("caged_cadeia.csv") %>% mutate(data = as.character(data)) %>% filter(data >= ini12) %>%
    group_by(cadeia_id) %>%
    summarise(saldo = sum(saldo, na.rm = TRUE), sal = sum(salario_admissao * admissoes, na.rm = TRUE) / sum(admissoes, na.rm = TRUE), .groups = "drop")
  est <- le("estoque_emprego_cadeia.csv") %>% mutate(data = as.character(data)) %>% filter(data == max(data)) %>% select(cadeia_id, estoque, var_12m)
  g <- g %>% inner_join(est, by = "cadeia_id") %>% filter(estoque >= 1000)
  lin <- function(d) lapply(seq_len(nrow(d)), function(i) list(nome = unname(nome(d$cadeia_id[i])), estoque = round(d$estoque[i]),
    saldo_12m = d$saldo[i], var_12m = round(d$var_12m[i], 4), salario = round(d$sal[i], 2)))

  e <- le("comex_cadeia.csv", col_types = readr::cols(sh4 = "c", id_municipio = "c", id_pais = "c")) %>% filter(fluxo == "Exportação")
  ae <- max(e$ano)
  ue <- e %>% distinct(ano, id_municipio, sh4, id_pais, fluxo, .keep_all = TRUE)
  paisn <- c("Paises Baixos (Holanda)" = "Países Baixos", "Mexico" = "México")
  top_c <- e %>% filter(ano == ae) %>% group_by(cadeia_id) %>% summarise(v = sum(valor_fob), .groups = "drop") %>% arrange(desc(v)) %>% head(5)
  top_p <- ue %>% filter(ano == ae) %>% group_by(pais) %>% summarise(v = sum(valor_fob), .groups = "drop") %>% arrange(desc(v)) %>% head(5)

  v <- le("vocacoes_cadeias_rd.csv")
  out <- list(
    atualizado_em = format(Sys.Date()),
    ref = list(ano = u$ano, mes = u$m),
    kpi = list(saldo_ano = sa(u$ano), ano_anterior = u$ano - 1L, saldo_ano_anterior = sa(u$ano - 1L),
               saldo_12m = u$saldo_12m, rais_ano = rais_ano, rais_vinculos = rais),
    anual = lapply(which(anual$ano >= 2021), function(i) list(ano = anual$ano[i], saldo = anual$saldo[i], parcial = anual$ano[i] == u$ano)),
    cadeias_alta = lin(arrange(g, desc(saldo)) %>% head(6)),
    cadeias_queda = lin(arrange(g, saldo) %>% head(4)),
    exportacoes = list(ano = ae, total = round(sum(ue$valor_fob[ue$ano == ae])), anterior = round(sum(ue$valor_fob[ue$ano == ae - 1])),
      cadeias = lapply(seq_len(nrow(top_c)), function(i) list(nome = unname(nome(top_c$cadeia_id[i])), valor = round(top_c$v[i]))),
      paises = lapply(seq_len(nrow(top_p)), function(i) list(nome = unname(ifelse(top_p$pais[i] %in% names(paisn), paisn[top_p$pais[i]], top_p$pais[i])), valor = round(top_p$v[i])))),
    vocacoes = lapply(seq_len(nrow(v)), function(i) list(rd = v$rd[i], cad = v$cadeia[i], est = v$estagio[i], tend = v$tendencia[i],
      ind = round(v$indice[i], 1), emp = ifelse(is.na(v$emprego_nucleo[i]), 0, v$emprego_nucleo[i]),
      mun = ifelse(is.na(v$principais_municipios[i]), "", v$principais_municipios[i])))
  )
  arq <- file.path(pasta, "resumo_site_adepe.json")
  jsonlite::write_json(out, arq, auto_unbox = TRUE, digits = NA)
  arq
}
