# =============================================================================
# Elo conhecimento: a oferta de formação, pesquisa e serviços técnicos ligada
# às cadeias.
#
# Por que não entra em cadeias.yml como os outros elos: uma universidade ou um
# laboratório atende várias cadeias ao mesmo tempo. Se o emprego deles entrasse
# em cada cadeia, as mesmas pessoas seriam contadas muitas vezes. Por isso o elo
# é medido de dois jeitos, que não se somam ao emprego das cadeias:
#   1. por cadeia e RD: cursos presenciais e técnicos ligados à cadeia
#      (config/cadeia_cursos.csv), comparados com as vocações de cada RD;
#   2. por RD: emprego nos serviços de conhecimento (config/elo_conhecimento.csv).
# =============================================================================

ESTAGIOS_CONHECIMENTO <- c("Consolidada", "Emergente", "Potencial")

ler_elo_conhecimento <- function(arq = caminho("config", "elo_conhecimento.csv")) {
  readr::read_csv(arq, col_types = "ccc") %>% mutate(codigo = gsub("\\D", "", codigo))
}

# Cursos presenciais e técnicos, uma linha por cadeia x curso x município.
# Os cursos a distância ficam fora: a matrícula é do polo, não de uma escola local.
.cursos_presenciais <- function(formacao) {
  vazio <- tibble(cadeia_id = character(), rd = character(), id_municipio = character(), curso = character(),
                  matriculas = numeric(), cadeias_atendidas = integer())
  if (!NROW(formacao)) return(vazio)
  f <- formacao %>% filter(tipo != "Superior a distância", !is.na(cadeias), nzchar(cadeias))
  if (!nrow(f)) return(vazio)
  f %>% mutate(cadeias_atendidas = lengths(strsplit(cadeias, ";")), cadeia_id = strsplit(cadeias, ";")) %>%
    tidyr::unnest(cadeia_id) %>%
    # o mesmo curso aparece com maiúsculas diferentes no Censo Superior e no Escolar
    group_by(cadeia_id, rd, id_municipio, curso = stringr::str_to_sentence(curso)) %>%
    summarise(matriculas = sum(matriculas, na.rm = TRUE), cadeias_atendidas = max(cadeias_atendidas), .groups = "drop")
}

# Uma linha por RD x cadeia com vocação: há curso ligado à cadeia na região?
# `vocacoes` é a tabela de vocacao_tabela(); `mapa` é config/cadeia_cursos.csv.
conhecimento_cadeia_rd <- function(formacao, vocacoes, mapa) {
  cur <- .cursos_presenciais(formacao)
  por_rd <- cur %>% group_by(cadeia_id, rd) %>%
    summarise(cursos = n_distinct(curso), matriculas = sum(matriculas), municipios_com_oferta = n_distinct(id_municipio), .groups = "drop")
  # cursos mais específicos primeiro (os que atendem menos cadeias)
  nomes <- cur %>% group_by(cadeia_id, rd, curso) %>%
    summarise(matriculas = sum(matriculas), k = max(cadeias_atendidas), .groups = "drop") %>%
    arrange(k, desc(matriculas)) %>% group_by(cadeia_id, rd) %>%
    summarise(principais_cursos = paste(head(curso, 3), collapse = ", "), .groups = "drop")
  estado <- cur %>% group_by(cadeia_id) %>% summarise(matriculas_pe = sum(matriculas), .groups = "drop")
  vocacoes %>% filter(estagio %in% ESTAGIOS_CONHECIMENTO) %>%
    distinct(rd, cadeia_id, cadeia, estagio) %>%
    left_join(por_rd, by = c("cadeia_id", "rd")) %>%
    left_join(nomes, by = c("cadeia_id", "rd")) %>%
    left_join(estado, by = "cadeia_id") %>%
    mutate(across(c(cursos, matriculas, municipios_com_oferta, matriculas_pe), ~ coalesce(as.numeric(.x), 0)),
           principais_cursos = coalesce(principais_cursos, ""),
           situacao = case_when(!cadeia_id %in% mapa$cadeia_id ~ "Sem cursos mapeados para a cadeia",
                                cursos > 0 ~ "Com oferta na região",
                                matriculas_pe > 0 ~ "Oferta só em outra região",
                                TRUE ~ "Sem oferta no estado")) %>%
    arrange(cadeia, match(estagio, ESTAGIOS_CONHECIMENTO), rd)
}

# Emprego formal nos serviços de conhecimento por RD, últimos 11 anos
conhecimento_servicos_rd <- function(rais_pe, codigos, rd, n_anos = 10) {
  r <- rais_pe %>% filter(ano >= max(ano) - n_anos) %>% mutate(id_municipio = as.character(id_municipio))
  cl <- codigos %>% filter(nchar(codigo) == 5); sb <- codigos %>% filter(nchar(codigo) == 7)
  bind_rows(r %>% inner_join(cl, by = c("classe" = "codigo"), keep = TRUE),
            r %>% inner_join(sb, by = c("subclasse" = "codigo"), keep = TRUE)) %>%
    left_join(rd %>% transmute(id_municipio = as.character(id_municipio), rd), by = "id_municipio") %>%
    group_by(ano, rd = coalesce(rd, "Não informada"), eixo, codigo, descricao) %>%
    summarise(emprego = sum(vinculos, na.rm = TRUE), estabelecimentos = sum(estabelecimentos, na.rm = TRUE), .groups = "drop") %>%
    arrange(ano, rd, eixo, codigo)
}
