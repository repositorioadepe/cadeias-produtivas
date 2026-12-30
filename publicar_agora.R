# Atualiza e publica o painel das cadeias produtivas da Adepe em segundo plano.
# Abra este arquivo no RStudio e clique em "Source" (ou Ctrl+Shift+S).
# pasta desta cópia no seu computador (ajuste se mudar de lugar)
P <- "C:/Users/jose.vercosa/OneDrive - adepe.pe.gov.br/\u00c1rea de Trabalho/01_Programas ADEPE/Resposit\u00f3rio ADEPE/cadeias-produtivas/cadeias-produtivas"
if (!file.exists(file.path(P, "_targets.R"))) P <- tryCatch(dirname(rstudioapi::getSourceEditorContext()$path), error = function(e) "")
setwd(P)
# conta Google dona do projeto analisesadepe no BigQuery (na 1a vez abre o navegador para autorizar)
Sys.setenv(GARGLE_EMAIL = "dgfiap@adepe.pe.gov.br")
# testa o acesso antes de começar; se falhar, para aqui e nada é publicado
bigrquery::bq_auth(email = "dgfiap@adepe.pe.gov.br")
invisible(bigrquery::bq_project_query("analisesadepe", "SELECT 1 AS ok", quiet = TRUE))
# páginas e arquivos que saíram do site
unlink(file.path(P, c("site/lacunas.qmd", "docs/lacunas.html", "site/_site/lacunas.html", "site/dados/lacunas.csv", "docs/dados/lacunas.csv")))
# mensagem do commit no GitHub: troque a cada atualização
MENSAGEM <- "Elo conhecimento e nucleo da apicultura e da suinocultura"   # sem acentos (vai pela linha de comando)
if (!nzchar(Sys.getenv("GITHUB_PAT"))) Sys.setenv(GITHUB_PAT = rstudioapi::askForPassword("Token do GitHub da conta repositorioadepe"))
# confere a conta do token antes de começar: só a repositorioadepe pode publicar
local({
  r <- httr2::request("https://api.github.com/user") |> httr2::req_auth_bearer_token(Sys.getenv("GITHUB_PAT")) |>
    httr2::req_error(is_error = function(resp) FALSE) |> httr2::req_perform()
  dono <- if (httr2::resp_status(r) == 200) httr2::resp_body_json(r)$login else ""
  if (!identical(tolower(dono), "repositorioadepe")) {
    Sys.unsetenv("GITHUB_PAT")
    stop(if (nzchar(dono)) paste0("Este token é da conta ", dono, ". Rode de novo e use o da conta repositorioadepe.")
         else "O GitHub não aceitou o token (vencido ou incompleto). Rode de novo com um token válido da conta repositorioadepe.", call. = FALSE)
  }
})
# rodada completa (sem PORTFOLIO_ALVOS): entram a matriz NEREUS e os QLs de empresas, exportações e produção
Sys.setenv(PORTFOLIO_PROJETO = normalizePath(P, winslash = "/"), PASTA_PROJETO = normalizePath(P, winslash = "/"), PORTFOLIO_ALVOS = "")
# refaz sempre as saídas em arquivo (páginas das cadeias, bases e JSON do site): são rápidas e
# garantem que nada fique apontando para outra pasta
if (dir.exists(file.path(P, "_targets", "meta"))) targets::tar_invalidate(tidyselect::any_of(c("saida_rds", "saida_diag", "saida_csv", "paginas_cadeias", "saida_raiox", "saida_territorio", "saida_pacote", "saida_resumo_site")))
# para agendar: Sys.setenv(PUBLICAR_AS = "20:00") antes do Source; sem isso, começa na hora
AS <- Sys.getenv("PUBLICAR_AS")
if (nzchar(AS) && !grepl("^([01][0-9]|2[0-3]):[0-5][0-9]$", AS)) stop("PUBLICAR_AS deve ter o formato 20:00")
Sys.setenv(PUBLICAR_INICIO = if (nzchar(AS)) as.character(as.numeric(as.POSIXct(paste(Sys.Date(), AS)))) else "")
log <- file.path(P, "log_publicar.log")
system2(file.path(R.home("bin"), "Rscript.exe"),
        c("-e", shQuote(paste0(
          "source(file.path(Sys.getenv('PORTFOLIO_PROJETO'), 'R', 'rodar_local.R')); executar_local(); ",
          "source(file.path(Sys.getenv('PORTFOLIO_PROJETO'), 'R', 'publicar_github.R'), encoding = 'UTF-8'); ",
          "publicar_github(repo = 'cadeias-produtivas', mensagem = '", gsub("'", " ", MENSAGEM), "')"))),
        stdout = log, stderr = log, wait = FALSE)
Sys.unsetenv(c("PUBLICAR_AS", "PUBLICAR_INICIO"))
message(if (nzchar(AS)) paste0("AGENDADO para as ", AS, " (uns 35 minutos). Deixe o computador ligado e o RStudio aberto.")
        else "Rodando em segundo plano (uns 35 minutos). Para acompanhar: file.info(log)$size")
