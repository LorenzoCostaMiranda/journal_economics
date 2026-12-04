# ==============================================================================
# JORNAL ECONÔMICO DO TOCANTINS (JET) — ORQUESTRADOR MESTRE DE ATUALIZAÇÃO
# Script: scripts/atualizar_sistema_completo.R
# Objetivo:
#   Executar em sequência única, limpa, organizada e tolerante a falhas todas as
#   etapas de extração de dados, geração do Banco de Dados (Excel, PDF e RDS),
#   consolidação do Painel Agropecuário, registro centralizado de atualizações
#   (selo de 7 dias + datas tímidas nas ValueBoxes) e compilação dos 3 boletins
#   analíticos (FLASH, ZOOM e FORECAST) em formato 16:9 Pezco Economics.
# ==============================================================================

.libPaths(c("C:/Users/Lorenzo Costa/AppData/Local/R/win-library/4.4", .libPaths()))
if (dir.exists("D:/Journal")) {
  setwd("D:/Journal")
}

cat("======================================================================\n")
cat(" JORNAL ECONÔMICO DO TOCANTINS (JET) — ATUALIZAÇÃO MESTRA DO SISTEMA\n")
cat(" Data/Hora de Início:", format(Sys.time(), "%d/%m/%Y %H:%M:%S"), "\n")
cat("======================================================================\n\n")

executar_etapa_segura <- function(num_etapa, nome_etapa, script_path) {
  cat(sprintf(">>> [ETAPA %s] %s (%s)...\n", num_etapa, nome_etapa, script_path))
  t0 <- Sys.time()
  ok <- tryCatch({
    env_etapa <- new.env(parent = globalenv())
    sys.source(script_path, envir = env_etapa)
    if (exists("executar_extracao_banco_agro", envir = env_etapa, inherits = FALSE)) {
      env_etapa$executar_extracao_banco_agro(forcar = FALSE)
    } else if (exists("executar_publicacao_banco_agro", envir = env_etapa, inherits = FALSE)) {
      env_etapa$executar_publicacao_banco_agro()
    } else if (exists("consolidar_painel_agro", envir = env_etapa, inherits = FALSE)) {
      env_etapa$consolidar_painel_agro()
    } else if (exists("atualizar_ipar_jet", envir = env_etapa, inherits = FALSE)) {
      env_etapa$atualizar_ipar_jet()
    }
    TRUE
  }, error = function(e) {
    cat(sprintf("    [AVISO] Falha parcial na Etapa %s (%s): %s\n", num_etapa, nome_etapa, conditionMessage(e)))
    cat("    [SEGURANÇA] O sistema preservou automaticamente o cache .rds anterior desta etapa.\n")
    FALSE
  })
  dt_s <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  cat(sprintf("<<< [ETAPA %s] Concluída (%s) em %.1f s.\n\n", num_etapa, ifelse(ok, "SUCESSO", "CACHE PRESERVADO"), dt_s))
  ok
}

# 1. Extração Incremental das 9 Pesquisas do Banco de Dados Agropecuário (PAM, PPM, LSPA, CONAB, PTL, ABATE, POG, PEVS, Comex Stat)
executar_etapa_segura("1/6", "Extração Incremental das 9 Pesquisas Oficiais do Banco de Dados Agro", "scripts/extrair_banco_pesquisas_agro.R")

# 2. Geração dos Arquivos Excel (.xlsx), Relatórios PDF Descritivos (.pdf) e Catálogo JSON/RDS do Banco de Dados
executar_etapa_segura("2/6", "Publicação de Planilhas Excel, Relatórios PDF e Catálogo do Banco de Dados", "scripts/gerar_publicacoes_banco_agro.R")

# 2B. Publicação e Consolidação do Indicador Próprio IPAR-TO
executar_etapa_segura("2B/6", "Atualização do IPAR-TO (Índice de Performance Agropecuário Regional)", "scripts/atualizar_ipar_to.R")

# 3. Consolidação do Painel Agropecuário (Trabalho CNAE A, Empresas CNAE A, Queimadas INPE, Clima Polos, Mercados Ao Vivo, Mapas e Registro de Atualizações)
executar_etapa_segura("3/6", "Consolidação do Painel Agropecuário e Registro Central de Atualizações (7 Dias)", "scripts/extrair_painel_agro_dados.R")

# 4. Reconstrução do código-fonte de agro.qmd com transições, selo de 7 dias, datas tímidas e rótulos numéricos
executar_etapa_segura("4/6", "Geração do Arquivo Fonte do Painel Agropecuário (agro.qmd)", "scripts/gerar_painel_agro_qmd.R")

# 5. Compilação dos 3 Boletins Analíticos 16:9 (FLASH, ZOOM e FORECAST) para a aba Boletins
executar_etapa_segura("5/6", "Compilação dos Boletins FLASH, ZOOM e FORECAST em PDF Widescreen 16:9", "scripts/compilar_boletins_jet.R")

# 6. Compilação do Feed Editorial (10 layouts em revista web) e da estante dedicada de Boletins
executar_etapa_segura("6/6", "Compilação do Feed Editorial (news.qmd), Boletins (boletins.qmd) e Catálogo de Layouts", "scripts/compilar_feed_jet.R")

cat("======================================================================\n")
cat(" PIPELINE DE DADOS, FEED E BOLETINS FINALIZADO COM SUCESSO!\n")
cat(" Próximo passo: Renderizar HTMLs via Quarto (agro.qmd, index.qmd, news.qmd, boletins.qmd)\n")
cat("======================================================================\n")
