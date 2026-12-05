######################################################################
### PAINEL DE MONITORAMENTO DE SÍFILIS GESTACIONAL E CONGÊNITA
### Região de Saúde Norte — NVEPI / DIRAPS | Sala de Situação SDS Norte
### Base: SINAN (SIFGENET / SIFICNET) + registro de acompanhamento do painel
### Elaborado por Kamilla Araújo Leite - Sanitarista
### Uma primeira versão deste painel foi elaborada por
###   Bianca Mayra de Moraes Alves Fragoso — Enfermeira, especialista em
###   Vigilância em Saúde (UnB/HUB)
###
### ÍNDICE
###   PASSO 1  — Pacotes
###   PASSO 2  — CONFIGURAÇÃO (o único lugar que normalmente precisa mexer)
###   PASSO 3  — Busca de arquivos pelo nome e leitura do .DBF
###   PASSO 4  — Planilha de UBS (GSAP / UBS / Equipe / IVS) e RAs
###   PASSO 5  — Sinalizações (flags) de pendência
###   PASSO 6  — Funções de apoio (datas, VDRL, históricos)
###   PASSO 7  — Pendências e encaminhamentos (leitura/gravação)
###   PASSO 8  — Leitura do SIFGENET para a triagem
###   PASSO 9  — Regras clínicas (tratamento, desfecho do RN) e falhas
###   PASSO 10 — Ficha de notificação -> preenchimento automático
###   PASSO 11 — Estrutura do banco do painel (dados_sifilis.csv)
###   PASSO 12 — Análise epidemiológica (SINAN completo: perfil, série, diagrama, mapas, boletim)
###   PASSO 13 — Layout (padrão SDS Norte) e telas
###   PASSO 14 — Servidor (cálculos, gráficos, tabelas e relatórios)
###   PASSO 15 — Rodar o painel


######################################################################
### PASSO 1 — PACOTES
######################################################################
options(stringsAsFactors = FALSE)
library(rio)
library(shinydashboard)
library(shiny)
library(shinyjs)
library(shinyWidgets)   # airDatepickerInput / updateAirDateInput
library(tidyverse)
library(lubridate)
library(DT)
library(plotly)
library(jsonlite)
library(readxl)
library(htmltools)
library(glue)
library(htmlwidgets)    # <<< necessário para saveWidget()
library(rlang)          # <<< necessário para enquo()/!!
library(foreign)        # leitura dos .DBF do SINAN
library(stringi)
library(leaflet)        # mapa de calor
library(leaflet.extras) # addHeatmap


######################################################################
### PASSO 2 — CONFIGURAÇÃO
### Mexa só aqui quando mudar nome de arquivo, pasta ou parâmetro.
######################################################################

# Nomes dos arquivos (sem caminho). O painel procura PELO NOME, em qualquer das pastas abaixo.
# Pasta com os bancos do SINAN (SIFGENET*.dbf e SIFICNET*.dbf), ao lado do app.R
PASTA_DADOS <- "dados_historicos"
NOME_SIFGENET <- "SIFGENET"            # sífilis em gestante — banco do ano corrente (SIFGENET.dbf)
NOME_SIFICNET <- "SIFICNET"            # sífilis congênita — banco do ano corrente (SIFICNET.dbf)
ARQ_UBS       <- "planilha_UBS.xlsx"   # GSAP / UBS / Equipe / IVS

# Caminho de rede da pasta do SINAN (o mesmo do Z:), caso o R não enxergue o Z:.
# Use barras "/" — ex.: "//srv-xxx/basedbf". Deixe NA_character_ se não souber.
CAMINHO_REDE_SINAN <- NA_character_

# Outras pastas onde procurar os arquivos (além do Z:, da pasta do app e da pasta de cima)
PASTAS_EXTRAS <- c()   # vazio: as planilhas de apoio ficam na pasta do painel

# Análise epidemiológica
ARQ_NV        <- "nascidos_vivos.xlsx"        # SINASC: colunas ano | ra | nascidos_vivos (opcional)
ARQ_UBS_COORD <- "ubs_gsap_coordenadas.xlsx"  # coordenadas das UBS (mesma do painel de dengue, opcional)
PASTA_CACHE   <- "cache"                      # criada sozinha; guarda as bases do SINAN já lidas
PADRAO_PLANO  <- "plano-de-acao"              # planilha do plano de ação (usa a versão mais recente)

# Login com dois perfis:
#   vigilancia -> vê e edita tudo
#   gsap       -> só leitura, só os casos da própria GSAP, só as abas operacionais
# Usuários e senhas ficam na planilha usuarios.xlsx (colunas: usuario | senha | perfil | gsap)
USAR_LOGIN   <- TRUE
ARQ_USUARIOS <- "usuarios.xlsx"
ABAS_GSAP    <- c("acompanhamento", "monitoramento", "alertas", "pendencias", "falhas")   # abas que o perfil GSAP enxerga
# Pré-natal: nº mínimo de consultas presenciais considerado adequado (definido com a área técnica: 7)
# e idade gestacional máxima para a 1ª consulta (captação precoce: até 12 semanas).
PN_MIN_CONSULTAS   <- 7
IG_MAX_1A_CONSULTA <- 12
# Monitoramento (registro, alertas, pendências, desfechos e triagem): só casos a partir deste ano.
# Os anos anteriores ficam só para a análise epidemiológica (série histórica, diagrama, boletim).
ANO_INICIO_MONITORAMENTO <- 2025

######################################################################
### PASSO 3 — BUSCA DE ARQUIVOS PELO NOME E LEITURA DO .DBF
######################################################################

# Descobre TODAS as unidades (C:, D:, Z: ...) e pastas de rede (\\servidor\pasta) conectadas
# a este computador. Assim o painel acha o SIFGENET/SIFICNET pelo NOME, sem precisar do caminho.
unidades_conectadas <- function() {
  if (.Platform$OS.type != "windows") return(character(0))
  letras <- paste0(LETTERS[4:26], ":/")                       # de D: a Z: (pula A:, B: e C:)
  letras <- letras[vapply(letras, function(l) isTRUE(tryCatch(dir.exists(l), error = function(e) FALSE)), logical(1))]
  out <- tryCatch(suppressWarnings(system2("net", "use", stdout = TRUE, stderr = FALSE)),
                  error = function(e) character(0))
  rede <- unlist(regmatches(out, gregexpr("\\\\\\\\[^ ]+", out)))
  rede <- gsub("\\\\", "/", rede)
  rede <- rede[vapply(rede, function(p) isTRUE(tryCatch(dir.exists(p), error = function(e) FALSE)), logical(1))]
  unique(c(letras, rede))
}
UNIDADES_REDE <- character(0)  

# Pastas onde os arquivos são procurados
PASTAS_BUSCA <- c(
  file.path(getwd(), PASTA_DADOS),   # dados_historicos: bancos do SINAN
  getwd()                            # pasta do app.R: planilhas de apoio
)
PASTAS_SINAN <- character(0)

# Procura um arquivo pelo NOME nas pastas indicadas (ignora maiúscula/minúscula).
# 'nome' pode vir com ou sem extensão; 'ext' define as extensões aceitas.
achar_arquivo <- function(nome, pastas = PASTAS_BUSCA, ext = NULL) {
  pastas <- unique(pastas[!is.na(pastas) & dir.exists(pastas)])
  alvos  <- if (is.null(ext)) tolower(nome)
  else tolower(paste0(tools::file_path_sans_ext(nome), ".", ext))
  bate <- function(f) f[tolower(basename(f)) %in% alvos]
  # 0) caminho direto (Windows não diferencia maiúscula/minúscula)
  for (p in pastas) for (a in alvos) {
    f <- file.path(p, a)
    if (file.exists(f)) return(normalizePath(f, winslash = "/", mustWork = FALSE))
  }
  # 1) listando a pasta
  for (p in pastas) {
    f <- bate(list.files(p, full.names = TRUE))
    if (length(f)) return(f[1])
  }
  # 1b) nas unidades de rede: só um nível de subpasta (varrer tudo seria muito lento)
  for (p in intersect(pastas, PASTAS_SINAN)) {
    subs <- tryCatch(list.dirs(p, recursive = FALSE), error = function(e) character(0))
    for (sp in subs) {
      f <- tryCatch(bate(list.files(sp, full.names = TRUE)), error = function(e) character(0))
      if (length(f)) return(f[1])
    }
  }
  # 2) nas subpastas (menos no servidor do SINAN)
  for (p in setdiff(pastas, PASTAS_SINAN)) {
    f <- tryCatch(bate(list.files(p, recursive = TRUE, full.names = TRUE)),
                  error = function(e) character(0))
    if (length(f)) return(f[order(nchar(f))][1])   # o mais "raso" primeiro
  }
  NA_character_
}

# Lê um .DBF do SINAN e corrige acentuação (SINAN exporta em latin1)
ler_dbf <- function(arq) {
  df <- foreign::read.dbf(arq, as.is = TRUE)
  df[] <- lapply(df, function(x) {
    if (is.character(x)) iconv(x, from = "latin1", to = "UTF-8", sub = "") else x
  })
  df
}



######################################################################
### PASSO 4 — PLANILHA DE UBS (GSAP / UBS / EQUIPE / IVS) E RAs
######################################################################

RA_OPTS <- c("Fercal", "Sobradinho II", "Sobradinho I", "Planaltina", "Arapoanga", "Fora de Área")
RA_NORTE <- setdiff(RA_OPTS, "Fora de Área")

# Planilha de UBS: aceita a coluna IVS (atualizada) ou IVT (versão antiga)
arq_ubs <- achar_arquivo(ARQ_UBS)
ubs_ref <- tryCatch({
  if (is.na(arq_ubs)) stop("arquivo não encontrado nas pastas de busca")
  raw <- readxl::read_excel(arq_ubs, col_types = "text")
  col_ivs <- intersect(c("IVS", "ivs", "IVT", "ivt"), names(raw))
  raw |>
    dplyr::transmute(
      GSAP   = as.character(GSAP),
      UBS    = as.character(UBS),
      Equipe = as.character(Equipe),
      IVS    = if (length(col_ivs)) as.character(.data[[col_ivs[1]]]) else NA_character_
    ) |>
    dplyr::distinct()
}, error = function(e) {
  warning("Não consegui ler ", ARQ_UBS, ": ", conditionMessage(e))
  data.frame(GSAP=character(), UBS=character(), Equipe=character(), IVS=character())
})

# Cor do IVS: aceita texto (Alta/Média/Baixa) ou número (0 a 1)
cor_ivs <- function(ivs) {
  num <- suppressWarnings(as.numeric(gsub(",", ".", ivs)))
  if (!is.na(num)) {
    if (num >= 0.4) return("red")
    if (num >= 0.3) return("orange")
    return("green")
  }
  if (grepl("ALTA|MUITO", ivs, ignore.case = TRUE)) "red"
  else if (grepl("M[EÉ]DIA", ivs, ignore.case = TRUE)) "orange" else "green"
}



######################################################################
### PASSO 5 — SINALIZAÇÕES (FLAGS) DE PENDÊNCIA
######################################################################

FLAGS <- c(
  "Reiniciar tratamento materno",
  "Falta tratamento do parceiro",
  "Seguimento da criança",
  "Falta de notificação (mãe/criança)",
  "Notificação de SC",
  "Notificação de SG",
  "Aguardar nascimento do bebê para desfecho",
  "Situação de rua / vulnerabilidade social",
  "Não iniciou pré-natal / difícil adesão",
  "Aguardando resposta da UBS",
  "Informações inconsistentes no PEC/SINAN",
  "Aborto",
  "Outros"
)

SC_DPP_WINDOW <- 30



######################################################################
### PASSO 6 — FUNÇÕES DE APOIO (DATAS, VDRL, HISTÓRICOS)
######################################################################

`%||%` <- function(x, y) { if (is.null(x) || length(x) == 0) y else x }

novo_id <- function() {
  ts <- format(Sys.time(), "%Y%m%d%H%M%OS3")
  ts <- gsub("\\D", "", ts)  # remove ponto e qualquer não-dígito
  paste0("id_", ts, "_", sample(1000:9999, 1))
}
.valid_id <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; grepl("^id_\\d{17,}_\\d{4}$", x, perl=TRUE) }
novo_id_pend <- function() {
  ts <- format(Sys.time(), "%Y%m%d%H%M%OS3")
  ts <- gsub("\\D", "", ts)
  paste0("p_", ts, "_", sample(1000:9999, 1))
}

is_blank_scalar <- function(x) is.null(x) || (is.character(x) && length(x)==1 && trimws(x) == "")

as_date_or_na <- function(x) {
  NA_Date_ <- as.Date(NA)
  if (is.null(x)) return(NA_Date_)                                     # campo de data vazio na tela
  if (length(x) == 0) return(as.Date(character()))                   # coluna vazia (ex.: CSV sem linhas)
  
  parse_char <- function(s) {
    if (is.na(s) || !nzchar(s <- trimws(as.character(s)))) return(NA_Date_)
    # Normaliza separadores para facilitar matching
    s2 <- gsub("[.]", "/", s)  # 31.10.2025 -> 31/10/2025
    s3 <- gsub("-", "/", s2)   # 2025-10-31 -> 2025/10/31
    
    # 1) yyyy-mm-dd (ou yyyy/mm/dd) — padrão do airDatepicker quando seleciona no calendário
    d <- suppressWarnings(as.Date(s,  format = "%Y-%m-%d")); if (!is.na(d)) return(d)
    d <- suppressWarnings(as.Date(s3, format = "%Y/%m/%d")); if (!is.na(d)) return(d)
    
    # 2) dd/mm/yyyy e dd-mm-yyyy (entrada manual mais comum no Brasil)
    d <- suppressWarnings(as.Date(s2, format = "%d/%m/%Y")); if (!is.na(d)) return(d)
    
    # 3) yyyy/mm/dd (alguns usuários digitam assim)
    d <- suppressWarnings(as.Date(s3, format = "%Y/%m/%d")); if (!is.na(d)) return(d)
    
    # 4) Tenta lubridate como fallback, sem warnings
    if (requireNamespace("lubridate", quietly = TRUE)) {
      d <- suppressWarnings(lubridate::ymd(s, quiet = TRUE)); if (!is.na(d)) return(as.Date(d))
      d <- suppressWarnings(lubridate::dmy(s, quiet = TRUE)); if (!is.na(d)) return(as.Date(d))
    }
    NA_Date_
  }
  
  # Vetorizada, sem chamar as.Date() “genérico”
  if (inherits(x, "Date")) return(as.Date(x))
  if (inherits(x, "POSIXt")) return(as.Date(x))
  if (is.numeric(x) && length(x)) return(as.Date(x, origin = "1970-01-01"))
  if (is.character(x)) return(as.Date(vapply(x, parse_char, FUN.VALUE = as.Date(NA))))
  if (length(x) <= 1) return(NA_Date_)
  return(as.Date(vapply(x, parse_char, FUN.VALUE = as.Date(NA))))
}


safe_date_label <- function(x) { d <- as_date_or_na(x); if (length(d)==0 || is.na(d[1])) "—" else format(d[1], "%d/%m/%Y") }

nova_linha_vdrl <- function() data.frame(Data = as.Date(NA), Valor = "", Observacao = "", stringsAsFactors = FALSE)

hist_to_json <- function(df) {
  df2 <- df %>% mutate(Data = as.character(Data)) %>% filter(!(is.na(Data) & Valor == "" & Observacao == ""))
  if (nrow(df2) == 0) NA_character_ else as.character(jsonlite::toJSON(df2, dataframe = "rows", auto_unbox = TRUE, na = "null"))
}

json_to_hist <- function(js) {
  if (is_blank_scalar(js) || is.na(js)) return(nova_linha_vdrl())
  out <- try(jsonlite::fromJSON(js), silent = TRUE)
  if (inherits(out, "try-error") || is.null(out)) return(nova_linha_vdrl())
  out %>% mutate(Data = as_date_or_na(Data)) %>% select(Data, Valor, Observacao) %>% bind_rows(nova_linha_vdrl())
}

normalize_vdrl_value <- function(x) {
  if (is.null(x)) return(character(0))
  x <- as.character(x); x[is.na(x)] <- ""; x <- toupper(trimws(x))
  x <- gsub("\\s+", "", x)
  x <- gsub("^N[AÃ]OREAGENTE$|^N\\.?REAGENTE$", "NR", x)
  x <- gsub("^([0-9]+)[/\\-]([0-9]+)$", "\\1:\\2", x)
  x
}

has_two_recent_NR <- function(df_hist) {
  if (is.null(df_hist)) return(FALSE)
  df2 <- df_hist %>%
    mutate(Data = as_date_or_na(Data), Valor = normalize_vdrl_value(Valor)) %>%
    filter(!is.na(Data), Valor != "") %>% arrange(Data)
  if (nrow(df2) < 2) return(FALSE)
  tail_vals <- tail(df2$Valor, 2)
  all(tail_vals == "NR")
}

edit_generic <- function(info, df_fun) {
  # guarda-chuva contra edições inválidas
  if (is.null(info) || is.null(info$row) || is.null(info$col)) return(invisible())
  
  df <- df_fun()
  df[info$row, info$col] <- DT::coerceValue(info$value, df[info$row, info$col])
  
  if (identical(colnames(df)[info$col], "Valor")) {
    df[info$row, "Valor"] <- normalize_vdrl_value(df[info$row, "Valor"])
    v <- as.character(df[info$row, "Valor"])
    v[is.na(v)] <- ""  # evita NA no if abaixo
    
    # Se não for NR nem padrão n:n, avisa (sem quebrar o app)
    if (!grepl("^NR$|^[0-9]+:[0-9]+$", v, perl = TRUE)) {
      showNotification("Use 1:2, 1:4, ... ou 'NR' (não reagente).", type = "warning")
    }
  }
  df_fun(df)
}


last_vdrl_child_cat <- function(js) {
  h <- json_to_hist(js) %>% dplyr::filter(!is.na(Data), trimws(Valor) != "") %>% dplyr::arrange(Data)
  if (nrow(h) == 0) return("Sem dado")
  v <- normalize_vdrl_value(tail(h$Valor, 1))
  if (identical(v, "NR")) "NR" else "Reagente"
}

parse_flags <- function(js) {
  if (is_blank_scalar(js) || is.na(js)) return(character(0))
  out <- try(jsonlite::fromJSON(js), silent = TRUE)
  if (inherits(out, "try-error") || is.null(out)) character(0) else as.character(out)
}

flags_to_text <- function(js_flags, obs) {
  v <- parse_flags(js_flags)
  partes <- character(0)
  if (length(v)) partes <- c(partes, paste(v, collapse = " · "))
  if (!is_blank_scalar(obs) && !is.na(obs) && nzchar(obs)) partes <- c(partes, paste0("Obs: ", obs))
  if (!length(partes)) "" else paste(partes, collapse = " | ")
}

norm_str <- function(x) { x <- as.character(x); x[is.na(x)] <- NA_character_; trimws(toupper(x)) }
blank_to_na <- function(x) { x <- as.character(x); x[trimws(x) == ""] <- NA_character_; x }
show_or_blank <- function(x) ifelse(is.na(x) | trimws(x) == "", "", x)

repair_ids <- function(df) {
  if (!"id_registro" %in% names(df)) return(df)
  df$id_registro <- as.character(df$id_registro)
  bad <- is.na(df$id_registro) | trimws(df$id_registro)=="" | !.valid_id(df$id_registro)
  if (any(bad)) {
    new_ids <- replicate(sum(bad), novo_id())
    while (any(new_ids %in% df$id_registro[!bad])) {
      dup <- new_ids %in% df$id_registro[!bad]
      new_ids[dup] <- replicate(sum(dup), novo_id())
    }
    df$id_registro[bad] <- new_ids
  }
  df
}

na_to_empty <- function(x){
  y <- as.character(x)
  y[is.na(y) | toupper(trimws(y)) %in% c("", "NA", "N/A", "<NA>")] <- ""
  y
}

norm_key <- function(x) tolower(trimws(as.character(x)))

# ---------- HELPERS VDRL GESTANTE ----------
.monthly_seq_until <- function(base_date, end_at) {
  base_date <- as_date_or_na(base_date)
  end_at    <- as_date_or_na(end_at)
  if (is.na(base_date) || is.na(end_at)) return(as.Date(character()))
  start <- base_date %m+% months(1)
  if (end_at < start) return(as.Date(character()))
  seq.Date(from = start, to = end_at, by = "month")
}

# Próximo VDRL da gestante (pré-natal): mensal até o parto, sem "pular" para hoje
next_vdrl_gestante_due <- function(hist_df, data_diag, data_parto) {
  d_diag  <- as_date_or_na(data_diag)
  d_parto <- as_date_or_na(data_parto)
  if (is.na(d_diag)) return(as.Date(NA))
  if (!is.na(d_parto)) return(as.Date(NA))
  
  # Última data realizada (se não há histórico, usa o diagnóstico)
  last_done <- d_diag
  if (!is.null(hist_df) && "Data" %in% names(hist_df)) {
    d <- as_date_or_na(hist_df$Data)
    d <- d[!is.na(d)]
    if (length(d)) last_done <- max(c(d, d_diag), na.rm = TRUE)
  }
  
  # Se já houve parto e o último VDRL é no dia do parto ou depois, não há novo devido
  if (!is.na(d_parto) && last_done >= d_parto) return(as.Date(NA))
  
  # Próximo = 1 mês após o último realizado
  due <- last_done %m+% months(1)
  
  # Nunca agenda depois do parto
  if (!is.na(d_parto) && due > d_parto) due <- d_parto
  
  return(due)
}


norm_logi <- function(x){
  if (is.logical(x)) return(x)
  x_chr <- toupper(trimws(as.character(x)))
  dplyr::case_when(
    x_chr %in% c("1","T","TRUE","S","SIM","Y","YES") ~ TRUE,
    x_chr %in% c("0","F","FALSE","N","NAO","NÃO","NO") ~ FALSE,
    is.na(x_chr) | x_chr %in% c("", "NA", "NULL") ~ NA,
    TRUE ~ NA
  )
}





######################################################################
### PASSO 7 — PENDÊNCIAS E ENCAMINHAMENTOS (LEITURA/GRAVAÇÃO)
######################################################################

PEND_STATUS  <- c("A Fazer", "Em andamento", "Aguardando retorno", "Concluído", "Cancelado")
PEND_PRIOR   <- c("Alta", "Normal", "Baixa")
RESP_TIPOS   <- c("UBS", "Área Técnica", "Outro", "")

MOTIVOS_CONCL <- c(
  "Resolvido pela UBS",
  "Orientação repassada / sem necessidade de novo contato",
  "Encaminhado e resolvido por outra área",
  "Sem retorno adicional necessário"
)
MOTIVOS_CANC <- c(
  "Flag aberta por engano",
  "Informação duplicada",
  "Perdeu objeto (não se aplica mais ao caso)"
)

pend_template <- data.frame(
  id_pendencia     = character(),
  id_registro      = character(),
  tipo_flag        = character(),
  status           = character(),
  prioridade       = character(),
  responsavel_tipo = character(),
  responsavel_id   = character(),
  canal            = character(),
  sla_data         = as.Date(character()),
  criado_em        = as.Date(character()),
  atualizado_em    = as.Date(character()),
  # campos adicionais
  numero_sei           = character(),
  enviado_em           = as.Date(character()),
  respondido_em        = as.Date(character()),
  motivo_encerramento  = character(),
  nota_encerramento    = character(),
  data_conclusao       = as.Date(character()),
  # snapshot do caso (deixe em branco no template!)
  nome_gestante_snap = character(),
  gsap_snap          = character(),
  ubs_snap           = character(),
  equipe_snap        = character(),
  stringsAsFactors = FALSE
)


pend_log_template <- data.frame(
  id_pendencia  = character(),
  data_evento   = as.POSIXct(character()),
  acao          = character(),
  autor         = character(),
  detalhe       = character(),
  stringsAsFactors = FALSE
)

ensure_cols_like <- function(df, tmpl) {
  for (nm in names(tmpl)) if (!nm %in% names(df)) {
    proto <- tmpl[[nm]]
    if (inherits(proto, "Date"))         df[[nm]] <- as.Date(rep(NA, nrow(df)))
    else if (inherits(proto, "POSIXct")) df[[nm]] <- as.POSIXct(rep(NA, nrow(df)), tz = "UTC")
    else if (is.numeric(proto))          df[[nm]] <- as.numeric(rep(NA, nrow(df)))
    else                                 df[[nm]] <- as.character(rep(NA, nrow(df)))
  }
  extras <- setdiff(names(df), names(tmpl))
  df[, c(names(tmpl), extras), drop = FALSE]
}

write_pend     <- function(df) write.csv(df, "pendencias.csv", row.names = FALSE, na = "")

write_pend_log <- function(df) { df$data_evento <- as.POSIXct(df$data_evento, tz = "UTC"); write.csv(df, "pendencias_log.csv", row.names = FALSE, na = "") }


read_pend <- function() {
  if (file.exists("pendencias.csv")) {
    df <- read.csv("pendencias.csv", stringsAsFactors = FALSE)
    if (!nrow(df)) return(pend_template)
    df <- ensure_cols_like(df, pend_template)
    df$id_pendencia <- as.character(trimws(df$id_pendencia))
    df$id_registro  <- as.character(trimws(df$id_registro))
    df$tipo_flag    <- as.character(df$tipo_flag)
    df$status       <- as.character(df$status)
    df$prioridade   <- as.character(df$prioridade)
    df$responsavel_tipo <- as.character(df$responsavel_tipo)
    df$responsavel_id   <- as.character(df$responsavel_id)
    df$canal            <- as.character(df$canal)
    df$sla_data      <- as_date_or_na(df$sla_data)
    df$criado_em     <- as_date_or_na(df$criado_em)
    df$atualizado_em <- as_date_or_na(df$atualizado_em)
    df$numero_sei    <- as.character(df$numero_sei)
    df$enviado_em    <- as_date_or_na(df$enviado_em)
    df$respondido_em <- as_date_or_na(df$respondido_em)
    df$motivo_encerramento <- as.character(df$motivo_encerramento)
    df$nota_encerramento   <- as.character(df$nota_encerramento)
    df$data_conclusao      <- as_date_or_na(df$data_conclusao)
    df$status[!df$status %in% PEND_STATUS]        <- "A Fazer"
    df$prioridade[!df$prioridade %in% PEND_PRIOR] <- "Normal"
    write_pend(df)
    df
  } else pend_template
}
try({ tmp <- read_pend(); write_pend(tmp) }, silent = TRUE)

read_pend_log <- function() {
  if (file.exists("pendencias_log.csv")) {
    df <- read.csv("pendencias_log.csv", stringsAsFactors = FALSE)
    if (!nrow(df)) return(pend_log_template)
    df <- ensure_cols_like(df, pend_log_template)
    df$id_pendencia <- as.character(trimws(df$id_pendencia))
    df$data_evento  <- suppressWarnings(as.POSIXct(df$data_evento, tz = "UTC"))
    if (any(is.na(df$data_evento) & nzchar(df$data_evento))) {
      df$data_evento <- suppressWarnings(as.POSIXct(df$data_evento, tz = "UTC", format = "%Y-%m-%d %H:%M:%S"))
    }
    df$acao   <- as.character(df$acao)
    df$autor  <- as.character(df$autor)
    df$detalhe<- as.character(df$detalhe)
    write_pend_log(df)
    df
  } else pend_log_template
}
try({ tmp2 <- read_pend_log(); write_pend_log(tmp2) }, silent = TRUE)


sla_por_flag <- function(flag) {
  flag <- trimws(flag)
  dias <- dplyr::case_when(
    flag %in% c("Reiniciar tratamento materno") ~ 7,
    flag %in% c("Não iniciou pré-natal / difícil adesão") ~ 7,
    flag %in% c("Falta tratamento do parceiro") ~ 30,
    flag %in% c("Seguimento da criança") ~ 30,
    flag %in% c("Falta de notificação (mãe/criança)") ~ 10,
    flag %in% c("Informações inconsistentes no PEC/SINAN") ~ 10,
    flag %in% c("Notificação de SC", "Notificação de SG") ~ 7,
    flag %in% c("Aguardar nascimento do bebê para desfecho") ~ 14,
    flag %in% c("Situação de rua / vulnerabilidade social") ~ 14,
    flag %in% c("Aguardando resposta da UBS") ~ 14,
    TRUE ~ 14
  )
  Sys.Date() + lubridate::days(dias)
}

minuta_texto <- function(caso, pend) {
  # Usa dados do caso, mas cai para o snapshot da pendência se necessário
  nome_g <- caso$nome_gestante %||% pend$nome_gestante_snap %||% ""
  gsap   <- caso$gsap           %||% pend$gsap_snap           %||% ""
  ubs    <- caso$ubs            %||% pend$ubs_snap            %||% ""
  equipe <- caso$equipe         %||% pend$equipe_snap         %||% ""
  notif_m <- caso$numero_notificacao     %||% "-"
  notif_r <- caso$numero_notificacao_rn  %||% "-"
  classi  <- caso$classificacao_sifilis  %||% "-"
  diag    <- safe_date_label(caso$data_diagnostico)
  parto   <- safe_date_label(caso$data_parto)
  prazo   <- safe_date_label(pend$sla_data)
  canal   <- pend$canal %||% "SEI/e-mail"
  
  glue::glue(
    "Assunto: {pend$tipo_flag} — {nome_g} (UBS: {ubs}, Equipe: {equipe})

Prezados(as),

Identificamos a pendência \"{pend$tipo_flag}\" referente ao caso:
- Gestante: {nome_g}
- Nº Notificação (gestante/RN): {notif_m} / {notif_r}
- GSAP/UBS/Equipe: {gsap} / {ubs} / {equipe}
- Classificação: {classi}
- Diagnóstico: {diag}
- Parto (se houver): {parto}

Solicitamos, por gentileza, as seguintes providências/retornos:
1) ______________________________________
2) ______________________________________

Prazo sugerido: {prazo}.
Canal de resposta: {canal}.

Atenciosamente,
Vigilância em Saúde"
  )
}




######################################################################
### PASSO 8 — LEITURA DO SIFGENET PARA A TRIAGEM
######################################################################
ler_sifgenet_seguro <- function() {
  # junta os bancos de cada ano do monitoramento: SIFGENET_2025, SIFGENET_2026 ... (achados pelo nome)
  anos_tri <- ANO_INICIO_MONITORAMENTO:as.integer(format(Sys.Date(), "%Y"))
  arqs_tri <- vapply(paste0(NOME_SIFGENET, "_", anos_tri), function(n) achar_arquivo(n, ext = "dbf"), character(1))
  arqs_tri <- unname(arqs_tri[!is.na(arqs_tri)])
  if (!length(arqs_tri)) {                       # se não houver arquivos por ano, usa o SIFGENET.dbf
    a <- achar_arquivo(NOME_SIFGENET, ext = "dbf")
    if (!is.na(a)) arqs_tri <- a
  }
  if (!length(arqs_tri)) {
    warning("Nenhum arquivo ", NOME_SIFGENET, "_<ano>.dbf encontrado na pasta ", PASTA_DADOS)
    return(NULL)
  }
  
  out <- tryCatch({
    df <- dplyr::bind_rows(lapply(arqs_tri, function(a) {
      x <- ler_dbf(a)
      if (!nrow(x)) return(NULL)
      x[] <- lapply(x, as.character)             # mesmo tipo em todos os anos
      x
    }))
    attr_arquivo <- list(caminho = paste(basename(arqs_tri), collapse = " + "),
                         data = max(file.mtime(arqs_tri)))
    
    id_municip <- (53) 
    id_bairros <- c(275, 276, 277, 216, 217, 218, 219, 220, 221, 222,
                    266, 267, 268, 269, 274, 271, 272, 273, 270)
    nomes_bairros <- c("PLANALTINA", "SOBRADINHO", "FERCAL", "SOBRADINHO II",
                       "ARAPOANGAS", "ARAPONGA", "ARAPOANGA")
    id_distritos <- c(11, 17, 34, 435, 568)
    
    if (!"NM_BAIRRO" %in% names(df)) df$NM_BAIRRO <- NA_character_
    
    
    df <- df %>%
      dplyr::filter(SG_UF %in% id_municip)
    
    
    df_filtrado <- df %>%
      dplyr::filter(
        ID_DISTRIT %in% id_distritos |
          (is.na(ID_DISTRIT) | ID_DISTRIT == "") & (
            ID_BAIRRO %in% id_bairros |
              (is.na(ID_BAIRRO) | ID_BAIRRO == "") &
              grepl(paste(nomes_bairros, collapse = "|"), toupper(NM_BAIRRO))
          )
      )
    
    df_filtrado$RA_SUGERIDA <- ra_analise(df_filtrado$NM_BAIRRO, df_filtrado$ID_DISTRIT)
    df_filtrado$RA_SUGERIDA[df_filtrado$RA_SUGERIDA == "RA não identificada"] <- NA
    attr(df_filtrado, "arquivo") <- attr_arquivo
    df_filtrado
  }, error = function(e) {
    warning("Não consegui ler SIFGENET.dbf: ", conditionMessage(e))
    NULL
  })
  
  out
}

# pega o valor de uma "coluna" do SIFGENET ignorando espaços e variações de nome
get_sif_col <- function(df_row, patterns) {
  # patterns: vetor de nomes possíveis, ex: c("DT_DIAGN", "DT_DIAG", "DTDIAGN")
  nm <- names(df_row)
  nm_clean <- toupper(trimws(nm))
  
  pats <- toupper(trimws(patterns))
  
  idx <- which(nm_clean %in% pats)
  if (length(idx) == 0) return(NA_character_)
  
  as.character(df_row[[ idx[1] ]])
}


# converte datas do SIFGENET (aceita Date, "dd/mm/yyyy", "yyyy-mm-dd", "yyyymmdd")
sifgenet_date <- function(x) {
  if (inherits(x, "Date")) return(as.Date(x))
  
  x <- as.character(x)
  x[trimws(x) == ""] <- NA
  
  # tenta direto
  d1 <- suppressWarnings(as.Date(x))
  if (!all(is.na(d1))) return(d1)
  
  # dd/mm/yyyy
  d2 <- suppressWarnings(as.Date(x, format = "%d/%m/%Y"))
  if (!all(is.na(d2))) return(d2)
  
  # yyyy-mm-dd
  d3 <- suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
  if (!all(is.na(d3))) return(d3)
  
  # yyyymmdd (muito comum em DBF)
  d4 <- suppressWarnings(as.Date(x, format = "%Y%m%d"))
  if (!all(is.na(d4))) return(d4)
  
  as.Date(NA)
}

# RA a partir do bairro do SINAN; o que não for da Região Norte vira "Fora de Área"
ra_do_sinan <- function(bairro) {
  b <- toupper(stringi::stri_trans_general(trimws(as.character(bairro)), "Latin-ASCII"))
  dplyr::case_when(
    is.na(b) | b == ""                      ~ NA_character_,
    grepl("ARAPOANGA|ARAPONGA", b)          ~ "Arapoanga",
    grepl("FERCAL", b)                      ~ "Fercal",
    grepl("SOBRADINHO II|SOBRADINHO 2", b)  ~ "Sobradinho II",
    grepl("SOBRADINHO", b)                  ~ "Sobradinho I",
    grepl("PLANALTINA", b)                  ~ "Planaltina",
    TRUE                                    ~ "Fora de Área"
  )
}

eh_fora_area <- function(ra) {
  r <- toupper(stringi::stri_trans_general(trimws(as.character(ra)), "Latin-ASCII"))
  !is.na(r) & r != "" & grepl("FORA", r)
}



######################################################################
### PASSO 9 — REGRAS CLÍNICAS E FALHAS
### NT 14/2023-MS (intervalo 7 a 9 dias), NI 2/2017-SVS/MS (definição de SC),
### Plano Distrital de Resposta Intensificada à Sífilis Congênita.
######################################################################

EXAMES_DIAG <- c("", "Teste rápido (TR)", "VDRL", "TR + VDRL", "Outro não treponêmico")
TRIMESTRES  <- c("", "1º trimestre", "2º trimestre", "3º trimestre", "No parto", "No aborto", "Ignorado")
RESULT_TR   <- c("", "Reagente", "Não reagente")

# Idade gestacional (semanas) na data do diagnóstico, a partir da DUM
ig_semanas <- function(dum, data_ref) {
  dum <- as_date_or_na(dum); data_ref <- as_date_or_na(data_ref)
  out <- as.numeric(data_ref - dum) / 7
  out[!is.na(out) & (out < 0 | out > 45)] <- NA
  out
}

# Trimestre gestacional: 1º (< 14 sem), 2º (14 a 27 sem), 3º (>= 28 sem)
trimestre_de <- function(ig) {
  dplyr::case_when(
    is.na(ig) ~ NA_character_,
    ig < 14   ~ "1º trimestre",
    ig < 28   ~ "2º trimestre",
    TRUE      ~ "3º trimestre"
  )
}

# Título do VDRL em número: "1:16" -> 16, "NR" -> 0
titulo_num <- function(x) {
  v <- normalize_vdrl_value(x)
  out <- rep(NA_real_, length(v))
  out[v == "NR"] <- 0
  m <- regmatches(v, regexec("^1:([0-9]+)$", v))
  for (i in seq_along(m)) if (length(m[[i]]) == 2) out[i] <- as.numeric(m[[i]][2])
  so_num <- grepl("^[0-9]+$", v)
  out[so_num] <- as.numeric(v[so_num])
  out
}

# Último título registrado num histórico (data.frame Data/Valor)
ultimo_titulo <- function(hist_df) {
  if (is.null(hist_df) || !NROW(hist_df)) return(NA_real_)
  h <- hist_df
  h$Data  <- as_date_or_na(h$Data)
  h$Valor <- normalize_vdrl_value(h$Valor)
  h <- h[h$Valor != "", , drop = FALSE]
  if (!nrow(h)) return(NA_real_)
  h <- h[order(h$Data, na.last = FALSE), , drop = FALSE]
  titulo_num(tail(h$Valor, 1))
}

# Nº de consultas de pré-natal (aceita o número e as categorias antigas)
n_consultas <- function(x) {
  y <- toupper(trimws(as.character(x)))
  out <- suppressWarnings(as.numeric(y))
  out[y %in% c("NENHUMA")] <- 0
  out
}
pn_abaixo_minimo <- function(x) {
  y <- toupper(trimws(as.character(x)))
  n <- n_consultas(x)
  (!is.na(n) & n < PN_MIN_CONSULTAS) | y %in% c("1-5")
}

esquema_3_doses <- function(cls) {
  cls %in% c("Terciária", "Latente Tardia", "Ignorado")
}

# Status do tratamento + motivo.
# Adequado = penicilina benzatina, esquema completo para o estágio, intervalo de 7 a 9 dias,
# INICIADO ATÉ 30 DIAS ANTES DO PARTO e concluído antes do parto.
calc_tratamento <- function(classificacao, d1, d2, d3, d_parto = NA, dpp = NA, today = Sys.Date()) {
  eh3 <- esquema_3_doses(classificacao %||% "")
  d1 <- as_date_or_na(d1); d2 <- as_date_or_na(d2); d3 <- as_date_or_na(d3)
  d_parto <- as_date_or_na(d_parto); dpp <- as_date_or_na(dpp)
  if (!length(d_parto)) d_parto <- as.Date(NA)
  if (!length(dpp)) dpp <- as.Date(NA)
  res <- function(st, mot = "") list(status = st, motivo = mot)
  
  janela <- function(a, b) {
    if (is.na(a) || is.na(b)) return(NA)
    dd <- as.numeric(b - a); dd >= 7 && dd <= 9
  }
  
  # ---- 1) status pelo esquema (como antes)
  st <- "Em andamento"; mot <- ""
  if (!eh3) {
    st <- if (is.na(d1)) "Não iniciado" else "Completo"
  } else if (is.na(d1) && is.na(d2) && is.na(d3)) {
    st <- "Não iniciado"
  } else {
    j12 <- janela(d1, d2); j23 <- janela(d2, d3)
    if (!is.na(d1) && !is.na(d2) && !is.na(d3)) {
      if (isTRUE(j12) && isTRUE(j23)) st <- "Completo"
      else { st <- "Tratamento inadequado"; mot <- "Intervalo entre doses fora de 7 a 9 dias" }
    } else if ((!is.na(j12) && !isTRUE(j12)) || (!is.na(j23) && !isTRUE(j23))) {
      st <- "Tratamento inadequado"; mot <- "Intervalo entre doses fora de 7 a 9 dias"
    } else if (!is.na(d1) && is.na(d2) && today > (d1 + 9)) {
      st <- "Abandonou"; mot <- "Mais de 9 dias sem a 2ª dose — reiniciar esquema"
    } else if (!is.na(d2) && is.na(d3) && today > (d2 + 9)) {
      st <- "Abandonou"; mot <- "Mais de 9 dias sem a 3ª dose — reiniciar esquema"
    }
  }
  
  # ---- 2) regra dos 30 dias antes do parto
  if (!is.na(d_parto)) {
    if (is.na(d1)) {
      return(res("Não iniciado", "Gestante não tratada até o parto"))
    }
    dias <- as.numeric(d_parto - d1)
    if (dias < 30) {
      return(res("Tratamento inadequado",
                 paste0("Tratamento iniciado < 30 dias do parto (", dias, " dias)")))
    }
    doses <- c(d1, d2, d3)
    if (any(!is.na(doses) & doses > d_parto) || st %in% c("Em andamento", "Abandonou")) {
      return(res("Tratamento inadequado", "Esquema não concluído antes do parto"))
    }
  } else if (!is.na(dpp) && !is.na(d1) && as.numeric(dpp - d1) < 30 && st != "Tratamento inadequado") {
    mot <- paste0("Atenção: início a ", as.numeric(dpp - d1),
                  " dias da DPP — será inadequado se o parto ocorrer antes de 30 dias")
  }
  res(st, mot)
}

# Reinfecção (dose única): inadequado se a dose foi < 30 dias do parto/aborto ou depois dele
calc_reinfeccao <- function(d_r2, d_parto) {
  d_r2 <- as_date_or_na(d_r2); d_parto <- as_date_or_na(d_parto)
  if (is.na(d_r2)) {
    if (!is.na(d_parto)) return(list(status = "Tratamento inadequado", motivo = "Reinfecção sem tratamento até o parto/aborto"))
    return(list(status = "Não iniciado", motivo = "Reinfecção: aplicar a dose"))
  }
  if (!is.na(d_parto)) {
    dias <- as.numeric(d_parto - d_r2)
    if (dias < 30) return(list(status = "Tratamento inadequado",
                               motivo = paste0("Reinfecção tratada < 30 dias do parto/aborto (", dias, " dias)")))
  }
  list(status = "Completo", motivo = "")
}

# Desfecho do RN sugerido automaticamente (NI 2/2017 — definição de caso de SC)
#  Situação 1: mãe não tratada ou tratada de forma inadequada -> Sífilis Congênita
#  Situação 2: título do RN >= 2 diluições acima do materno   -> Sífilis Congênita
#  Mãe adequadamente tratada                                   -> Criança exposta (seguimento)
DESFECHOS_AUTO <- c("Sífilis Congênita", "Criança exposta")
sugerir_desfecho <- function(status, d_parto, tit_mae = NA, tit_rn = NA) {
  d_parto <- as_date_or_na(d_parto)
  if (!length(d_parto) || is.na(d_parto)) {
    return(list(desfecho = NA_character_, motivo = "Aguardando o parto para definir o desfecho"))
  }
  if (!identical(status, "Completo")) {
    return(list(desfecho = "Sífilis Congênita",
                motivo = "Mãe não tratada ou tratada de forma inadequada (Situação 1 — NI 2/2017)"))
  }
  if (!is.na(tit_mae) && !is.na(tit_rn) && tit_mae > 0 && tit_rn > 0 &&
      log2(tit_rn / tit_mae) >= 2) {
    return(list(desfecho = "Sífilis Congênita",
                motivo = "Título do RN ≥ 2 diluições maior que o materno (Situação 2 — NI 2/2017)"))
  }
  list(desfecho = "Criança exposta",
       motivo = "Mãe adequadamente tratada — seguimento do RN aos 1, 3, 6, 12 e 18 meses")
}

# =========================
# Falhas por caso (relatório por GSAP)
# =========================
# DESFECHOS (= FALHA): o que a vigilância quer evitar
DESFECHOS_LISTA <- c("Sífilis congênita", "Aborto", "Natimorto")

# FATORES DE RISCO: situações do cuidado que aumentam o risco de um desfecho
FATORES_RISCO <- c(
  "Tratamento inadequado",
  "Início < 30 dias do parto",
  "Não tratada até o parto",
  "Abandono do tratamento",
  "Parceria não tratada",
  "Pré-natal abaixo do mínimo",
  "1ª consulta após 12 semanas",
  "Diagnóstico no 3º trimestre/parto",
  "Sem TR no 3º trimestre (28–32 sem)",
  "Sem VDRL mensal (> 40 dias)"
)

# QUALIDADE DO REGISTRO: informação faltando (não é fator de risco)
QUALIDADE_REGISTRO <- c(
  "Exame do diagnóstico não registrado",
  "Reinfecção sem nº de notificação"
)

# todas as colunas calculadas para cada caso
FALHAS <- c(FATORES_RISCO, QUALIDADE_REGISTRO, DESFECHOS_LISTA)

# valores do campo desfecho_rn que contam como falha
DESFECHOS_FALHA <- c("Sífilis Congênita", "Aborto", "Natimorto")
ultima_data_hist <- function(js) {
  h <- json_to_hist(js)
  d <- as_date_or_na(h$Data); d <- d[!is.na(d)]
  if (length(d)) max(d) else as.Date(NA)
}

calcular_falhas <- function(df, hoje = Sys.Date()) {
  if (!nrow(df)) return(df)
  col <- function(nm) if (nm %in% names(df)) df[[nm]] else rep(NA, nrow(df))
  d1    <- as_date_or_na(col("data_primeira_dose"))
  parto <- as_date_or_na(col("data_parto"))
  diag  <- as_date_or_na(col("data_diagnostico"))
  st    <- as.character(col("status_tratamento"))
  tri   <- as.character(col("trimestre_diagnostico"))
  ult_vdrl <- as.Date(unname(vapply(as.character(col("vdrl_gest_hist")), ultima_data_hist, as.Date(NA))), origin = "1970-01-01")
  ref_vdrl <- dplyr::coalesce(ult_vdrl, diag)
  
  f <- data.frame(
    `Tratamento inadequado`             = st %in% "Tratamento inadequado" | col("status_tratamento_r2") %in% "Tratamento inadequado",
    `Início < 30 dias do parto`         = !is.na(parto) & !is.na(d1) & as.numeric(parto - d1) < 30,
    `Não tratada até o parto`           = !is.na(parto) & is.na(d1),
    `Abandono do tratamento`            = st %in% "Abandonou",
    `Parceria não tratada`              = col("tratamento_parceiro") %in% "Não",
    `Pré-natal abaixo do mínimo`        = pn_abaixo_minimo(col("consultas_prenatal")),
    `1ª consulta após 12 semanas`       = {
      ig1 <- as.numeric(as_date_or_na(col("data_1a_consulta")) - as_date_or_na(col("dum"))) / 7
      !is.na(ig1) & ig1 > IG_MAX_1A_CONSULTA
    },
    `Diagnóstico no 3º trimestre/parto` = tri %in% c("3º trimestre", "No parto", "No aborto"),
    `Sem TR no 3º trimestre (28–32 sem)` = {
      ig_hoje <- as.numeric(dplyr::coalesce(parto, hoje) - as_date_or_na(col("dum"))) / 7
      !tri %in% c("3º trimestre", "No parto", "No aborto") & !is.na(ig_hoje) & ig_hoje >= 33 &
        is.na(as_date_or_na(col("data_tr_3tri")))
    },
    `Sem VDRL mensal (> 40 dias)`       = is.na(parto) & !is.na(ref_vdrl) & as.numeric(hoje - ref_vdrl) > 40,
    `Exame do diagnóstico não registrado` = is.na(col("exame_diagnostico")) | trimws(as.character(col("exame_diagnostico"))) == "",
    `Reinfecção sem nº de notificação`  = norm_logi(col("tem_reinfeccao")) %in% TRUE &
      (is.na(col("numero_notificacao_reinf")) | trimws(as.character(col("numero_notificacao_reinf"))) %in% c("", "NA")),
    `Sífilis congênita`                 = col("desfecho_rn") %in% "Sífilis Congênita",
    `Aborto`                            = col("desfecho_rn") %in% "Aborto",
    `Natimorto`                         = col("desfecho_rn") %in% "Natimorto",
    check.names = FALSE
  )
  f[is.na(f)] <- FALSE
  df$n_falhas    <- rowSums(f[, DESFECHOS_LISTA, drop = FALSE])   # desfechos (falha)
  df$n_fatores   <- rowSums(f[, FATORES_RISCO, drop = FALSE])     # fatores de risco
  df$falhas      <- apply(f[, FATORES_RISCO, drop = FALSE], 1, function(r) paste(FATORES_RISCO[r], collapse = " · "))
  df$pend_registro <- apply(f[, QUALIDADE_REGISTRO, drop = FALSE], 1, function(r) paste(QUALIDADE_REGISTRO[r], collapse = " · "))
  cbind(df, f)
}





######################################################################
### PASSO 10 — FICHA DE NOTIFICAÇÃO -> PREENCHIMENTO AUTOMÁTICO
### Se algum campo da ficha não vier, acrescente o nome da coluna do .dbf em CAMPOS_FICHA.
######################################################################
# Situação da gestação hoje (pós-parto ou IG atual pela DUM)
ig_hoje <- function(dum, d_parto = NA, hoje = Sys.Date()) {
  ig <- as.numeric(hoje - as_date_or_na(dum)) / 7
  ig[!is.na(as_date_or_na(d_parto)) | is.na(ig) | ig < 0 | ig > 44] <- NA
  round(ig, 1)
}
situacao_gestacao <- function(df, hoje = Sys.Date()) {
  parto <- as_date_or_na(df$data_parto)
  ig <- ig_hoje(df$dum, parto, hoje)
  dplyr::case_when(
    !is.na(parto) & df$desfecho_rn %in% "Aborto" ~ paste0("Aborto em ", format(parto, "%d/%m/%Y")),
    !is.na(parto) ~ paste0("Parto em ", format(parto, "%d/%m/%Y")),
    !is.na(ig) ~ paste0("Gestante — ", format(ig, decimal.mark = ","), " sem (", trimestre_de(ig), ")"),
    TRUE ~ "Gestante — IG desconhecida"
  )
}
reinfeccao_txt <- function(df) {
  r <- norm_logi(df$tem_reinfeccao) %in% TRUE
  rp <- norm_logi(df$reinf_parto) %in% TRUE
  n <- trimws(as.character(df$numero_notificacao_reinf)); n[is.na(n) | n == "NA"] <- ""
  dplyr::case_when(
    r & rp ~ paste0("Sim — na gestação", ifelse(nzchar(n), paste0(" (nº ", n, ")"), " (SEM nº)"), " e no parto"),
    r      ~ paste0("Sim — na gestação", ifelse(nzchar(n), paste0(" (nº ", n, ")"), " (SEM nº)")),
    rp     ~ "Sim — no parto",
    TRUE   ~ "Não"
  )
}

# =========================
# FICHA DE NOTIFICAÇÃO (SINAN) -> FORMULÁRIO
# Preenche automaticamente o que já está na ficha do SIFGENET.
# Se algum campo não vier, confira o nome da coluna no seu .dbf e acrescente
# na lista correspondente abaixo (os nomes são testados em ordem).
# =========================
CAMPOS_FICHA <- list(
  nome        = c("NM_PACIENT", "NM_PAC"),
  nascimento  = c("DT_NASC"),
  cns         = c("ID_CNS_SUS", "NU_CNS", "CNS"),
  logradouro  = c("NM_LOGRADO"),
  numero      = c("NU_NUMERO"),
  complemento = c("NM_COMPLEM"),
  bairro      = c("NM_BAIRRO"),
  referencia  = c("NM_REFEREN"),
  ddd         = c("NU_DDD_TEL"),
  telefone    = c("NU_TELEFON"),
  diagnostico = c("DT_DIAG", "DT_DIAGN", "DT_DIAGNOST", "DT_DIAGNOSTICO"),
  notificacao = c("DT_NOTIFIC"),
  classific   = c("TPCLASSIFI", "CLASSI_CLI", "TP_CLASSIF", "CLASSIFICA"),
  trimestre   = c("CS_GESTANT", "TPIDADEGES", "CS_GEST"),
  nao_trep    = c("TPTESTE1", "TP_TESTE1", "TPTESTE"),
  titulo      = c("DSTITULO1", "DS_TITULO1", "DSTITULO"),
  trep        = c("TPCONFIRMA", "TP_CONFIRMA", "TPTESTREP"),
  dose1       = c("DT_TRAT", "DTTRAT", "DT_INI_TRA", "DT_TRATAM", "DTINICTRAT"),
  parceiro    = c("TRATPARC", "TP_TRATPAR", "TPTRATPARC")
)

# chave da notificação sem zeros à esquerda e sem caracteres que não sejam dígitos
chave_notif <- function(x) {
  x <- gsub("\\D", "", as.character(x))
  x <- sub("^0+", "", x)
  x[is.na(x)] <- ""
  x
}

# Lê (e guarda em memória) o SIFGENET do ano corrente e os SIFGENET_AAAA, SEM filtro de região,
# para achar a ficha de qualquer caso registrado.
.cache_fichas <- new.env()
carregar_fichas <- function(nome) {
  arq <- achar_arquivo(nome, ext = "dbf")
  if (is.na(arq)) return(NULL)
  chave <- paste(arq, file.mtime(arq))
  if (!is.null(.cache_fichas[[nome]]) && identical(.cache_fichas[[nome]]$chave, chave)) {
    return(.cache_fichas[[nome]]$dados)
  }
  df <- tryCatch(ler_dbf(arq), error = function(e) NULL)
  if (!is.null(df) && "NU_NOTIFIC" %in% names(df)) {
    df$CHAVE_NOTIF <- chave_notif(df$NU_NOTIFIC)
    attr(df, "arquivo") <- arq
  } else df <- NULL
  assign(nome, list(chave = chave, dados = df), envir = .cache_fichas)
  df
}

# Procura a ficha pelo nº da notificação (primeiro no ano do caso, depois no ano corrente)
buscar_ficha <- function(notif, ano = NA) {
  k <- chave_notif(notif)
  if (!length(k) || !nzchar(k[1])) return(NULL)
  nomes <- unique(c(if (!is.na(ano)) paste0(NOME_SIFGENET, "_", ano), NOME_SIFGENET))
  for (nm in nomes) {
    df <- carregar_fichas(nm)
    if (is.null(df)) next
    hit <- df[df$CHAVE_NOTIF == k[1], , drop = FALSE]
    if (nrow(hit)) {
      # se houver mais de uma (ex.: reinfecção), fica a notificação mais recente
      if ("DT_NOTIFIC" %in% names(hit)) hit <- hit[order(sifgenet_date(hit$DT_NOTIFIC), decreasing = TRUE), , drop = FALSE]
      out <- hit[1, , drop = FALSE]
      attr(out, "arquivo") <- basename(attr(df, "arquivo"))
      return(out)
    }
  }
  NULL
}

# Converte a linha da ficha nos campos do formulário do painel
extrair_ficha <- function(linha) {
  v <- function(campo) {
    x <- get_sif_col(linha, CAMPOS_FICHA[[campo]])
    x <- trimws(as.character(x))
    if (!length(x) || is.na(x) || x == "" || toupper(x) == "NA") NA_character_ else x
  }
  cod <- function(campo) { x <- v(campo); if (is.na(x)) "x" else x }   # código seguro p/ switch
  dt <- function(campo) { x <- v(campo); if (is.na(x)) as.Date(NA) else sifgenet_date(x) }
  
  partes <- c(v("logradouro"), v("numero"), v("complemento"), v("bairro"))
  endereco <- if (all(is.na(partes))) NA_character_ else paste(partes[!is.na(partes)], collapse = ", ")
  if (!is.na(v("referencia"))) endereco <- paste0(dplyr::coalesce(endereco, ""), " (ref.: ", v("referencia"), ")")
  
  tel <- if (is.na(v("telefone"))) NA_character_ else paste0(ifelse(is.na(v("ddd")), "", paste0("(", v("ddd"), ") ")), v("telefone"))
  
  classif <- switch(cod("classific"),
                    "1" = "Primária", "2" = "Secundária", "3" = "Terciária",
                    "4" = NA_character_,   # Latente: a ficha não separa recente/tardia
                    "9" = "Ignorado", NA_character_)
  
  tri <- switch(cod("trimestre"),
                "1" = "1º trimestre", "2" = "2º trimestre", "3" = "3º trimestre",
                "4" = "Ignorado", "9" = "Ignorado", NA_character_)
  
  nt <- cod("nao_trep"); tp <- cod("trep")
  exame <- if (nt == "1" && tp == "1") "TR + VDRL" else if (tp == "1") "Teste rápido (TR)"
  else if (nt == "1") "VDRL" else NA_character_
  
  tit <- v("titulo")
  if (!is.na(tit) && !grepl(":", tit)) tit <- paste0("1:", tit)
  
  parc <- switch(cod("parceiro"), "1" = "Sim", "2" = "Não", "9" = "Sem informação", NA_character_)
  
  ano_n <- suppressWarnings(as.numeric(format(dt("notificacao"), "%Y")))
  
  list(
    valores = list(
      numero_notificacao    = trimws(as.character(get_sif_col(linha, c("NU_NOTIFIC")))),
      ano                   = ano_n,
      nome_gestante         = v("nome"),
      data_nascimento       = dt("nascimento"),
      cpf_cns               = v("cns"),
      ra                    = ra_do_sinan(v("bairro")),
      endereco              = endereco,
      telefone              = tel,
      data_diagnostico      = dt("diagnostico"),
      classificacao_sifilis = classif,
      exame_diagnostico     = exame,
      titulo_diagnostico    = tit,
      resultado_tr_diagnostico = if (tp == "1") "Reagente" else if (tp == "2") "Não reagente" else NA_character_,
      trimestre_diagnostico = tri,
      data_primeira_dose    = dt("dose1"),
      tratamento_parceiro   = parc
    ),
    avisos = c(if (identical(v("classific"), "4"))
      "Ficha indica sífilis LATENTE: escolha se é latente recente ou tardia.")
  )
}

# Completa um registro (1 linha) com a ficha: só preenche o que estiver VAZIO,
# nunca apaga o que já foi digitado no painel.
vazio1 <- function(x) length(x) == 0 || is.na(x[1]) || trimws(as.character(x[1])) %in% c("", "NA")
completar_com_ficha <- function(rec, ficha) {
  ext <- extrair_ficha(ficha)
  preenchidos <- character(0)
  for (nm in names(ext$valores)) {
    val <- ext$valores[[nm]]
    if (vazio1(val) || !nm %in% names(rec)) next
    if (vazio1(rec[[nm]])) {
      if (inherits(rec[[nm]], "Date")) rec[[nm]] <- as_date_or_na(val)
      else if (is.numeric(rec[[nm]])) rec[[nm]] <- suppressWarnings(as.numeric(val))
      else rec[[nm]] <- as.character(val)
      preenchidos <- c(preenchidos, nm)
    }
  }
  list(rec = rec, preenchidos = preenchidos, avisos = ext$avisos)
}

ROTULOS_CAMPOS <- c(
  numero_notificacao = "nº da notificação", ano = "ano", nome_gestante = "nome",
  data_nascimento = "data de nascimento", cpf_cns = "CNS", ra = "RA", endereco = "endereço",
  telefone = "telefone", data_diagnostico = "data do diagnóstico",
  classificacao_sifilis = "classificação", exame_diagnostico = "exame do diagnóstico",
  titulo_diagnostico = "titulação", trimestre_diagnostico = "trimestre",
  resultado_tr_diagnostico = "resultado do TR",
  data_primeira_dose = "data da 1ª dose", tratamento_parceiro = "tratamento da parceria"
)



######################################################################
### PASSO 11 — ESTRUTURA DO BANCO DO PAINEL (dados_sifilis.csv)
######################################################################
template_df <- data.frame(
  id_registro = character(),
  ano = numeric(),
  numero_notificacao = character(),
  nome_gestante = character(),
  gsap = character(),
  data_nascimento = as.Date(character()),
  cpf_cns = character(),
  ra = character(),
  endereco = character(),
  telefone = character(),
  ubs = character(),
  equipe = character(),
  dum = as.Date(character()),
  dum_sem_info = logical(),
  data_1a_consulta = as.Date(character()),
  dpp = as.Date(character()),
  classificacao_sifilis = character(),
  data_diagnostico = as.Date(character()),
  exame_diagnostico = character(),
  titulo_diagnostico = character(),
  resultado_tr_diagnostico = character(),
  data_tr_3tri = as.Date(character()),
  resultado_tr_3tri = character(),
  trimestre_diagnostico = character(),
  ig_diagnostico = numeric(),
  data_primeira_dose = as.Date(character()),
  data_segunda_dose  = as.Date(character()),
  data_terceira_dose = as.Date(character()),
  status_tratamento = character(),
  motivo_tratamento = character(),
  tratamento_parceiro = character(),
  consultas_prenatal = character(),
  data_parto = as.Date(character()),
  vdrl_mae_hist   = character(),
  vdrl_gest_hist  = character(),
  vdrl_bebe_hist  = character(),
  vdrl_rn_hist    = character(),
  ano_rn = numeric(),
  numero_notificacao_rn = character(),
  nome_rn = character(),
  cpf_cns_rn = character(),
  desfecho_rn = character(),
  motivo_desfecho = character(),
  checklist_flags = character(),
  checklist_obs   = character(),
  data_vdrl_inicial = as.Date(character()),
  data_vdrl_1mes    = as.Date(character()),
  data_vdrl_3meses  = as.Date(character()),
  data_vdrl_6meses  = as.Date(character()),
  data_vdrl_12meses = as.Date(character()),
  data_vdrl_18meses = as.Date(character()),
  tem_reinfeccao = logical(),
  numero_notificacao_reinf = character(), 
  data_primeira_dose_r2 = as.Date(character()),
  status_tratamento_r2  = character(),
  motivo_tratamento_r2  = character(),
  reinf_parto           = logical(),
  data_registro = as.Date(character()),
  stringsAsFactors = FALSE
)

# garante que o data.frame tem todas as colunas do template
ensure_cols <- function(df, tmpl) {
  for (nm in names(tmpl)) {
    if (!nm %in% names(df)) {
      n <- nrow(df)
      proto <- tmpl[[nm]]
      if (inherits(proto, "Date")) {
        df[[nm]] <- as.Date(rep(NA, n))
      } else if (is.numeric(proto)) {
        df[[nm]] <- rep(NA_real_, n)
      } else if (is.logical(proto)) {
        df[[nm]] <- rep(NA, n)
      } else {
        df[[nm]] <- rep(NA_character_, n)
      }
    }
  }
  extras <- setdiff(names(df), names(tmpl))
  df[, c(names(tmpl), extras), drop = FALSE]
}

# força os tipos para o mesmo do template
coerce_types_to_template <- function(df, tmpl) {
  for (nm in names(tmpl)) {
    if (nm %in% names(df)) {
      proto <- tmpl[[nm]]
      if (inherits(proto, "Date")) {
        df[[nm]] <- as_date_or_na(df[[nm]])
      } else if (is.numeric(proto)) {
        df[[nm]] <- suppressWarnings(as.numeric(df[[nm]]))
      } else if (is.logical(proto)) {
        df[[nm]] <- norm_logi(df[[nm]])
      } else {
        df[[nm]] <- as.character(df[[nm]])
      }
    }
  }
  df
}

# cria uma linha vazia com as mesmas colunas e tipos do template
make_empty_row_from_template <- function(tmpl) {
  as.data.frame(
    lapply(tmpl, function(col) {
      if (inherits(col, "Date")) {
        as.Date(NA)
      } else if (is.numeric(col)) {
        NA_real_
      } else if (is.logical(col)) {
        NA
      } else {
        NA_character_
      }
    }),
    stringsAsFactors = FALSE
  )
}






######################################################################
### PASSO 12 — ANÁLISE EPIDEMIOLÓGICA (bases completas do SINAN)
### 12.1 Leitura de todos os anos (SIFGENET*.dbf e SIFICNET*.dbf) com cache
### 12.2 Filtro da Região Norte e decodificação das variáveis
### 12.3 Nascidos vivos (denominador das taxas)
### 12.4 Indicadores, metas e diagrama de controle
### 12.5 Gráficos para o boletim (ggplot -> imagem dentro do HTML)
######################################################################

# ---------------------------------------------------------------
# 12.1 Leitura de todos os anos, com cache
# ---------------------------------------------------------------

# Acha SIFGENET.dbf, SIFGENET_2021.dbf, SIFGENET_2016-2020.dbf ... (todos da MESMA pasta)
achar_bases <- function(prefixo, pastas = PASTAS_BUSCA) {
  rx <- paste0("^", prefixo, "(_[0-9-]+)?\\.dbf$")
  for (p in pastas) {
    f <- list.files(p, pattern = rx, full.names = TRUE, ignore.case = TRUE)
    if (length(f)) return(f)
  }
  for (p in intersect(pastas, PASTAS_SINAN)) {   # unidades de rede: um nível de subpasta
    for (sp in tryCatch(list.dirs(p, recursive = FALSE), error = function(e) character(0))) {
      f <- tryCatch(list.files(sp, pattern = rx, full.names = TRUE, ignore.case = TRUE), error = function(e) character(0))
      if (length(f)) return(f)
    }
  }
  for (p in setdiff(pastas, PASTAS_SINAN)) {   # não varre subpastas do servidor do SINAN (lento)
    f <- tryCatch(list.files(p, pattern = rx, recursive = TRUE, full.names = TRUE, ignore.case = TRUE),
                  error = function(e) character(0))
    if (length(f)) {
      d <- dirname(f[order(nchar(f))][1])
      return(f[dirname(f) == d])
    }
  }
  character(0)
}

# Datas em qualquer formato comum, vetorizado
para_data <- function(x) {
  if (inherits(x, "Date")) return(x)
  x <- as.character(x); x[!is.na(x) & trimws(x) == ""] <- NA
  out <- suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
  f <- is.na(out) & !is.na(x)
  if (any(f)) out[f] <- suppressWarnings(as.Date(x[f], format = "%d/%m/%Y"))
  f <- is.na(out) & !is.na(x)
  if (any(f)) out[f] <- suppressWarnings(as.Date(x[f], format = "%Y%m%d"))
  out
}

carregar_base_sinan <- function(prefixo) {
  arqs <- achar_bases(prefixo)
  if (!length(arqs)) {
    warning("Nenhum arquivo ", prefixo, "*.dbf encontrado para a análise epidemiológica.")
    return(NULL)
  }
  assinatura <- paste(sort(paste(basename(arqs), file.size(arqs),
                                 format(file.mtime(arqs), "%Y%m%d%H%M%S"))), collapse = "|")
  arq_cache <- file.path(PASTA_CACHE, paste0(prefixo, ".rds"))
  if (file.exists(arq_cache)) {
    salvo <- tryCatch(readRDS(arq_cache), error = function(e) NULL)
    if (!is.null(salvo) && identical(salvo$assinatura, assinatura)) {
      message("Usando cache de ", prefixo, " (arquivos não mudaram)")
      return(salvo$dados)
    }
  }
  message("Lendo ", length(arqs), " arquivo(s) de ", prefixo, ":\n", paste0(" - ", basename(arqs), collapse = "\n"))
  lst <- lapply(arqs, function(a) {
    d <- tryCatch(ler_dbf(a), error = function(e) { warning("Erro lendo ", a, ": ", conditionMessage(e)); NULL })
    if (is.null(d) || !nrow(d)) return(NULL)   # ignora arquivo vazio (só cabeçalho)
    d[] <- lapply(d, as.character)                     # tudo texto: anos diferentes empilham sem conflito
    d$ARQUIVO_ORIGEM <- basename(a)
    d$DATA_ARQUIVO   <- as.character(file.mtime(a))
    d
  })
  df <- dplyr::bind_rows(lst)
  if (!nrow(df)) return(NULL)
  chaves <- intersect(c("NU_NOTIFIC", "ID_MUNICIP", "DT_NOTIFIC"), names(df))
  df <- df %>% dplyr::arrange(dplyr::desc(DATA_ARQUIVO)) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(chaves)), .keep_all = TRUE)
  dir.create(PASTA_CACHE, showWarnings = FALSE, recursive = TRUE)
  tryCatch(saveRDS(list(assinatura = assinatura, dados = df), arq_cache),
           error = function(e) warning("Não consegui salvar o cache: ", conditionMessage(e)))
  df
}

# ---------------------------------------------------------------
# 12.2 Região Norte e decodificação
# ---------------------------------------------------------------

# Mesmo critério da triagem: residência no DF e distrito/bairro da Região Norte
filtrar_norte <- function(df) {
  for (cc in c("SG_UF", "ID_DISTRIT", "ID_BAIRRO", "NM_BAIRRO")) if (!cc %in% names(df)) df[[cc]] <- NA_character_
  id_bairros <- c(275, 276, 277, 216, 217, 218, 219, 220, 221, 222,
                  266, 267, 268, 269, 274, 271, 272, 273, 270)
  nomes_bairros <- c("PLANALTINA", "SOBRADINHO", "FERCAL", "SOBRADINHO II",
                     "ARAPOANGAS", "ARAPONGA", "ARAPOANGA")
  id_distritos <- c(11, 17, 34, 435, 568)
  vz <- function(x) is.na(x) | trimws(x) == ""
  df %>%
    dplyr::filter(SG_UF %in% "53") %>%
    dplyr::filter(
      ID_DISTRIT %in% as.character(id_distritos) |
        (vz(ID_DISTRIT) & (ID_BAIRRO %in% as.character(id_bairros) |
                             (vz(ID_BAIRRO) & grepl(paste(nomes_bairros, collapse = "|"), toupper(NM_BAIRRO)))))
    )
}

decod <- function(x, mapa, outro = "Ignorado/Branco") {
  x <- trimws(as.character(x)); x <- sub("^0+(?=[0-9])", "", x, perl = TRUE)
  r <- unname(mapa[x]); r[is.na(r)] <- outro; r
}

# Idade do SINAN (NU_IDADE_N: 4xxx = anos)
idade_anos <- function(x) {
  x <- trimws(as.character(x))
  ifelse(nchar(x) == 4 & substr(x, 1, 1) == "4", suppressWarnings(as.numeric(substr(x, 2, 4))), NA_real_)
}
faixa_etaria <- function(id) {
  f <- cut(id, c(-Inf, 14, 19, 29, 39, Inf), labels = c("10 a 14", "15 a 19", "20 a 29", "30 a 39", "40 ou mais"))
  f <- as.character(f); f[is.na(f)] <- "Ignorado"; f
}

MAPA_RACA  <- c("1" = "Branca", "2" = "Preta", "3" = "Amarela", "4" = "Parda", "5" = "Indígena", "9" = "Ignorado/Branco")
MAPA_ESCOL <- c("0" = "Analfabeta", "1" = "Fundamental incompleto", "2" = "Fundamental incompleto",
                "3" = "Fundamental incompleto", "4" = "Fundamental completo", "5" = "Médio incompleto",
                "6" = "Médio completo", "7" = "Superior incompleto", "8" = "Superior completo",
                "9" = "Ignorado/Branco", "10" = "Não se aplica")
MAPA_TRI   <- c("1" = "1º trimestre", "2" = "2º trimestre", "3" = "3º trimestre", "4" = "IG ignorada", "9" = "IG ignorada")
MAPA_CLASS <- c("1" = "Primária", "2" = "Secundária", "3" = "Terciária", "4" = "Latente", "9" = "Ignorado/Branco")
MAPA_ESQ   <- c("1" = "Penicilina 2.400.000 UI", "2" = "Penicilina 4.800.000 UI", "3" = "Penicilina 7.200.000 UI",
                "4" = "Outro esquema", "5" = "Não realizado", "9" = "Ignorado/Branco")
MAPA_SN    <- c("1" = "Sim", "2" = "Não", "9" = "Ignorado/Branco")
MAPA_MOM   <- c("1" = "Durante o pré-natal", "2" = "No parto/curetagem", "3" = "Após o parto",
                "4" = "Não realizado", "9" = "Ignorado/Branco")
MAPA_TRATM <- c("1" = "Adequado", "2" = "Inadequado", "3" = "Não realizado", "9" = "Ignorado/Branco")
MAPA_EVOL  <- c("1" = "Vivo", "2" = "Óbito por sífilis congênita", "3" = "Óbito por outras causas", "9" = "Ignorado/Branco")
MAPA_DFIN  <- c("1" = "Sífilis congênita recente", "2" = "Sífilis congênita tardia", "3" = "Aborto por sífilis",
                "4" = "Natimorto por sífilis", "5" = "Descartado")

# nomes de colunas possíveis (o primeiro que existir é usado)
CAMPOS_SG <- list(diag = c("DT_DIAG", "DT_DIAGN"), notif = c("DT_NOTIFIC"), idade = c("NU_IDADE_N"),
                  raca = c("CS_RACA"), escol = c("CS_ESCOL_N"), tri = c("CS_GESTANT", "TPIDADEGES"),
                  classe = c("TPCLASSIFI", "CLASSI_CLI", "TP_CLASSIF", "CLASSIFICA"),
                  esquema = c("TPESQUEMA", "TP_ESQUEMA"), parceiro = c("TRATPARC", "TP_TRATPAR"),
                  nome = c("NM_PACIENT"), nasc = c("DT_NASC"), unidade = c("ID_UNIDADE"),
                  geo1 = c("ID_GEO1"), geo2 = c("ID_GEO2"))
CAMPOS_SC <- list(diag = c("DT_DIAG", "DT_DIAGN"), notif = c("DT_NOTIFIC"), nasc = c("DT_NASC"),
                  prenatal = c("ANT_PRE_NA", "ANTPRENATA"), momento = c("ANTSIFIL_N", "ANT_SIFIL"),
                  trat_mae = c("TRA_ESQUEM", "TRAESQUEMA"), parceiro = c("TRA_PARCEI", "TRAPARCEIR"),
                  evolucao = c("EVOLUCAO", "EVO_EVOLUC"), dfin = c("EVO_DIAG_N", "CLASSI_FIN"),
                  mae = c("NM_MAE_PAC", "NM_MAE"), idade_mae = c("ANT_IDADE", "NU_IDA_MAE"),
                  raca_mae = c("ANT_RACA", "CS_RACA_MA"), unidade = c("ID_UNIDADE"),
                  geo1 = c("ID_GEO1"), geo2 = c("ID_GEO2"))

pega_col <- function(df, nomes) {
  nm <- intersect(nomes, names(df))
  if (length(nm)) df[[nm[1]]] else rep(NA_character_, nrow(df))
}

# coordenadas da residência (ID_GEO1/ID_GEO2), só dentro do DF
coordenadas <- function(g1, g2) {
  num <- function(v) suppressWarnings(as.numeric(gsub(",", ".", as.character(v))))
  g1 <- num(g1); g2 <- num(g2)
  troca <- !is.na(g1) & g1 < -40
  lat <- ifelse(troca, g2, g1); lon <- ifelse(troca, g1, g2)
  ok <- !is.na(lat) & !is.na(lon) & lat > -16.1 & lat < -15.4 & lon > -48.4 & lon < -47.2
  lat[!ok] <- NA; lon[!ok] <- NA
  list(lat = lat, lon = lon)
}

# RA pelo código do distrito do SINAN (ID_DISTRIT); se faltar, tenta pelo nome do bairro
RA_DISTRITO <- c("11" = "Sobradinho I", "17" = "Planaltina", "34" = "Sobradinho II",
                 "435" = "Fercal", "568" = "Arapoanga")
ra_analise <- function(bairro, distrito = NULL) {
  r <- rep(NA_character_, length(bairro))
  if (!is.null(distrito)) r <- unname(RA_DISTRITO[sub("^0+", "", trimws(as.character(distrito)))])
  r2 <- ra_do_sinan(bairro)
  r2[r2 %in% "Fora de Área"] <- NA
  r <- dplyr::coalesce(r, r2)
  r[is.na(r)] <- "RA não identificada"
  r
}

nome_chave <- function(x) {
  x <- toupper(stringi::stri_trans_general(trimws(as.character(x)), "Latin-ASCII"))
  gsub("[^A-Z ]", "", gsub("\\s+", " ", x))
}

preparar_sg <- function(df) {
  if (is.null(df) || !nrow(df)) return(NULL)
  df <- filtrar_norte(df)
  if (!nrow(df)) return(NULL)
  c_ <- function(k) pega_col(df, CAMPOS_SG[[k]])
  dt_diag <- para_data(c_("diag")); dt_not <- para_data(c_("notif"))
  ref <- dplyr::coalesce(dt_diag, dt_not)
  idade <- idade_anos(c_("idade"))
  geo <- coordenadas(c_("geo1"), c_("geo2"))
  tibble::tibble(
    NU_NOTIFIC = df$NU_NOTIFIC, dt_diag = dt_diag, dt_notif = dt_not, data_ref = ref,
    ano = as.integer(format(ref, "%Y")), mes = as.integer(format(ref, "%m")),
    idade = idade, faixa = faixa_etaria(idade),
    raca = decod(c_("raca"), MAPA_RACA), escolaridade = decod(c_("escol"), MAPA_ESCOL),
    trimestre = decod(c_("tri"), MAPA_TRI), classificacao = decod(c_("classe"), MAPA_CLASS),
    esquema = decod(c_("esquema"), MAPA_ESQ), parceiro = decod(c_("parceiro"), MAPA_SN),
    ra = ra_analise(df$NM_BAIRRO, df$ID_DISTRIT),
    oport_dias = as.numeric(dt_not - dt_diag),
    nome = nome_chave(c_("nome")), dt_nasc = para_data(c_("nasc")),
    lat = geo$lat, lon = geo$lon
  ) %>% dplyr::filter(!is.na(ano))
}

preparar_sc <- function(df) {
  if (is.null(df) || !nrow(df)) return(NULL)
  df <- filtrar_norte(df)
  if (!nrow(df)) return(NULL)
  c_ <- function(k) pega_col(df, CAMPOS_SC[[k]])
  dt_diag <- para_data(c_("diag")); dt_not <- para_data(c_("notif"))
  ref <- dplyr::coalesce(dt_diag, dt_not)
  dfin <- decod(c_("dfin"), MAPA_DFIN, outro = "Sem classificação final")
  idade_m <- suppressWarnings(as.numeric(c_("idade_mae")))
  geo <- coordenadas(c_("geo1"), c_("geo2"))
  tibble::tibble(
    NU_NOTIFIC = df$NU_NOTIFIC, dt_diag = dt_diag, dt_notif = dt_not, data_ref = ref,
    ano = as.integer(format(ref, "%Y")), mes = as.integer(format(ref, "%m")),
    prenatal = decod(c_("prenatal"), MAPA_SN),
    momento_diag_mae = decod(c_("momento"), MAPA_MOM),
    trat_mae = decod(c_("trat_mae"), MAPA_TRATM),
    parceiro = decod(c_("parceiro"), MAPA_SN),
    evolucao = decod(c_("evolucao"), MAPA_EVOL),
    diag_final = dfin,
    faixa_mae = faixa_etaria(ifelse(idade_m >= 10 & idade_m <= 60, idade_m, NA)),
    raca_mae = decod(c_("raca_mae"), MAPA_RACA),
    ra = ra_analise(df$NM_BAIRRO, df$ID_DISTRIT),
    oport_dias = as.numeric(dt_not - dt_diag),
    mae = nome_chave(c_("mae")),
    lat = geo$lat, lon = geo$lon
  ) %>% dplyr::filter(!is.na(ano), diag_final != "Descartado")
}

# ---------------------------------------------------------------
# 12.3 Nascidos vivos (SINASC) — denominador das taxas
#  planilha com as colunas: ano | ra | nascidos_vivos
# ---------------------------------------------------------------
ler_nascidos_vivos <- function() {
  arq <- achar_arquivo(ARQ_NV)
  if (is.na(arq)) return(NULL)
  tryCatch({
    nv <- readxl::read_excel(arq)
    names(nv) <- tolower(names(nv))
    tibble::tibble(ano = as.integer(nv$ano),
                   ra = as.character(nv$ra),
                   nv = suppressWarnings(as.numeric(nv$nascidos_vivos))) %>%
      dplyr::filter(!is.na(ano), !is.na(nv))
  }, error = function(e) { warning("Não consegui ler ", ARQ_NV, ": ", conditionMessage(e)); NULL })
}

# Coordenadas das UBS (mesma planilha do painel de dengue) — opcional, para o mapa
# chave para ligar a UBS do painel ("UBS 05 Arapoanga") à planilha de coordenadas ("UBS 5 PLANALTINA" + RA)
chave_ubs <- function(ubs, ra = NULL) {
  u <- toupper(stringi::stri_trans_general(trimws(as.character(ubs)), "Latin-ASCII"))
  num <- suppressWarnings(as.integer(sub("^UBS\\s*0*([0-9]+).*$", "\\1", u)))
  lugar <- if (is.null(ra)) trimws(sub("^UBS\\s*[0-9]+\\s*", "", u)) else
    toupper(stringi::stri_trans_general(trimws(as.character(ra)), "Latin-ASCII"))
  lugar[lugar %in% "SOBRADINHO"] <- "SOBRADINHO I"
  ifelse(is.na(num), NA_character_, paste(num, lugar))
}
UBS_COORD <- tryCatch({
  a <- achar_arquivo(ARQ_UBS_COORD)
  if (is.na(a)) NULL else {
    u <- readxl::read_xlsx(a, col_types = "text")
    num <- function(v) suppressWarnings(as.numeric(gsub(",", ".", v)))
    tibble::tibble(UBS = u$ubs_padrao, GSAP = u$GSAP, lat = num(u$lat), long = num(u$long),
                   chave = chave_ubs(u$ubs_padrao, u$ra)) %>%
      dplyr::filter(!is.na(lat), !is.na(long))
  }
}, error = function(e) NULL)

message("Carregando bases do SINAN para a análise epidemiológica...")
BRUTO_SG <- tryCatch(carregar_base_sinan(NOME_SIFGENET), error = function(e) { warning(conditionMessage(e)); NULL })
BRUTO_SC <- tryCatch(carregar_base_sinan(NOME_SIFICNET), error = function(e) { warning(conditionMessage(e)); NULL })
BASE_SG  <- tryCatch(preparar_sg(BRUTO_SG), error = function(e) { warning(conditionMessage(e)); NULL })
BASE_SC  <- tryCatch(preparar_sc(BRUTO_SC), error = function(e) { warning(conditionMessage(e)); NULL })
BASE_NV  <- ler_nascidos_vivos()
COLUNAS_SG <- names(BRUTO_SG)
COLUNAS_SC <- names(BRUTO_SC)

# triagem do SIFGENET: lida uma vez quando o painel abre (e não a cada login)
SIFGENET_TRIAGEM <- ler_sifgenet_seguro()

# ---------------------------------------------------------------
# 12.4 Indicadores, metas e diagrama de controle
# ---------------------------------------------------------------
pct <- function(num, den) ifelse(den > 0, round(100 * num / den, 1), NA_real_)

# Metas do Plano Distrital / eliminação da transmissão vertical
META_INC_SC <- 0.5   # por 1.000 nascidos vivos
META_PCT    <- 95    # % para pré-natal, testagem, tratamento adequado e parceria

calc_indicadores <- function(sg, sc, nv_total, sg_link = sg) {
  # sg_link: TODAS as gestantes (qualquer ano), para ver se a mãe do caso de SC foi notificada
  n_sg <- nrow(sg); n_sc <- nrow(sc)
  pen <- sg$esquema %in% c("Penicilina 2.400.000 UI", "Penicilina 4.800.000 UI", "Penicilina 7.200.000 UI")
  tibble::tribble(
    ~grupo, ~indicador, ~valor, ~unidade, ~meta, ~sentido,
    "Magnitude", "Casos de sífilis em gestante", n_sg, "casos", NA, NA,
    "Magnitude", "Casos de sífilis congênita", n_sc, "casos", NA, NA,
    "Magnitude", "Taxa de detecção de sífilis em gestante", if (!is.na(nv_total) && nv_total > 0) round(1000 * n_sg / nv_total, 1) else NA, "por 1.000 NV", NA, NA,
    "Magnitude", "Incidência de sífilis congênita", if (!is.na(nv_total) && nv_total > 0) round(1000 * n_sc / nv_total, 1) else NA, "por 1.000 NV", META_INC_SC, "menor",
    "Magnitude", "Razão SC / SG", if (n_sg > 0) round(n_sc / n_sg, 2) else NA, "SC por caso de SG", NA, NA,
    "Magnitude", "Taxa de evitabilidade da sífilis congênita", if (n_sg > 0) round(100 * (1 - n_sc / n_sg), 1) else NA, "%", NA, NA,
    "Gestante", "Diagnóstico no 1º trimestre", pct(sum(sg$trimestre == "1º trimestre"), n_sg), "%", NA, NA,
    "Gestante", "Diagnóstico no 3º trimestre", pct(sum(sg$trimestre == "3º trimestre"), n_sg), "%", NA, NA,
    "Gestante", "Tratadas com penicilina benzatina", pct(sum(pen), n_sg), "%", META_PCT, "maior",
    "Gestante", "Parceria tratada", pct(sum(sg$parceiro == "Sim"), n_sg), "%", META_PCT, "maior",
    "Gestante", "Notificação em até 7 dias do diagnóstico", pct(sum(!is.na(sg$oport_dias) & sg$oport_dias >= 0 & sg$oport_dias <= 7), sum(!is.na(sg$oport_dias))), "%", NA, NA,
    "Congênita", "Mães que fizeram pré-natal", pct(sum(sc$prenatal == "Sim"), n_sc), "%", META_PCT, "maior",
    "Congênita", "Mães diagnosticadas durante o pré-natal", pct(sum(sc$momento_diag_mae == "Durante o pré-natal"), n_sc), "%", NA, NA,
    "Congênita", "Tratamento materno adequado", pct(sum(sc$trat_mae == "Adequado"), n_sc), "%", META_PCT, "maior",
    "Congênita", "Parceria da mãe tratada", pct(sum(sc$parceiro == "Sim"), n_sc), "%", META_PCT, "maior",
    "Congênita", "Óbitos por sífilis congênita", sum(sc$evolucao == "Óbito por sífilis congênita"), "óbitos", NA, NA,
    "Congênita", "Abortos e natimortos por sífilis", sum(sc$diag_final %in% c("Aborto por sífilis", "Natimorto por sífilis")), "casos", NA, NA,
    "Congênita", "SC sem notificação de SG da mãe", pct(sum(!nzchar(sc$mae) | !sc$mae %in% sg_link$nome[nzchar(sg_link$nome)]), n_sc), "%", NA, NA
  ) %>%
    dplyr::mutate(situacao = dplyr::case_when(
      is.na(meta) | is.na(valor) ~ "",
      sentido == "maior" & valor >= meta ~ "Meta atingida",
      sentido == "menor" & valor <= meta ~ "Meta atingida",
      TRUE ~ "Abaixo da meta"
    ))
}

# Diagrama de controle mensal: mediana, quartis e limite superior (média + 1,96 DP)
calc_diagrama <- function(base, ano_atual, anos_ref) {
  if (is.null(base) || !nrow(base) || !length(anos_ref)) return(NULL)
  grade <- expand.grid(ano = c(anos_ref, ano_atual), mes = 1:12)
  cont <- base %>% dplyr::filter(ano %in% c(anos_ref, ano_atual)) %>% dplyr::count(ano, mes)
  cont <- dplyr::left_join(grade, cont, by = c("ano", "mes")) %>% dplyr::mutate(n = dplyr::coalesce(n, 0L))
  ref <- cont %>% dplyr::filter(ano %in% anos_ref) %>% dplyr::group_by(mes) %>%
    dplyr::summarise(mediana = stats::median(n), q1 = stats::quantile(n, .25), q3 = stats::quantile(n, .75),
                     media = mean(n), dp = stats::sd(n), .groups = "drop") %>%
    dplyr::mutate(dp = dplyr::coalesce(dp, 0), lsc = media + 1.96 * dp)
  atual <- cont %>% dplyr::filter(ano == ano_atual) %>% dplyr::select(mes, atual = n)
  # meses que ainda não aconteceram no ano corrente ficam em branco
  if (ano_atual == as.integer(format(Sys.Date(), "%Y"))) {
    atual$atual[atual$mes > as.integer(format(Sys.Date(), "%m"))] <- NA
  }
  dplyr::left_join(ref, atual, by = "mes") %>%
    dplyr::mutate(situacao = dplyr::case_when(is.na(atual) ~ "",
                                              atual > lsc ~ "Acima do limite superior",
                                              atual > q3 ~ "Zona de alerta (acima do Q3)",
                                              TRUE ~ "Esperado"))
}

MESES_ABR <- c("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez")

# ---------------------------------------------------------------
# 12.5 Gráficos (ggplot) e boletim em HTML
# ---------------------------------------------------------------
COR_AZUL <- "#0D1F3C"; COR_DOURADO <- "#C9A84C"; COR_VERMELHO <- "#BF0413"
tema_sds <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", color = COR_AZUL),
                   panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom")
}

img_base64 <- function(p, larg = 8, alt = 3.8) {
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = larg, height = alt, units = "in", res = 110)
  print(p); grDevices::dev.off()
  paste0("data:image/png;base64,", jsonlite::base64_enc(readBin(f, "raw", file.info(f)$size)))
}

g_barras <- function(tb, x, y = "n", titulo = "", cor = COR_AZUL, horizontal = TRUE) {
  if (is.null(tb) || !nrow(tb)) return(ggplot2::ggplot() + ggplot2::labs(title = paste(titulo, "(sem dados)")) + tema_sds())
  tb[[x]] <- factor(tb[[x]], levels = tb[[x]][order(tb[[y]])])
  p <- ggplot2::ggplot(tb, ggplot2::aes(x = .data[[x]], y = .data[[y]])) +
    ggplot2::geom_col(fill = cor) +
    ggplot2::geom_text(ggplot2::aes(label = .data[[y]]), hjust = if (horizontal) -0.15 else 0.5,
                       vjust = if (horizontal) 0.5 else -0.4, size = 3.4) +
    ggplot2::labs(title = titulo, x = NULL, y = NULL) + tema_sds()
  if (horizontal) p + ggplot2::coord_flip() + ggplot2::expand_limits(y = max(tb[[y]]) * 1.15) else p
}

# ---------------------------------------------------------------
# 12.5b Boletim: textos, tabelas e gráficos automáticos (modelo do boletim da SES-DF)
# ---------------------------------------------------------------
num_br <- function(x, d = 1) ifelse(is.na(x), "—", formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ","))

# distribuição de uma variável (n e %), da maior para a menor
distrib <- function(b, v) {
  if (is.null(b) || !nrow(b) || !v %in% names(b)) return(NULL)
  tb <- dplyr::count(b, cat = .data[[v]], name = "n")
  tb$pct <- 100 * tb$n / sum(tb$n)
  tb[order(-tb$n), , drop = FALSE]
}

# frase descritiva: "a maior proporção foi X (n; %), seguida de Y..."
frase_distrib <- function(tb, rotulo,
                          ignorar = c("Ignorado/Branco", "Ignorado", "IG ignorada", "Sem classificação final")) {
  if (is.null(tb) || !nrow(tb)) return(paste0("Não há casos com informação sobre ", rotulo, "."))
  val <- tb[!tb$cat %in% ignorar, , drop = FALSE]
  ign <- sum(tb$pct[tb$cat %in% ignorar])
  if (!nrow(val)) return(paste0("Em todos os casos a informação sobre ", rotulo, " estava ignorada ou em branco."))
  item <- function(i) paste0("<b>", tolower(val$cat[i]), "</b> (n = ", val$n[i], "; ", num_br(val$pct[i]), "%)")
  txt <- paste0("Quanto a ", rotulo, ", a maior proporção foi ", item(1))
  if (nrow(val) >= 2) txt <- paste0(txt, ", seguida de ", item(2))
  if (nrow(val) >= 3) txt <- paste0(txt, " e ", item(3))
  txt <- paste0(txt, ".")
  if (ign > 0) txt <- paste0(txt, " Em ", num_br(ign), "% dos casos a informação estava ignorada ou em branco",
                             if (ign >= 10) ", o que limita a análise dessa variável." else ".")
  txt
}

# variação percentual em texto
frase_var <- function(atual, anterior, ano_ant) {
  if (is.na(anterior) || anterior == 0) return("")
  d <- 100 * (atual - anterior) / anterior
  paste0(", o que representa ", if (d >= 0) "aumento" else "redução", " de ", num_br(abs(d)), "% em relação a ", ano_ant)
}

# tabela HTML
tabela_html <- function(df) {
  if (is.null(df) || !nrow(df)) return("<p class='nota'>Sem dados.</p>")
  cab <- paste0("<tr>", paste0("<th>", names(df), "</th>", collapse = ""), "</tr>")
  lin <- apply(df, 1, function(r) paste0("<tr>", paste0("<td>", r, "</td>", collapse = ""), "</tr>"))
  paste0("<table>", cab, paste(lin, collapse = ""), "</table>")
}

# gráfico de distribuição em % (barras horizontais com "n (%)")
g_dist <- function(tb, cor = COR_AZUL) {
  if (is.null(tb) || !nrow(tb)) return(ggplot2::ggplot() + ggplot2::labs(title = "Sem dados") + tema_sds())
  tb$cat <- factor(tb$cat, levels = rev(tb$cat))
  tb$rot <- paste0(tb$n, " (", num_br(tb$pct), "%)")
  ggplot2::ggplot(tb, ggplot2::aes(cat, pct)) +
    ggplot2::geom_col(fill = cor) +
    ggplot2::geom_text(ggplot2::aes(label = rot), hjust = -0.1, size = 3.2) +
    ggplot2::coord_flip() + ggplot2::expand_limits(y = max(tb$pct) * 1.3) +
    ggplot2::labs(x = NULL, y = "% dos casos") + tema_sds()
}
# ---------------------------------------------------------------
# 12.6 Plano de ação regional (5W2H) — 
#  Acha a planilha cujo nome começa com "plano-de-acao" (a mais recente)
# ---------------------------------------------------------------
ler_plano_acao <- function() {
  arqs <- character(0)
  for (p in setdiff(PASTAS_BUSCA, PASTAS_SINAN)) {
    arqs <- c(arqs, list.files(p, pattern = paste0("^", PADRAO_PLANO, ".*\\.xlsx$"),
                               full.names = TRUE, ignore.case = TRUE))
  }
  arqs <- arqs[!grepl("^~\\$", basename(arqs))]
  if (!length(arqs)) return(NULL)
  arq <- arqs[which.max(file.mtime(arqs))]
  tryCatch({
    raw <- readxl::read_excel(arq, col_names = FALSE, col_types = "text")
    lin <- which(trimws(raw[[1]]) == "Eixo Estratégico")[1]
    if (is.na(lin)) stop("cabeçalho 'Eixo Estratégico' não encontrado")
    df <- raw[(lin + 1):nrow(raw), 1:min(11, ncol(raw))]
    names(df) <- c("eixo", "acao", "porque", "como", "quem", "quem_mais", "onde", "prazo", "status", "custo", "obs")[seq_len(ncol(df))]
    df <- df[!is.na(df$acao) & trimws(df$acao) != "", , drop = FALSE]
    pz <- suppressWarnings(as.numeric(df$prazo))
    df$prazo_data <- dplyr::coalesce(para_data(df$prazo), as.Date(ifelse(!is.na(pz) & pz > 30000, pz, NA), origin = "1899-12-30"))
    df$status <- dplyr::coalesce(trimws(df$status), "Sem status")
    concl <- grepl("conclu", df$status, ignore.case = TRUE)
    df$situacao <- dplyr::case_when(
      concl ~ "Concluída",
      !is.na(df$prazo_data) & df$prazo_data < Sys.Date() ~ "Atrasada",
      !is.na(df$prazo_data) & df$prazo_data <= Sys.Date() + 15 ~ "Vence em até 15 dias",
      TRUE ~ "No prazo"
    )
    attr(df, "arquivo") <- arq
    df
  }, error = function(e) { warning("Não consegui ler o plano de ação: ", conditionMessage(e)); NULL })
}

######################################################################
### PASSO 13 — LAYOUT (PADRÃO SDS NORTE) E TELAS
### 12.1 Cores e estilo (CSS) | 12.2 Telas (abas do menu)
######################################################################
# ---------------------------------------------------------------
# Login: usuários e menu por perfil
# ---------------------------------------------------------------
ler_usuarios <- function() {
  arq <- achar_arquivo(ARQ_USUARIOS, pastas = getwd())   # só na pasta do painel
  if (is.na(arq)) return(NULL)
  tryCatch({
    u <- readxl::read_excel(arq, col_types = "text")
    names(u) <- tolower(trimws(names(u)))
    tibble::tibble(usuario = trimws(u$usuario), senha = trimws(u$senha),
                   perfil = tolower(trimws(u$perfil)), gsap = trimws(dplyr::coalesce(u$gsap, ""))) %>%
      dplyr::filter(!is.na(usuario), usuario != "")
  }, error = function(e) { warning("Não consegui ler ", ARQ_USUARIOS, ": ", conditionMessage(e)); NULL })
}

menu_itens <- function(perfil = "vigilancia") {
  todos <- list(
    registro      = menuItem("Registro de Casos", tabName = "registro", icon = icon("plus-circle")),
    monitoramento = menuItem("Monitoramento", tabName = "monitoramento", icon = icon("chart-bar")),
    acompanhamento = menuItem("Gestantes em acompanhamento", tabName = "acompanhamento", icon = icon("person-pregnant")),
    alertas       = menuItem("Alertas e Lembretes", tabName = "alertas", icon = icon("bell")),
    pendencias    = menuItem("Pendências & Encaminhamentos", tabName = "pendencias", icon = icon("tasks")),
    falhas        = menuItem("Desfecho por GSAP", tabName = "falhas", icon = icon("triangle-exclamation")),
    plano         = menuItem("Plano de ação", tabName = "plano", icon = icon("list-check")),
    analise       = menuItem("Análise epidemiológica", icon = icon("chart-line"), startExpanded = FALSE,
                             menuSubItem("Indicadores e metas", tabName = "ep_ind"),
                             menuSubItem("Perfil — gestantes", tabName = "ep_perfil_sg"),
                             menuSubItem("Perfil — congênita", tabName = "ep_perfil_sc"),
                             menuSubItem("Série histórica", tabName = "ep_serie"),
                             menuSubItem("Diagrama de controle", tabName = "ep_diagrama"),
                             menuSubItem("Mapas de calor", tabName = "ep_mapa"),
                             menuSubItem("Qualidade do dado", tabName = "ep_qualidade"),
                             menuSubItem("Boletim automático", tabName = "ep_boletim")),
    relatorios    = menuItem("Relatórios", tabName = "relatorios", icon = icon("file-pdf"))
  )
  itens <- if (identical(perfil, "gsap")) todos[intersect(names(todos), ABAS_GSAP)] else todos
  do.call(sidebarMenu, c(list(id = "tabs"), unname(itens)))
}

# anos disponíveis nas bases do SINAN (para o filtro do menu lateral)
ANOS_EP <- sort(unique(c(BASE_SG$ano, BASE_SC$ano)), decreasing = TRUE)
if (!length(ANOS_EP)) ANOS_EP <- as.integer(format(Sys.Date(), "%Y"))

CSS_SDS_NORTE <- "
  :root {
    --azul-marinho: #0D1F3C; --azul-escuro: #0F2550; --azul-medio: #1A3A6B;
    --dourado: #C9A84C; --dourado-claro: #E2C06D;
    --texto: #111111; --texto-suave: #4B5563; --linha: #D8DEE8;
    --fundo: #F7F8FA; --card: #FFFFFF; --sombra: 0 8px 24px rgba(13,31,60,.08);
  }
  body, .content-wrapper, .right-side { background-color: var(--fundo) !important; }
  body, h1, h2, h3, h4, h5, .main-header .logo, .sidebar-menu { font-family: 'Inter', sans-serif !important; }
  body { color: var(--texto); padding-bottom: 64px; }

  /* topo e menu lateral */
  .skin-blue .main-header .logo,
  .skin-blue .main-header .logo:hover { background: var(--azul-marinho) !important; color: #fff; font-weight: 700; }
  .skin-blue .main-header .navbar { background: linear-gradient(135deg, var(--azul-marinho), var(--azul-escuro)) !important;
                                    border-bottom: 4px solid var(--dourado); }
  .skin-blue .main-sidebar, .skin-blue .left-side { background-color: var(--azul-marinho) !important; }
  .skin-blue .sidebar-menu > li > a { color: #E8EDF5 !important; }
  .skin-blue .main-sidebar label { color: #E8EDF5; font-size: 12px; }
  .skin-blue .treeview-menu > li > a { color: #C8D6EE !important; }
  .skin-blue .treeview-menu > li.active > a { color: #E2C06D !important; font-weight: 600; }
  .skin-blue .sidebar-menu > li.active > a,
  .skin-blue .sidebar-menu > li:hover > a { background: var(--azul-medio) !important; border-left: 4px solid var(--dourado) !important; color: #fff !important; }

  /* faixa de título (igual ao painel de dengue) */
  .titulo-header { background: linear-gradient(135deg, var(--azul-marinho), var(--azul-escuro)); color: #fff;
                   padding: 20px; text-align: center; border-bottom: 4px solid var(--dourado);
                   border-radius: 0 0 14px 14px; box-shadow: var(--sombra); margin: -15px -15px 18px -15px; }
  .titulo-header h2 { margin: 0 0 6px 0; font-weight: 700; font-size: 26px; color: #fff !important; }
  .titulo-header h5 { margin: 0; font-size: 15px; color: #E8EDF5; }
  .content h2 { color: var(--azul-marinho); font-weight: 700; font-size: 22px; }

  /* caixas = cards brancos com borda dourada */
  .box { background: var(--card); border: 1px solid #E7EBF1 !important; border-top: 4px solid var(--dourado) !important;
         border-radius: 14px; box-shadow: var(--sombra); }
  .box.box-solid > .box-header, .box > .box-header { background: #fff !important; color: var(--azul-marinho) !important;
         border-bottom: 1px solid #E7EBF1; border-radius: 14px 14px 0 0; }
  .box .box-title { font-weight: 700; font-size: 16px; }
  .box.box-danger  { border-top-color: #BF0413 !important; }
  .box.box-success { border-top-color: #1B7F3B !important; }

  /* value boxes = cards do padrão */
  .small-box { background: #fff !important; color: var(--texto) !important; border: 1px solid #E7EBF1;
               border-top: 4px solid var(--dourado); border-radius: 14px; box-shadow: var(--sombra); text-align: center; }
  .small-box h3 { color: var(--azul-marinho); font-weight: 700; }
  .small-box p  { color: var(--dourado); font-weight: 600; }
  .small-box .icon { color: rgba(13,31,60,.12) !important; }
  .small-box.bg-red h3, .small-box.bg-maroon h3 { color: #BF0413; }

  .btn-primary { background-color: var(--azul-marinho) !important; border-color: var(--azul-marinho) !important; }
  .btn-success { background-color: #1B7F3B !important; border-color: #1B7F3B !important; }
  .box.bg-light-blue { background-color: #fff !important; color: var(--texto) !important; }

  /* selos/alertas */
  .selo { display:inline-block; padding:6px 12px; border-radius:999px; font-weight:600; margin:4px 0; font-size:13px; }
  .aviso { padding:8px 12px; border-radius:10px; font-size:13px; margin:6px 0 10px 0; border:1px solid #E7EBF1; }
  .aviso-vermelho { background:#FDECEC; color:#8B0A13; border-color:#F5C2C7; }
  .aviso-amarelo  { background:#FFF7E0; color:#7A5600; border-color:#F2DB9B; }
  .aviso-verde    { background:#E8F5EC; color:#1B5E32; border-color:#B7DFC3; }
  .aviso-azul     { background:#EAF0FA; color:#0F2550; border-color:#C8D6EE; }

  table.dataTable td { white-space: nowrap; }
  table.dataTable td:last-child { white-space: normal; }

  /* rodapé com logos */
  .footer-sds { position: fixed; bottom: 0; left: 0; width: 100%; background: #fff; color: var(--texto-suave);
                padding: 6px 24px; z-index: 1100; font-size: 12px; border-top: 1px solid #E7EBF1;
                display: flex; align-items: center; justify-content: space-between; }
  .footer-sds .logos-rodape { display: flex; align-items: center; gap: 18px; }
"

ui <- dashboardPage(
  skin = "blue",
  title = "Painel de Sífilis — SDS Norte",
  dashboardHeader(title = "Sífilis | SDS Norte", titleWidth = 260),
  dashboardSidebar(
    width = 260,
    sidebarMenuOutput("menu"),
    tags$div(id = "ep_filtros",
             tags$hr(style = "border-color:#1A3A6B; margin:10px 12px;"),
             tags$div(style = "padding:0 12px; color:#E8EDF5; font-size:12px; font-weight:600;",
                      "FILTROS DA ANÁLISE EPIDEMIOLÓGICA"),
             selectInput("ep_ano", "Ano:", choices = ANOS_EP, selected = ANOS_EP[1]),
             selectInput("ep_ra", "RA de residência:",
                         choices = c("Todas", sort(unique(c(BASE_SG$ra, BASE_SC$ra)))), selected = "Todas")
    ),
    tags$div(style = "padding:10px 12px; color:#C8D6EE; font-size:12px;", uiOutput("usuario_logado"))
  ),
  dashboardBody(
    useShinyjs(),
    tags$head(
      tags$link(rel = "stylesheet",
                href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;600;700&display=swap"),
      tags$style(HTML(CSS_SDS_NORTE))
    ),
    tags$div(
      class = "titulo-header",
      h2("Painel de Monitoramento de Sífilis Gestacional e Congênita"),
      h5("Região de Saúde Norte | NVEPI — DIRAPS | Base de dados: SINAN (SIFGENET / SIFICNET)")
    ),
    
    # LIBERAÇÃO MANUAL DE DATAS
    # >>> PATCH CORRIGIDO: liberar SOMENTE os campos de data e limpar placeholders indevidos
    tags$script(HTML("
  (function(){
    var DATE_IDS = [
      // Gestante / Caso
      'data_nascimento','dum','data_diagnostico',
      'data_primeira_dose','data_segunda_dose','data_terceira_dose','data_parto',
      'data_primeira_dose_r2','data_segunda_dose_r2','data_terceira_dose_r2','data_tr_3tri','data_1a_consulta',
      // Relatórios (dateRangeInput cria _start e _end)
      'relatorio_periodo_start','relatorio_periodo_end',
      // Modais (pendências)
      'md_sla','md_enviado','md_resposta','md_sla2','log_env_dt','log_resp_dt'
    ];

    var TEXT_IDS_TO_CLEAN = [
      'numero_notificacao','endereco','numero_notificacao_rn','cpf_cns_rn','cpf_cns','telefone',
      'nome_gestante','nome_rn'
    ];

    function normalizeDateString(s){
      if(!s) return '';
      s = (''+s).trim();

      // dd/mm/yyyy ou dd-mm-yyyy
      var m = s.match(/^([0-9]{1,2})[\\/-]([0-9]{1,2})[\\/-]([0-9]{4})$/);
      if(m){
        var d  = ('0'+m[1]).slice(-2);
        var mo = ('0'+m[2]).slice(-2);
        var y  = m[3];
        return y + '-' + mo + '-' + d; // ISO
      }
      // yyyy-mm-dd ou yyyy/mm/dd
      m = s.match(/^([0-9]{4})[\\/-]([0-9]{1,2})[\\/-]([0-9]{1,2})$/);
      if(m){
        var y  = m[1];
        var mo = ('0'+m[2]).slice(-2);
        var d  = ('0'+m[3]).slice(-2);
        return y + '-' + mo + '-' + d; // ISO
      }
      return s; // deixa como está se não reconheceu
    }

    function pushToShiny(id){
      var el = document.getElementById(id);
      if(!el) return;
      var v = normalizeDateString(el.value || '');
      if(v && el.value !== v){ el.value = v; } // feedback para o usuário
      if(window.Shiny && Shiny.setInputValue){
        Shiny.setInputValue(id, v, {priority: 'event'});
      }else{
        // fallback para bindings que escutam 'change'
        var evt = new Event('change', {bubbles:true});
        el.dispatchEvent(evt);
      }
    }

    function attachDateBehavior(id){
      var el = document.getElementById(id);
      if(!el) return;
      // libera digitação manual
      el.removeAttribute('readonly');
      if(!el.placeholder || !el.placeholder.trim()){
        el.placeholder = 'aaaa-mm-dd ou dd/mm/aaaa';
      }
      // envia em blur/change/keyup (com debounce)
      var deb = null;
      ['change','blur'].forEach(function(ev){
        el.addEventListener(ev, function(){ pushToShiny(id); });
      });
      el.addEventListener('keyup', function(){
        if(deb) clearTimeout(deb);
        deb = setTimeout(function(){ pushToShiny(id); }, 300);
      });
    }

    function cleanTextPlaceholders(){
      TEXT_IDS_TO_CLEAN.forEach(function(id){
        var el = document.getElementById(id);
        if(!el) return;
        if(el.placeholder && /\\d{4}-\\d{2}-\\d{2}|dd\\/mm\\/aaaa|aaaa-mm-dd/i.test(el.placeholder)){
          el.placeholder = '';
        }
      });
    }

    function init(){
      DATE_IDS.forEach(attachDateBehavior);
      cleanTextPlaceholders();
    }

    document.addEventListener('shiny:connected', init);
    document.addEventListener('shiny:value',     init);
    document.addEventListener('shown.bs.modal',  init);
    setTimeout(init, 300);
    setInterval(init, 1500);
  })();
")),
    
    
    
    tags$div(id = "app_conteudo", style = if (USAR_LOGIN) "display:none;" else "",
             tabItems(
               # -------- Registro
               tabItem(
                 tabName = "registro",
                 
                 # 1) SIFGENET primeiro
                 fluidRow(
                   box(
                     title = "Triagem SIFGENET (novas notificações)",
                     width = 12, status = "danger", solidHeader = TRUE,
                     helpText("Registros que estão no SIFGENET e ainda não estão na sua base do app."),
                     uiOutput("sifgenet_fonte"),
                     DT::DTOutput("triagem_sifgenet_tab"),
                     actionButton(
                       "importar_sifgenet",
                       "Importar registro selecionado",
                       icon = icon("download"),
                       class = "btn-success"
                     )
                   )
                 ),
                 
                 # 2) título da parte de registro
                 h2("Registro de Caso de Sífilis Gestacional"),
                 
                 # 3) formulário da gestante
                 fluidRow(
                   box(
                     title = "Dados da Gestante",
                     width = 6, status = "primary", solidHeader = TRUE,
                     numericInput(
                       "ano", "Ano",
                       value = as.integer(format(Sys.Date(), "%Y")),
                       min = 2000, max = 2100, step = 1
                     ),
                     fluidRow(
                       column(8, textInput("numero_notificacao", "Número da Notificação")),
                       column(4, tags$div(style = "margin-top:25px;",
                                          actionButton("buscar_ficha", "Buscar ficha", icon = icon("magnifying-glass"),
                                                       class = "btn-primary btn-sm", width = "100%")))
                     ),
                     uiOutput("ficha_status"),
                     textInput("nome_gestante", "Nome da Gestante*"),
                     airDatepickerInput(
                       inputId = "data_nascimento",
                       label = "Data de Nascimento*",
                       value = NULL,
                       placeholder = "",
                       autoClose = TRUE,
                       clearButton = TRUE,
                       dateFormat = "yyyy-MM-dd"
                     ),
                     textInput("cpf_cns", "CPF/CNS"),
                     selectInput("ra", "RA (Região Administrativa)", choices = c("", RA_OPTS)),
                     uiOutput("fora_area_badge"),
                     textInput("endereco", "Endereço Completo"),
                     textInput("telefone", "Telefone", placeholder = "(00) 00000-0000")
                   ),
                   box(
                     title = "Dados de Saúde",
                     width = 6, status = "primary", solidHeader = TRUE,
                     selectInput("gsap",   "GSAP",   choices = c("")),
                     selectInput("ubs",    "UBS",    choices = c("")),
                     selectInput("equipe", "Equipe", choices = c("")),
                     uiOutput("ivt_info"),   # IVS da equipe
                     airDatepickerInput(
                       "dum", "Data da Última Menstruação (DUM)",
                       value = NULL, placeholder = "",
                       autoClose = TRUE, clearButton = TRUE,
                       dateFormat = "yyyy-MM-dd"
                     ),
                     checkboxInput("dum_sem_info", "DUM sem informação", value = FALSE),
                     uiOutput("ig_atual_info"),
                     uiOutput("dpp_calculado"),
                     airDatepickerInput("data_1a_consulta", "Data da 1ª consulta de pré-natal", value = NULL, placeholder = "",
                                        autoClose = TRUE, clearButton = TRUE, dateFormat = "yyyy-MM-dd"),
                     uiOutput("ig_1a_consulta_info"),
                     selectInput(
                       "classificacao_sifilis", "Classificação da Sífilis",
                       choices = c(
                         "", "Primária", "Secundária",
                         "Terciária", "Latente Recente",
                         "Latente Tardia", "Ignorado"
                       )
                     ),
                     airDatepickerInput(
                       "data_diagnostico", "Data do Diagnóstico",
                       value = NULL,
                       placeholder = "",
                       autoClose = TRUE,
                       clearButton = TRUE,
                       dateFormat = "yyyy-MM-dd"
                     ),
                     selectInput("exame_diagnostico", "Exame realizado no diagnóstico", choices = EXAMES_DIAG),
                     fluidRow(
                       column(6, conditionalPanel(
                         "input.exame_diagnostico.indexOf('TR') > -1",
                         selectInput("resultado_tr_diagnostico", "Resultado do TR", choices = RESULT_TR))),
                       column(6, conditionalPanel(
                         "input.exame_diagnostico.indexOf('VDRL') > -1 || input.exame_diagnostico == 'Outro não treponêmico'",
                         textInput("titulo_diagnostico", "Titulação do VDRL", placeholder = "ex.: 1:8")))
                     ),
                     selectInput("trimestre_diagnostico", "Momento do diagnóstico (trimestre, parto ou aborto)",
                                 choices = TRIMESTRES),
                     uiOutput("trimestre_info"),
                     tags$div(style = "font-size:12px; color:#4B5563; margin-top:-4px;",
                              "O seguimento mensal deve usar o mesmo teste não treponêmico do diagnóstico (NT 14/2023).")
                   )
                 ),
                 
                 
                 fluidRow(
                   # --------- COLUNA ESQUERDA ---------------------------------------------------
                   column(
                     width = 6,
                     
                     # (1) PRÉ-NATAL — TRATAMENTO + VDRL MENSAL  (SEM ALTERAR IDs)
                     box(
                       title = "Pré-natal  — tratamento + VDRL mensal",
                       width = 12, status = "warning", solidHeader = TRUE,
                       
                       tags$div(
                         style="margin:-6px 0 10px 0; font-size:12px; color:#555;",
                         tags$b("Atenção:"),
                         " Tratamento adequado = penicilina benzatina, esquema completo para o estágio, intervalo de 7 a 9 dias entre as doses e ",
                         tags$b("início até 30 dias antes do parto"), "."
                       ),
                       uiOutput("status_calc_badge"),
                       uiOutput("situacao_parto_info"),
                       tags$details(style = "font-size:12px; color:#4B5563; margin:4px 0 8px 0;",
                                    tags$summary(tags$b("Como o status do tratamento é calculado")),
                                    tags$ol(
                                      tags$li("Esquema pelo estágio: primária, secundária e latente recente = 1 dose; terciária, latente tardia e ignorada = 3 doses."),
                                      tags$li("3 doses: intervalo entre as doses de 7 a 9 dias (NT 14/2023). Fora disso = inadequado; mais de 9 dias sem a dose seguinte = abandono (reiniciar)."),
                                      tags$li("Com a data do parto/aborto preenchida: se a 1ª dose foi há menos de 30 dias do parto, ou o esquema não terminou antes do parto = INADEQUADO (nunca 'Completo')."),
                                      tags$li("Parto/aborto sem nenhuma dose = gestante não tratada."),
                                      tags$li("Reinfecção: a dose da reinfecção também precisa ser 30 dias ou mais antes do parto/aborto.")
                                    )),
                       uiOutput("motivo_tratamento_info"),
                       
                       airDatepickerInput(
                         "data_primeira_dose","Data da 1ª dose",
                         value = NULL, placeholder = "",
                         autoClose = TRUE, clearButton = TRUE,
                         dateFormat = "yyyy-MM-dd"
                       ),
                       fluidRow(
                         column(
                           6,
                           airDatepickerInput(
                             "data_segunda_dose","Data da 2ª dose",
                             value = NULL, placeholder = "",
                             autoClose = TRUE, clearButton = TRUE,
                             dateFormat = "yyyy-MM-dd"
                           )
                         ),
                         column(
                           6,
                           airDatepickerInput(
                             "data_terceira_dose","Data da 3ª dose",
                             value = NULL, placeholder = "",
                             autoClose = TRUE, clearButton = TRUE,
                             dateFormat = "yyyy-MM-dd"
                           )
                         )
                       ),
                       
                       uiOutput("proximas_doses_info"),
                       
                       # ======= REINFECÇÃO (dose única) =======
                       checkboxInput("tem_reinfeccao", "Reinfecção (iniciar novo esquema)", value = FALSE),
                       conditionalPanel(
                         condition = "input.tem_reinfeccao === true",
                         tags$hr(),
                         tags$h4("Reinfecção — dose única"),
                         
                         textInput("numero_notificacao_reinf", "Nº da notificação da reinfecção"),
                         uiOutput("reinf_notif_info"),
                         
                         airDatepickerInput(
                           "data_primeira_dose_r2",
                           "Data da dose (reinfecção)",
                           value = NULL,
                           placeholder = "",
                           autoClose = TRUE,
                           clearButton = TRUE,
                           dateFormat = "yyyy-MM-dd"
                         ),
                         uiOutput("status_r2_info")
                       ),
                       # ======= fim reinfecção =======
                       
                       tags$hr(),
                       tags$h5("2º teste rápido no 3º trimestre (28 a 32 semanas)"),
                       fluidRow(
                         column(6, airDatepickerInput("data_tr_3tri", "Data do TR", value = NULL, placeholder = "",
                                                      autoClose = TRUE, clearButton = TRUE, dateFormat = "yyyy-MM-dd")),
                         column(6, selectInput("resultado_tr_3tri", "Resultado", choices = RESULT_TR))
                       ),
                       uiOutput("tr3_info"),
                       
                       selectInput(
                         "status_tratamento", "Status do Tratamento",
                         choices = c("", "Não iniciado", "Em andamento",
                                     "Tratamento inadequado", "Completo", "Abandonou")
                       ),
                       selectInput(
                         "tratamento_parceiro", "Tratamento do Parceiro",
                         choices = c("", "Sim", "Não", "Sem informação")
                       ),
                       tags$hr(),
                       
                       tags$h5("VDRL da Gestante — acompanhamento mensal"),
                       tags$p(
                         style = "margin-top:10px; color:#555;",
                         "O acompanhamento do VDRL deverá ser feito a cada mês, até o fim da gestação."
                       ),
                       actionButton("add_vdrl_gest", "Adicionar linha"),
                       actionButton("del_vdrl_gest", "Remover linha selecionada", class = "btn-warning"),
                       DTOutput("vdrl_gest_tab")
                     ),
                     
                     # (2) DADOS DO RECÉM-NASCIDO (mantém IDs)
                     box(
                       title = "Dados do Recém-Nascido",
                       width = 12, status = "success", solidHeader = TRUE,
                       numericInput("ano_rn", "Ano (RN)", value = as.integer(format(Sys.Date(), "%Y")),
                                    min = 2000, max = 2100, step = 1),
                       textInput("numero_notificacao_rn", "Número da Notificação (RN)"),
                       textInput("nome_rn", "Nome do Recém-Nascido"),
                       textInput("cpf_cns_rn", "CPF/CNS do Recém-Nascido"),
                       uiOutput("desfecho_auto_info"),
                       selectInput("desfecho_rn", "Desfecho do Recém-Nascido",
                                   choices = c("", "Sífilis Congênita", "Criança exposta",
                                               "Natimorto", "Aborto", "Sem informação")),
                       tags$div(style = "font-size:12px; color:#4B5563;",
                                "Preenchido automaticamente ao informar a data do parto. Natimorto e aborto são escolhidos manualmente.")
                     )
                   ),
                   
                   # --------- COLUNA DIREITA ----------------------------------------------------
                   column(
                     width = 6,
                     
                     # (3) PARTO (mantém IDs)
                     box(
                       title = "Parto",
                       width = 12, status = "warning", solidHeader = TRUE,
                       
                       numericInput(
                         "consultas_prenatal",
                         "Nº de consultas de pré-natal realizadas",
                         value = NA, min = 0, max = 40, step = 1
                       ),
                       uiOutput("consultas_info"),
                       
                       airDatepickerInput(
                         "data_parto",
                         "Data do parto ou aborto",
                         value = NULL,
                         placeholder = "",
                         autoClose = TRUE,
                         clearButton = TRUE,
                         dateFormat = "yyyy-MM-dd"
                       ),
                       checkboxInput("reinf_parto", "Reinfecção identificada no parto (VDRL do parto com aumento de título após tratamento)", value = FALSE),
                       
                       tags$h5("VDRL da Mãe (no parto) — histórico"),
                       actionButton("add_vdrl_mae", "Adicionar linha"),
                       actionButton("del_vdrl_mae", "Remover linha selecionada", class = "btn-warning"),
                       DTOutput("vdrl_mae_tab"),
                       
                       tags$h5(tags$br(), "VDRL do Bebê (no parto) — histórico"),
                       actionButton("add_vdrl_bebe", "Adicionar linha"),
                       actionButton("del_vdrl_bebe", "Remover linha selecionada", class = "btn-warning"),
                       DTOutput("vdrl_bebe_tab")
                     ),
                     
                     # (4) ACOMPANHAMENTO DO RN (abaixo do Parto)
                     box(
                       title = "Acompanhamento do Recém-Nascido",
                       width = 12, status = "success", solidHeader = TRUE,
                       uiOutput("selo_finalizado_rn"),
                       uiOutput("proximos_vdrl"),
                       tags$h5(tags$br(), "Histórico de VDRL do RN (acompanhamento)"),
                       actionButton("add_vdrl_rn", "Adicionar linha"),
                       actionButton("del_vdrl_rn", "Remover linha selecionada", class = "btn-warning"),
                       DTOutput("vdrl_rn_tab")
                     )
                   )
                 ),
                 
                 fluidRow(
                   box(title = "Sinalizações / Pendências", width = 12, status = "info", solidHeader = TRUE,
                       checkboxGroupInput("flags", "Selecione uma ou mais opções:",
                                          choices = FLAGS, selected = NULL, inline = FALSE),
                       textAreaInput("flags_obs", "Observações (opcional):", rows = 3,
                                     placeholder = "Descreva detalhes, contatos, combinados, etc.")
                   )
                 ),
                 fluidRow(
                   box(width = 12, background = "light-blue",
                       actionButton("salvar_registro", "Salvar Registro", icon = icon("save"),
                                    class = "btn-primary btn-lg"),
                       textOutput("mensagem_sucesso")
                   )
                 )
               ),
               
               
               # -------- Monitoramento
               tabItem(tabName = "monitoramento",
                       h2("Monitoramento de Casos"),
                       fluidRow(
                         valueBoxOutput("bx_gestacionais", width = 2),
                         valueBoxOutput("bx_congenita",    width = 2),
                         valueBoxOutput("bx_crianca_exp",  width = 2),
                         valueBoxOutput("bx_natimorto", width = 2),
                         valueBoxOutput("bx_aborto",    width = 2)
                       ),
                       fluidRow(
                         box(title = "Filtros", width = 12, status = "primary", solidHeader = TRUE,
                             fluidRow(
                               column(3, selectInput("filtro_ano",    "Ano:",    choices = c("Todos"))),
                               column(3, selectInput("filtro_gsap",   "GSAP:",   choices = c("Todos"))),
                               column(3, selectInput("filtro_ubs",    "UBS:",    choices = c("Todos"))),
                               column(3, selectInput("filtro_equipe", "Equipe:", choices = c("Todos")))
                             )
                         )
                       ),
                       fluidRow(
                         box(title = "Classificação clínica materna", width = 6, status = "primary",
                             solidHeader = TRUE, plotlyOutput("grafico_classificacao_materna")),
                         box(title = "Status do tratamento (materno)", width = 6, status = "primary",
                             solidHeader = TRUE, plotlyOutput("grafico_tratamento_materno"))
                       ),
                       fluidRow(
                         box(title = "VDRL da criança (último resultado no acompanhamento)",
                             width = 6, status = "primary", solidHeader = TRUE,
                             plotlyOutput("grafico_vdrl_crianca")),
                         box(title = "Tratamento do parceiro", width = 6, status = "primary",
                             solidHeader = TRUE, plotlyOutput("grafico_tratamento_parceiro"))
                       ),
                       fluidRow(
                         box(title = "Tratamento materno — início vs parto/diagnóstico",
                             width = 6, status = "primary", solidHeader = TRUE,
                             plotlyOutput("grafico_tratamento_timing")),
                         box(title = "VDRL materno — quem está realizando (últimos 40 dias)",
                             width = 6, status = "primary", solidHeader = TRUE,
                             plotlyOutput("grafico_vdrl_gestante_andamento"))
                       ),
                       
                       fluidRow(
                         box(title = tagList(icon("pen"), " Lista de Casos"), width = 12, status = "primary", solidHeader = TRUE,
                             actionButton("editar_selecionado",  "Editar registro selecionado",  icon = icon("edit"),  class = "btn-primary"),
                             actionButton("excluir_selecionado", "Excluir registro selecionado", icon = icon("trash"), class = "btn-danger"),
                             br(), br(),
                             DTOutput("tabela_casos"))
                       )
               ),
               
               
               
               # -------- Alertas
               tabItem(tabName = "alertas",
                       h2("Alertas e Lembretes"),
                       fluidRow(
                         box(title = "Filtros", width = 12, status = "primary", solidHeader = TRUE,
                             fluidRow(
                               column(3, selectInput("al_gsap", "GSAP:", choices = c("Todas"))),
                               column(3, selectInput("al_ubs", "UBS:", choices = c("Todas"))),
                               column(3, selectInput("al_equipe", "Equipe:", choices = c("Todas"))),
                               column(3, radioButtons("al_situacao", "Mostrar:", c("Atrasados e próximos", "Somente atrasados"), inline = FALSE))
                             ),
                             tags$p(style = "font-size:12px; color:#4B5563; margin:0;",
                                    "Os alertas só saem da lista quando o registro é preenchido no caso (dose, VDRL, TR, parceria, parto). ",
                                    "Vermelho = atrasado | amarelo = vence em até 7 dias. Cada tabela tem filtro por coluna e botão para Excel."))
                       ),
                       uiOutput("al_resumo"),
                       fluidRow(
                         box(title = "Doses de penicilina (intervalo de 7 a 9 dias)", width = 12, status = "warning", solidHeader = TRUE,
                             DTOutput("alertas_tratamento"),
                             tags$p(style = "font-size:12px; color:#4B5563; margin-top:6px;", tags$b("Critério: "), "gestante sem parto registrado: diagnóstico sem 1ª dose; ou esquema de 3 doses com a próxima dose faltando (prevista 7 dias após a anterior; acima de 9 dias = reiniciar). Sai da lista quando a dose é registrada."))
                       ),
                       fluidRow(
                         box(title = "TR de sífilis no 3º trimestre (28 a 32 semanas pela DUM)", width = 12, status = "danger", solidHeader = TRUE,
                             DTOutput("alertas_tr3"),
                             tags$p(style = "font-size:12px; color:#4B5563; margin-top:6px;", tags$b("Critério: "), "gestante com DUM, sem parto, diagnosticada antes do 3º trimestre e sem o 2º TR registrado. Prazo = 32 semanas pela DUM; aparece a partir de 28 semanas. Sai quando a data do 2º TR é registrada."))
                       ),
                       fluidRow(
                         box(title = "VDRL mensal — gestante", width = 12, status = "info", solidHeader = TRUE,
                             DTOutput("alertas_vdrl_gestante"),
                             tags$p(style = "font-size:12px; color:#4B5563; margin-top:6px;", tags$b("Critério: "), "gestante com diagnóstico e sem parto. Próximo VDRL = 1 mês após o último VDRL registrado (ou após o diagnóstico, se não houver nenhum). Aparece 14 dias antes e continua, em vermelho, enquanto o VDRL do mês não for registrado."))
                       ),
                       fluidRow(
                         box(title = "Parto próximo ou DPP vencida sem registro do parto", width = 12, status = "danger", solidHeader = TRUE,
                             DTOutput("alertas_parto"),
                             tags$p(style = "font-size:12px; color:#4B5563; margin-top:6px;", tags$b("Critério: "), "DPP (calculada pela DUM) nos próximos 14 dias ou já vencida, sem data de parto/aborto registrada."))
                       ),
                       fluidRow(
                         box(title = "Seguimento do RN — VDRL com 1, 3, 6, 12 e 18 meses (até 2 NR consecutivos)", width = 12, status = "info", solidHeader = TRUE,
                             DTOutput("alertas_vdrl"),
                             tags$p(style = "font-size:12px; color:#4B5563; margin-top:6px;", tags$b("Critério: "), "RN com parto registrado (exceto natimorto e aborto). Marcos: 1, 3, 6, 12 e 18 meses a partir do VDRL do nascimento. O próximo marco é o seguinte ao último VDRL de acompanhamento registrado. Atrasados continuam na lista. Encerra com 2 resultados NR consecutivos ou com os 5 marcos registrados."))
                       ),
                       fluidRow(
                         box(title = "Tratamento da parceria pendente", width = 12, status = "primary", solidHeader = TRUE,
                             DTOutput("alertas_parceiros"),
                             tags$p(style = "font-size:12px; color:#4B5563; margin-top:6px;", tags$b("Critério: "), "todo caso com tratamento da parceria = 'Não' ou em branco/'Sem informação'. Sai da lista só quando for marcado 'Sim'. Prazo de referência: 7 dias após o diagnóstico da gestante."))
                       ),
                       fluidRow(
                         box(title = "Pendências que vencem em 7 dias", width = 6, status = "primary", solidHeader = TRUE,
                             DTOutput("alertas_pend_semana")),
                         box(title = "Pendências atrasadas", width = 6, status = "danger", solidHeader = TRUE,
                             DTOutput("alertas_pend_atrasadas"))
                       )
               ),
               
               # -------- Plano de ação
               tabItem(tabName = "acompanhamento",
                       h2("Gestantes em acompanhamento"),
                       fluidRow(
                         box(width = 12, status = "primary", solidHeader = TRUE, title = "Filtros",
                             fluidRow(
                               column(3, selectInput("ac_gsap", "GSAP:", choices = c("Todas"))),
                               column(3, selectInput("ac_ubs", "UBS:", choices = c("Todas"))),
                               column(3, selectInput("ac_tri", "Trimestre atual:",
                                                     choices = c("Todos", "1º trimestre", "2º trimestre", "3º trimestre", "IG desconhecida"))),
                               column(3, checkboxInput("ac_so_pendencia", "Só gestantes com alguma pendência", FALSE))
                             ),
                             tags$p(style = "font-size:12px; color:#4B5563; margin:0;",
                                    "Gestantes com diagnóstico de sífilis e sem parto/aborto registrado. Idade gestacional calculada pela DUM, para a data de hoje."))
                       ),
                       uiOutput("ac_cards"),
                       fluidRow(box(width = 12, status = "primary", solidHeader = TRUE, title = "Situação de cada gestante hoje",
                                    DTOutput("ac_tabela")))
               ),
               
               tabItem(tabName = "plano",
                       h2("Plano de ação regional — sífilis congênita (APS Norte 2026/2027)"),
                       uiOutput("plano_fonte"),
                       uiOutput("plano_cards"),
                       fluidRow(
                         box(width = 5, title = "Situação das ações por eixo", status = "primary", solidHeader = TRUE,
                             plotlyOutput("plano_graf", height = "340px")),
                         box(width = 7, title = "Próximos prazos e atrasos", status = "danger", solidHeader = TRUE,
                             DTOutput("plano_prazos"))
                       ),
                       fluidRow(
                         box(width = 12, title = "Matriz de ações (5W2H)", status = "primary", solidHeader = TRUE,
                             tags$p(style = "font-size:12px; color:#4B5563;",
                                    "Lida da planilha cujo nome começa com 'plano-de-acao' (a versão mais recente da pasta). Para atualizar, salve a nova versão na pasta."),
                             DTOutput("plano_tab"))
                       )
               ),
               
               # -------- Pendências & Encaminhamentos
               tabItem(
                 tabName = "pendencias",
                 
                 fluidRow(
                   box(
                     width = 12, title = "Pendências", status = "primary", solidHeader = TRUE,
                     
                     # filtros simples (opcional)
                     fluidRow(
                       column(
                         4,
                         selectInput("pend_filtro_status", "Filtrar por status",
                                     choices = c("Todos", "Não iniciado", "Em andamento", "Pendente", "Concluído"),
                                     selected = "Todos")
                       ),
                       column(
                         4,
                         selectInput("pend_filtro_prioridade", "Filtrar por prioridade",
                                     choices = c("Todas", "Baixa", "Média", "Alta", "Urgente"),
                                     selected = "Todas")
                       ),
                       column(
                         4,
                         selectInput("pend_filtro_flag", "Filtrar por FLAG",
                                     choices = c("Todas"),
                                     selected = "Todas")
                       )
                     ),
                     fluidRow(
                       column(4, selectInput("pend_f_gsap",   "Filtrar por GSAP",   choices = c("Todas"), selected = "Todas")),
                       column(4, selectInput("pend_f_ubs",    "Filtrar por UBS",    choices = c("Todas"), selected = "Todas")),
                       column(4, selectInput("pend_f_equipe", "Filtrar por equipe", choices = c("Todas"), selected = "Todas"))
                     ),
                     
                     br(),
                     
                     actionButton("pend_btn_status", "Mudar status e prioridade", icon = icon("check")),
                     
                     br(), br(),
                     
                     DT::dataTableOutput("tbl_pendencias")
                   )
                 )
               ),
               
               # -------- Falhas por GSAP
               tabItem(
                 tabName = "falhas",
                 h2("Desfecho por GSAP"),
                 fluidRow(
                   box(width = 12, title = "Filtros", status = "primary", solidHeader = TRUE,
                       fluidRow(
                         column(3, selectInput("falhas_ano", "Ano:", choices = c("Todos"))),
                         column(3, selectInput("falhas_gsap", "GSAP:", choices = c("Todas"))),
                         column(3, selectInput("falhas_tipo", "Desfecho ou fator de risco:",
                                               choices = list("Todos" = "Todas",
                                                              "Desfechos (falha)" = DESFECHOS_LISTA,
                                                              "Fatores de risco" = FATORES_RISCO,
                                                              "Qualidade do registro" = QUALIDADE_REGISTRO))),
                         column(3, br(), downloadButton("baixar_falhas", "Baixar planilha (CSV)", class = "btn-primary"))
                       ),
                       tags$p(style = "font-size:12px; color:#4B5563; margin:0;",
                              "Base: casos registrados no painel. Critérios: NT 14/2023-MS, NI 2/2017-SVS/MS e Plano Distrital de ",
                              "Resposta Intensificada à Sífilis Congênita. Casos 'Fora de Área' ficam fora da contagem por GSAP.")
                   )
                 ),
                 fluidRow(
                   valueBoxOutput("fx_casos",  width = 3),
                   valueBoxOutput("fx_com_falha", width = 3),
                   valueBoxOutput("fx_trat_adeq", width = 3),
                   valueBoxOutput("fx_sc", width = 3)
                 ),
                 fluidRow(
                   box(width = 12, title = "Desfechos — falhas: sífilis congênita, aborto e natimorto", status = "danger", solidHeader = TRUE,
                       uiOutput("fx_desfechos"),
                       DTOutput("tab_desfechos"))
                 ),
                 fluidRow(
                   box(width = 12, title = "Fatores de risco e desfechos por GSAP (nº de casos)", status = "primary", solidHeader = TRUE,
                       DTOutput("tab_falhas_gsap"))
                 ),
                 fluidRow(
                   box(width = 6, title = "Casos por UBS / equipe", status = "primary", solidHeader = TRUE,
                       DTOutput("tab_falhas_ubs")),
                   box(width = 6, title = "Fatores de risco mais frequentes", status = "primary", solidHeader = TRUE,
                       plotlyOutput("graf_falhas_tipo", height = "380px"))
                 ),
                 fluidRow(
                   box(width = 12, title = "Notificações por desfecho / fator de risco e GSAP", status = "primary", solidHeader = TRUE,
                       tags$p(style = "font-size:12px; color:#4B5563; margin-top:-4px;",
                              "Uma linha para cada desfecho ou fator de risco em cada GSAP, com os números das notificações. ",
                              "Use os botões para copiar ou baixar em Excel e enviar às GSAPs."),
                       DTOutput("tab_falhas_notif"))
                 ),
                 fluidRow(
                   box(width = 12, title = "Casos com desfecho crítico ou fator de risco (oportunidades perdidas — subsídio ao CRITV)",
                       status = "danger", solidHeader = TRUE,
                       DTOutput("tab_falhas_casos"))
                 )
               ),
               
               # ================================================================
               # ANÁLISE EPIDEMIOLÓGICA (bases completas do SINAN)
               # ================================================================
               tabItem(tabName = "ep_ind",
                       h2("Indicadores e metas"),
                       uiOutput("ep_nv_aviso"),
                       uiOutput("ep_cards"),
                       fluidRow(
                         box(width = 7, title = "Indicadores do ano selecionado", status = "primary", solidHeader = TRUE,
                             DTOutput("ep_tab_indicadores"),
                             tags$p(class = "nota", style = "font-size:12px; color:#4B5563; margin-top:8px;",
                                    "Metas do Plano Distrital de Resposta Intensificada à Sífilis Congênita (eliminação da transmissão vertical). ",
                                    "'SC sem notificação de SG da mãe' compara o nome da mãe na ficha de SC com as gestantes notificadas (todos os anos).")),
                         box(width = 5, title = "Casos por RA de residência", status = "primary", solidHeader = TRUE,
                             plotlyOutput("ep_graf_ra", height = "420px"))
                       )
               ),
               tabItem(tabName = "ep_perfil_sg",
                       h2("Perfil epidemiológico — sífilis em gestante"),
                       fluidRow(
                         box(width = 4, title = "Faixa etária", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sg_faixa", height = "300px")),
                         box(width = 4, title = "Raça/cor", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sg_raca", height = "300px")),
                         box(width = 4, title = "Escolaridade", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sg_escol", height = "300px"))
                       ),
                       fluidRow(
                         box(width = 4, title = "Trimestre do diagnóstico", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sg_tri", height = "300px")),
                         box(width = 4, title = "Classificação clínica", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sg_classe", height = "300px")),
                         box(width = 4, title = "Esquema de tratamento prescrito", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sg_esq", height = "300px"))
                       ),
                       fluidRow(
                         box(width = 4, title = "Parceria tratada", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sg_parc", height = "300px")),
                         box(width = 8, title = "Momento do diagnóstico ao longo dos anos (% por trimestre)", status = "primary", solidHeader = TRUE,
                             plotlyOutput("ep_sg_tri_ano", height = "300px"),
                             tags$p(style = "font-size:12px; color:#4B5563;",
                                    "Quanto maior a fatia do 1º trimestre, mais precoce a captação. Diagnóstico no 3º trimestre aumenta o risco de tratamento a menos de 30 dias do parto."))
                       )
               ),
               tabItem(tabName = "ep_perfil_sc",
                       h2("Perfil epidemiológico — sífilis congênita"),
                       fluidRow(
                         box(width = 4, title = "Mãe fez pré-natal?", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sc_prenatal", height = "300px")),
                         box(width = 4, title = "Momento do diagnóstico materno", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sc_momento", height = "300px")),
                         box(width = 4, title = "Tratamento materno", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sc_tratm", height = "300px"))
                       ),
                       fluidRow(
                         box(width = 4, title = "Parceria tratada", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sc_parc", height = "300px")),
                         box(width = 4, title = "Evolução", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sc_evol", height = "300px")),
                         box(width = 4, title = "Diagnóstico final", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sc_dfin", height = "300px"))
                       ),
                       fluidRow(
                         box(width = 6, title = "Faixa etária da mãe", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sc_faixa", height = "300px")),
                         box(width = 6, title = "Raça/cor da mãe", status = "primary", solidHeader = TRUE, plotlyOutput("ep_sc_raca", height = "300px"))
                       )
               ),
               tabItem(tabName = "ep_serie",
                       h2("Série histórica"),
                       fluidRow(
                         box(width = 12, title = "Casos por ano e incidência de sífilis congênita", status = "primary", solidHeader = TRUE,
                             plotlyOutput("ep_serie_graf", height = "380px"))
                       ),
                       fluidRow(
                         box(width = 6, title = "Resumo por ano", status = "primary", solidHeader = TRUE, DTOutput("ep_serie_tab")),
                         box(width = 6, title = "Evolução por RA", status = "primary", solidHeader = TRUE,
                             radioButtons("ep_serie_agravo", NULL, c("Sífilis em gestante", "Sífilis congênita"), inline = TRUE),
                             plotlyOutput("ep_serie_ra", height = "330px"))
                       )
               ),
               tabItem(tabName = "ep_diagrama",
                       h2("Diagrama de controle"),
                       fluidRow(
                         box(width = 12, status = "primary", solidHeader = TRUE, title = "Parâmetros",
                             fluidRow(
                               column(4, radioButtons("ep_diag_agravo", "Agravo", c("Sífilis em gestante", "Sífilis congênita"), inline = TRUE)),
                               column(8, selectizeInput("ep_diag_ref", "Anos de referência (padrão: 5 anos anteriores, sem 2020 e 2021)",
                                                        choices = NULL, multiple = TRUE))
                             ))
                       ),
                       fluidRow(
                         box(width = 8, title = "Casos por mês x faixa esperada", status = "primary", solidHeader = TRUE,
                             plotlyOutput("ep_diag_graf", height = "400px")),
                         box(width = 4, title = "Como ler", status = "primary", solidHeader = TRUE,
                             tags$ul(style = "font-size:13px; line-height:1.5;",
                                     tags$li(tags$b(style = "color:#1f78b4;", "Mediana: "), "o valor típico do mês nos anos de referência."),
                                     tags$li(tags$b(style = "color:#6baed6;", "Faixa azul (Q1–Q3): "), "metade central dos anos de referência — zona esperada."),
                                     tags$li(tags$b(style = "color:#33a02c;", "Limite superior: "), "média + 1,96 desvio-padrão. Acima dele, o mês está acima do esperado."),
                                     tags$li(tags$b(style = "color:#d62728;", "Linha vermelha: "), "ano selecionado no filtro."),
                                     tags$li("Para sífilis, um aumento pode refletir mais testagem e notificação (positivo) e não só mais transmissão. ",
                                             "Leia junto com a testagem e a cobertura de pré-natal.")))
                       ),
                       fluidRow(box(width = 12, title = "Valores do diagrama", status = "primary", solidHeader = TRUE, DTOutput("ep_diag_tab")))
               ),
               tabItem(tabName = "ep_mapa",
                       h2("Mapas de calor"),
                       fluidRow(
                         box(width = 12, status = "primary", solidHeader = TRUE, title = "Parâmetros",
                             fluidRow(
                               column(5, radioButtons("ep_mapa_agravo", "Agravo", c("Sífilis em gestante", "Sífilis congênita"), inline = TRUE)),
                               column(4, checkboxInput("ep_mapa_todos_anos", "Mostrar todos os anos no mapa", FALSE)),
                               column(3, uiOutput("ep_mapa_info"))
                             ))
                       ),
                       fluidRow(
                         box(width = 12, title = "Concentração dos casos por UBS de referência", status = "primary", solidHeader = TRUE,
                             leaflet::leafletOutput("ep_mapa", height = "520px"),
                             tags$p(style = "font-size:12px; color:#4B5563; margin-top:6px;",
                                    "Casos acompanhados no painel, posicionados na UBS de referência. Círculo vermelho: nº de casos da UBS. Pontos azuis: todas as UBS. ",
                                    "Mapa de uso interno: não publicar com zoom que identifique residências."))
                       ),
                       fluidRow(
                         box(width = 6, title = "RA x mês (ano selecionado)", status = "primary", solidHeader = TRUE,
                             plotlyOutput("ep_calor_ra_mes", height = "320px")),
                         box(width = 6, title = "Ano x mês (série histórica)", status = "primary", solidHeader = TRUE,
                             plotlyOutput("ep_calor_ano_mes", height = "320px"))
                       )
               ),
               tabItem(tabName = "ep_qualidade",
                       h2("Qualidade do dado"),
                       fluidRow(
                         box(width = 7, title = "Completude dos campos-chave (ano selecionado)", status = "primary", solidHeader = TRUE,
                             DTOutput("ep_completude"),
                             tags$p(style = "font-size:12px; color:#4B5563;", "Vermelho < 70% | amarelo 70–89% | verde ≥ 90% (preenchido e não ignorado).")),
                         box(width = 5, title = "Oportunidade da notificação (gestante)", status = "primary", solidHeader = TRUE,
                             plotlyOutput("ep_oportunidade", height = "330px"),
                             tags$p(style = "font-size:12px; color:#4B5563;", "Prazo legal: até 7 dias entre o diagnóstico e a notificação."))
                       ),
                       fluidRow(
                         box(width = 6, title = "Possíveis duplicidades — gestante (mesmo nome e nascimento)", status = "warning", solidHeader = TRUE,
                             DTOutput("ep_duplicidades")),
                         box(width = 6, title = "SC sem notificação de sífilis em gestante da mãe", status = "danger", solidHeader = TRUE,
                             DTOutput("ep_sc_sem_sg"),
                             tags$p(style = "font-size:12px; color:#4B5563;", "Oportunidade perdida (pré-natal sem diagnóstico/notificação) ou nome divergente — conferir no SINAN."))
                       ),
                       fluidRow(
                         box(width = 12, title = "Colunas encontradas nos arquivos do SINAN", status = "primary", solidHeader = TRUE,
                             collapsible = TRUE, collapsed = TRUE, uiOutput("ep_colunas"))
                       )
               ),
               tabItem(tabName = "ep_boletim",
                       h2("Boletim epidemiológico automático"),
                       fluidRow(
                         box(width = 12, status = "primary", solidHeader = TRUE, title = "Gerar boletim",
                             tags$p("O boletim usa o ano e a RA escolhidos no menu lateral. Não contém nomes nem números de notificação."),
                             actionButton("ep_boletim_previa", "Ver prévia", icon = icon("eye"), class = "btn-primary"),
                             downloadButton("ep_boletim_baixar", "Baixar boletim (HTML)", class = "btn-success"),
                             tags$p(style = "font-size:12px; color:#4B5563; margin-top:8px;",
                                    "Para PDF: abra o HTML no navegador e use Imprimir > Salvar como PDF."))
                       ),
                       fluidRow(box(width = 12, status = "primary", solidHeader = TRUE, title = "Prévia", uiOutput("ep_boletim_frame")))
               ),
               
               # -------- Relatórios
               tabItem(tabName = "relatorios",
                       h2("Relatórios"),
                       fluidRow(
                         box(title = "Gerar Relatório", width = 4, status = "primary", solidHeader = TRUE,
                             selectInput("relatorio_tipo", "Tipo de Relatório:",
                                         choices = c("Casos por Período", "Evolução de Tratamento",
                                                     "Resultados de Acompanhamento",
                                                     "Informe Sífilis Gestacional e Congênita- NVEPI-Norte",
                                                     "Relatório de desfecho por GSAP")),
                             dateRangeInput("relatorio_periodo", "Período:",
                                            start = Sys.Date() - 365, end = Sys.Date()),
                             selectInput("relatorio_formato", "Formato:", choices = c("PDF", "Excel")),
                             downloadButton("gerar_relatorio", "Gerar Relatório", class = "btn-success")),
                         box(title = "Visualização Prévia", width = 8, status = "primary", solidHeader = TRUE,
                             uiOutput("previa_relatorio")
                         )
                       )
               )
             )
    ),  # fim do app_conteudo
    
    tags$footer(class = "footer-sds",
                tags$span("Elaborado por Kamilla Araújo Leite - Sanitarista"),
                tags$div(class = "logos-rodape",
                         tags$img(src = "logo_nvepi.png", height = "40px"),
                         tags$img(src = "logo_sala_situacao.png", height = "40px"),
                         tags$img(src = "logo_residencia.png", height = "30px")))
  )
)


######################################################################
### PASSO 14 — SERVIDOR (CÁLCULOS, GRÁFICOS, TABELAS E RELATÓRIOS)
######################################################################

server <- function(input, output, session) {
  current_id <- reactiveVal("")  
  ### ---------------------------------------------------------------
  ### 14.0 — Login e perfis (vigilância x GSAP)
  ### ---------------------------------------------------------------
  # Gravação protegida: perfil GSAP é somente leitura
  somente_leitura <- function() isTRUE(session$userData$somente_leitura)
  salvar_dados <- function(df) {
    if (somente_leitura()) {
      showNotification("Perfil somente leitura: nada foi gravado.", type = "warning")
      return(invisible(FALSE))
    }
    write.csv(dplyr::bind_rows(df, dados_antigos), "dados_sifilis.csv", row.names = FALSE, na = "")
    invisible(TRUE)
  }
  write_pend <- function(df) {
    if (somente_leitura()) return(invisible(FALSE))
    write.csv(dplyr::bind_rows(df, pend_antigas), "pendencias.csv", row.names = FALSE, na = "")
  }
  write_pend_log <- function(df) {
    if (somente_leitura()) return(invisible(FALSE))
    df$data_evento <- as.POSIXct(df$data_evento, tz = "UTC")
    write.csv(df, "pendencias_log.csv", row.names = FALSE, na = "")
  }
  
  perfil        <- reactiveVal(NULL)
  usuario_atual <- reactiveVal("")
  usuarios      <- if (USAR_LOGIN) ler_usuarios() else NULL
  login_ativo   <- USAR_LOGIN && !is.null(usuarios) && nrow(usuarios) > 0
  
  mostrar_login <- function(msg = NULL) {
    showModal(modalDialog(
      title = tagList(icon("lock"), " Painel de Sífilis — SDS Norte"),
      textInput("login_usuario", "Usuário"),
      passwordInput("login_senha", "Senha"),
      if (!is.null(msg)) tags$div(class = "aviso aviso-vermelho", msg),
      footer = actionButton("login_entrar", "Entrar", class = "btn-primary"),
      easyClose = FALSE, size = "s"
    ))
  }
  
  if (login_ativo) {
    mostrar_login()
  } else {
    if (USAR_LOGIN) showNotification(paste0(ARQ_USUARIOS, " não encontrado na pasta do painel: aberto sem login (perfil Vigilância)."),
                                     type = "warning", duration = 10)
    usuario_atual("vigilância"); perfil("vigilancia")
  }
  
  observeEvent(input$login_entrar, {
    u <- usuarios[tolower(usuarios$usuario) == tolower(trimws(input$login_usuario %||% "")) &
                    usuarios$senha == (input$login_senha %||% ""), , drop = FALSE]
    if (!nrow(u)) { mostrar_login("Usuário ou senha incorretos."); return() }
    removeModal()
    pf <- if (identical(u$perfil[1], "gsap")) "gsap" else "vigilancia"
    if (pf == "gsap") {
      gs <- trimws(strsplit(u$gsap[1], ";")[[1]])
      session$userData$somente_leitura <- TRUE
      session$userData$gsaps <- gs
      d <- dados();       dados(d[norm_str(d$gsap) %in% norm_str(gs), , drop = FALSE])
      p <- pendencias();  pendencias(p[norm_str(p$gsap_snap) %in% norm_str(gs), , drop = FALSE])
    }
    usuario_atual(u$usuario[1])
    perfil(pf)
  })
  
  output$menu <- renderMenu({
    req(perfil())
    menu_itens(perfil())
  })
  
  observeEvent(perfil(), {
    pf <- perfil()
    if (pf == "gsap") {
      shinyjs::hide("ep_filtros")
      for (id in c("editar_selecionado", "excluir_selecionado", "pend_btn_status", "pend_btn_enviado",
                   "pend_btn_resposta", "salvar_registro", "importar_sifgenet", "buscar_ficha")) shinyjs::hide(id)
    }
    shinyjs::delay(400, {
      updateTabItems(session, "tabs", if (pf == "gsap") "monitoramento" else "registro")
      shinyjs::show("app_conteudo")
    })
  })
  
  output$usuario_logado <- renderUI({
    req(perfil())
    tagList(icon("user"), " ", usuario_atual(),
            if (perfil() == "gsap") paste0(" — ", paste(session$userData$gsaps, collapse = ", "), " (somente leitura)") else " — Vigilância",
            if (login_ativo) tagList(tags$br(), actionLink("sair", "Sair", icon = icon("right-from-bracket"), style = "color:#E2C06D;")))
  })
  observeEvent(input$sair, session$reload())
  
  
  
  ### ---------------------------------------------------------------
  ### 14.1 — Carrega o banco do painel (dados_sifilis.csv)
  ### ---------------------------------------------------------------
  # casos antes de ANO_INICIO_MONITORAMENTO (guardados, fora do monitoramento)
  dados_antigos <- NULL 
  # ---- carrega dados do app ----
  dados <- reactiveVal({
    if (file.exists("dados_sifilis.csv")) {
      df <- read.csv(
        "dados_sifilis.csv",
        stringsAsFactors = FALSE,
        colClasses = c(
          id_registro = "character",
          numero_notificacao = "character",
          numero_notificacao_rn = "character",
          numero_notificacao_reinf = "character"
        )
      )
      df <- ensure_cols(df, template_df)
      df <- coerce_types_to_template(df, template_df)
      df$id_registro <- as.character(trimws(df$id_registro))
      df_old <- df
      df <- repair_ids(df)
      if (!identical(df_old$id_registro, df$id_registro)) {
        try(write.csv(df, "dados_sifilis.csv", row.names = FALSE, na = ""), silent = TRUE)
      }
      ano_ref <- dplyr::coalesce(as.numeric(format(as_date_or_na(df$data_diagnostico), "%Y")), as.numeric(df$ano))
      antigo  <- !is.na(ano_ref) & ano_ref < ANO_INICIO_MONITORAMENTO
      dados_antigos <- df[antigo, , drop = FALSE]
      df[!antigo, , drop = FALSE]
    } else {
      df <- template_df
      df$id_registro <- as.character(trimws(df$id_registro))
      df
    }
  })
  
  ### ---------------------------------------------------------------
  ### 14.2 — Triagem do SIFGENET e importação
  ### ---------------------------------------------------------------
  # ---- carrega SIFGENET pra triagem ----
  sifgenet_raw <- reactiveVal( SIFGENET_TRIAGEM )
  
  output$sifgenet_fonte <- renderUI({
    df <- sifgenet_raw()
    info <- if (!is.null(df)) attr(df, "arquivo") else NULL
    if (is.null(info)) {
      return(tags$div(class = "aviso aviso-vermelho",
                      icon("circle-exclamation"), " Arquivo ", tags$b(paste0(NOME_SIFGENET, ".dbf")),
                      " não encontrado em nenhuma unidade ou pasta conectada. Unidades que o R conseguiu abrir: ",
                      paste(PASTAS_BUSCA[dir.exists(PASTAS_BUSCA)], collapse = " | "),
                      ". Se o Z: não aparecer nesta lista, o R não está enxergando a unidade: copie os SIFGENET/SIFICNET para a pasta 'dados' do painel."))
    }
    tags$div(class = "aviso aviso-azul",
             icon("database"), " Fonte: ", tags$code(info$caminho),
             " | atualizado em ", format(info$data, "%d/%m/%Y %H:%M"))
  })
  
  # apenas os que não estão no CSV do app
  sifgenet_pendentes <- reactive({
    df_sif <- sifgenet_raw()
    df_app <- dados()
    if (is.null(df_sif) || !nrow(df_sif)) return(data.frame())
    
    if (!"NU_NOTIFIC" %in% names(df_sif)) return(data.frame())
    ano_sif <- as.numeric(format(dplyr::coalesce(para_data(pega_col(df_sif, c("DT_DIAG", "DT_DIAGN"))),
                                                 para_data(pega_col(df_sif, "DT_NOTIFIC"))), "%Y"))
    df_sif <- df_sif[is.na(ano_sif) | ano_sif >= ANO_INICIO_MONITORAMENTO, , drop = FALSE]
    notifs_app <- na.omit(unique(df_app$numero_notificacao))
    
    df_sif %>%
      dplyr::filter(!(NU_NOTIFIC %in% notifs_app))
  })
  
  # tabela de triagem na tela
  output$triagem_sifgenet_tab <- DT::renderDT({
    df <- sifgenet_pendentes()
    if (is.null(df) || !nrow(df)) {
      return(DT::datatable(
        data.frame(Mensagem = "Nenhum registro novo encontrado no SIFGENET."),
        options = list(dom = 't')
      ))
    }
    mostrar <- c("NU_NOTIFIC", "NM_PACIENT", "NM_MAE", "DT_DIAGN", "DT_NASC", "ID_DISTRIT", "NM_BAIRRO", "RA_SUGERIDA")
    mostrar <- mostrar[mostrar %in% names(df)]
    DT::datatable(
      df[, mostrar, drop = FALSE],
      selection = "single",
      options = list(pageLength = 5, scrollX = TRUE)
    )
  })
  
  # botão "Importar registro selecionado"
  observeEvent(input$importar_sifgenet, {
    df_sif <- sifgenet_pendentes()
    s <- input$triagem_sifgenet_tab_rows_selected
    
    if (is.null(df_sif) || !nrow(df_sif) || is.null(s) || !length(s)) {
      showNotification("Selecione uma linha para importar.", type = "warning")
      return()
    }
    
    linha <- df_sif[s, , drop = FALSE]
    
    # cria 1 linha vazia a partir do template
    novo <- template_df[0, , drop = FALSE]
    novo[1, ] <- NA  # agora o data.frame tem 1 linha para receber os $
    
    # preenche com tudo o que já está na ficha de notificação
    novo$id_registro   <- novo_id()
    novo$data_registro <- Sys.Date()
    novo <- coerce_types_to_template(ensure_cols(novo, template_df), template_df)
    res  <- completar_com_ficha(novo, linha)
    novo <- res$rec
    if (is.na(novo$ano)) novo$ano <- as.integer(format(Sys.Date(), "%Y"))
    novo <- coerce_types_to_template(ensure_cols(novo, template_df), template_df)
    for (a in res$avisos) showNotification(a, type = "warning", duration = 10)
    
    # junta no banco do app
    df_app <- dados()
    df_app <- dplyr::bind_rows(df_app, novo)
    dados(df_app)
    
    # grava
    try(salvar_dados(df_app), silent = TRUE)
    
    showNotification(paste0("Registro importado do SIFGENET com ", length(res$preenchidos),
                            " campos da ficha. Complete o restante no formulário."), type = "message")
    ficha_msg(list(ok = TRUE, arquivo = basename(attr(sifgenet_raw(), "arquivo")$caminho %||% NOME_SIFGENET),
                   campos = res$preenchidos))
    
    preencher_form(novo[1, , drop = FALSE])
    updateTabItems(session, "tabs", "registro")
  })
  
  
  
  ### ---------------------------------------------------------------
  ### 14.3 — Pendências e históricos de VDRL (tabelas editáveis)
  ### ---------------------------------------------------------------
  # Pendências e log
  pend_todas   <- read_pend()
  pend_antigas <- pend_todas[pend_todas$id_registro %in% dados_antigos$id_registro, , drop = FALSE]
  pendencias   <- reactiveVal(pend_todas[!pend_todas$id_registro %in% dados_antigos$id_registro, , drop = FALSE])
  pend_log   <- reactiveVal(read_pend_log())
  
  # ---- históricos (tabelas editáveis)
  vdrl_mae  <- reactiveVal(nova_linha_vdrl())  # VDRL mãe no parto
  vdrl_bebe <- reactiveVal(nova_linha_vdrl())
  vdrl_rn   <- reactiveVal(nova_linha_vdrl())
  vdrl_gest <- reactiveVal(nova_linha_vdrl())  # VDRL mensal gestante
  
  render_hist_dt <- function(rv) renderDT({ datatable(rv(), editable = TRUE, selection = "single",
                                                      options = list(dom = 't', scrollX = TRUE, pageLength = 5)) })
  output$vdrl_mae_tab  <- render_hist_dt(vdrl_mae)
  output$vdrl_bebe_tab <- render_hist_dt(vdrl_bebe)
  output$vdrl_rn_tab   <- render_hist_dt(vdrl_rn)
  output$vdrl_gest_tab <- render_hist_dt(vdrl_gest)
  
  observeEvent(input$add_vdrl_mae,  { vdrl_mae (bind_rows(vdrl_mae(),  nova_linha_vdrl())) })
  observeEvent(input$add_vdrl_bebe, { vdrl_bebe(bind_rows(vdrl_bebe(), nova_linha_vdrl())) })
  observeEvent(input$add_vdrl_rn,   { vdrl_rn  (bind_rows(vdrl_rn(),   nova_linha_vdrl())) })
  observeEvent(input$add_vdrl_gest, { vdrl_gest(bind_rows(vdrl_gest(), nova_linha_vdrl())) })
  
  observeEvent(input$del_vdrl_mae,  { s <- input$vdrl_mae_tab_rows_selected;  if (length(s)) vdrl_mae (vdrl_mae() [-s, , drop=FALSE]) })
  observeEvent(input$del_vdrl_bebe, { s <- input$vdrl_bebe_tab_rows_selected; if (length(s)) vdrl_bebe(vdrl_bebe()[-s, , drop=FALSE]) })
  observeEvent(input$del_vdrl_rn,   { s <- input$vdrl_rn_tab_rows_selected;   if (length(s)) vdrl_rn  (vdrl_rn()  [-s, , drop=FALSE]) })
  observeEvent(input$del_vdrl_gest, { s <- input$vdrl_gest_tab_rows_selected; if (length(s)) vdrl_gest(vdrl_gest()[-s, , drop=FALSE]) })
  
  observeEvent(input$vdrl_mae_tab_cell_edit,  { edit_generic(input$vdrl_mae_tab_cell_edit,  vdrl_mae)  })
  
  observeEvent(input$vdrl_gest_tab_cell_edit, {
    edit_generic(input$vdrl_gest_tab_cell_edit, vdrl_gest)
  })
  
  observeEvent(input$vdrl_rn_tab_cell_edit, {
    edit_generic(input$vdrl_rn_tab_cell_edit, vdrl_rn)
  })
  
  observeEvent(input$vdrl_bebe_tab_cell_edit, {
    info <- input$vdrl_bebe_tab_cell_edit
    
    # 1) Aplica a edição na tabela de parto (bebê)
    edit_generic(info, vdrl_bebe)
    
    # 2) Copia para o histórico do RN apenas se a linha estiver válida
    df_b <- vdrl_bebe()
    r    <- info$row
    
    # >>> FIX 1: NROW(df_b) == 0 (evita usar ! em número)
    if (is.null(r) || NROW(df_b) == 0 || r < 1 || r > nrow(df_b)) return(invisible(NULL))
    
    # Extrai e normaliza campos
    d_raw <- df_b$Data[r]
    v_raw <- df_b$Valor[r]
    
    d   <- as_date_or_na(d_raw)            # Date(1) ou NA
    val <- normalize_vdrl_value(v_raw)     # chr(1), possivelmente ""
    
    # Garante escalar não-NA para o valor
    val <- as.character(val)
    if (length(val) == 0 || is.na(val)) val <- ""
    
    # Predicados livres de NA
    ok_date <- isTRUE(length(d) == 1 && !is.na(d))
    ok_val  <- isTRUE(nzchar(val))
    
    if (ok_date && ok_val) {
      rn <- vdrl_rn()
      
      # >>> FIX 2: any(..., na.rm = TRUE) para evitar NA no if
      # Protege também contra NA em rn$Data
      datas_rn   <- as_date_or_na(rn$Data)
      iguais_d   <- (!is.na(datas_rn)) & (datas_rn == d)
      ja_tem_data <- any(iguais_d, na.rm = TRUE)
      
      if (!isTRUE(ja_tem_data)) {
        rn <- dplyr::bind_rows(
          data.frame(Data = d, Valor = val, Observacao = "VDRL parto", stringsAsFactors = FALSE),
          rn
        )
        vdrl_rn(rn)
      }
    }
  })
  
  
  ### ---------------------------------------------------------------
  ### 14.4 — DPP, doses e status do tratamento (regra dos 30 dias)
  ### ---------------------------------------------------------------
  # =========================================================
  # DPP / DOSES / STATUS 
  # =========================================================
  
  # ===== cálculo automático do status de tratamento =====
  # (a regra completa, com os 30 dias antes do parto, está em calc_tratamento() no global.R;
  #  esta versão antiga fica só como referência e não é mais usada)
  calc_status_tratamento_antigo <- function(classificacao, d1, d2, d3, today = Sys.Date()){
    eh3 <- esquema_3_doses(classificacao %||% "")
    d1 <- as_date_or_na(d1); d2 <- as_date_or_na(d2); d3 <- as_date_or_na(d3)
    
    in_janela_7a9 <- function(a, b) {
      if (is.na(a) || is.na(b)) return(NA)
      diff_dias <- as.numeric(difftime(b, a, units = "days"))
      diff_dias >= 7 && diff_dias <= 9
    }
    
    # DOSE ÚNICA
    if (!eh3) {
      if (is.na(d1)) return("Não iniciado")
      return("Completo")
    }
    
    # 3 DOSES
    if (is.na(d1) && is.na(d2) && is.na(d3)) return("Não iniciado")
    
    j12 <- in_janela_7a9(d1, d2)
    j23 <- in_janela_7a9(d2, d3)
    
    if (!is.na(d1) && !is.na(d2) && !is.na(d3)) {
      if (isTRUE(j12) && isTRUE(j23)) return("Completo")
      return("Tratamento inadequado")
    }
    
    if (!is.na(j12) && !isTRUE(j12)) return("Tratamento inadequado")
    if (!is.na(j23) && !isTRUE(j23)) return("Tratamento inadequado")
    
    if (!is.na(d1) && is.na(d2) && today > (d1 + 9)) return("Abandonou")
    if (!is.na(d2) && is.na(d3) && today > (d2 + 9)) return("Abandonou")
    
    return("Em andamento")
  }
  
  # ---- DPP 
  dpp_calc <- reactive({
    if (isTRUE(input$dum_sem_info)) return(as.Date(NA))
    d_dum <- as_date_or_na(input$dum)
    if (is.na(d_dum)) return(as.Date(NA))
    d_dum + lubridate::weeks(40)
  })
  
  output$dpp_calculado <- renderUI({
    dpp <- dpp_calc()
    req(!is.na(dpp))
    infoBox(
      "Data Provável do Parto",
      value = format(dpp, "%d/%m/%Y"),
      icon = icon("baby"),
      color = "light-blue",
      fill = TRUE
    )
  })
  
  # ---- Próximas doses
  prox_doses <- debounce(reactive({
    d1  <- as_date_or_na(input$data_primeira_dose)
    cls <- input$classificacao_sifilis %||% ""
    if (is.na(d1)) return(NULL)
    
    if (esquema_3_doses(cls)) {
      list(tipo = "3d", d2 = d1 + lubridate::days(7), d3 = d1 + lubridate::days(14))
    } else {
      list(tipo = "1d")
    }
  }), millis = 250)
  
  output$proximas_doses_info <- renderUI({
    x <- prox_doses()
    if (is.null(x)) return(NULL)
    
    if (identical(x$tipo, "3d")) {
      tagList(
        infoBox("2ª dose", value = format(x$d2, "%d/%m/%Y"), icon = icon("syringe"), color = "yellow", fill = TRUE),
        infoBox("3ª dose", value = format(x$d3, "%d/%m/%Y"), icon = icon("syringe"), color = "orange", fill = TRUE)
      )
    } else {
      infoBox("Esquema", "Dose única", icon = icon("syringe"), color = "green", fill = TRUE)
    }
  })
  
  # ---- Reinfecção: próximas doses
  prox_doses_r2 <- reactive({
    req(isTRUE(input$tem_reinfeccao))
    d1  <- as_date_or_na(input$data_primeira_dose_r2)
    cls <- input$classificacao_sifilis %||% ""
    if (is.na(d1)) return(NULL)
    
    if (esquema_3_doses(cls)) {
      list(tipo = "3d", d2 = d1 + lubridate::days(7), d3 = d1 + lubridate::days(14))
    } else {
      list(tipo = "1d")
    }
  })
  
  output$proximas_doses_info_r2 <- renderUI({
    x <- prox_doses_r2()
    if (is.null(x)) return(NULL)
    
    if (identical(x$tipo, "3d")) {
      tagList(
        infoBox("2ª dose (reinfecção)", value = format(x$d2, "%d/%m/%Y"), icon = icon("syringe"), color = "yellow", fill = TRUE),
        infoBox("3ª dose (reinfecção)", value = format(x$d3, "%d/%m/%Y"), icon = icon("syringe"), color = "orange", fill = TRUE)
      )
    } else {
      infoBox("Esquema (reinfecção)", "Dose única", icon = icon("syringe"), color = "green", fill = TRUE)
    }
  })
  
  # ---- STATUS: calcula uma vez e reaproveita
  trat_calc <- debounce(reactive({
    calc_tratamento(
      input$classificacao_sifilis,
      input$data_primeira_dose,
      input$data_segunda_dose,
      input$data_terceira_dose,
      d_parto = input$data_parto,
      dpp     = dpp_calc(),
      today   = Sys.Date()
    )
  }), millis = 250)
  # status final: se houver reinfecção, vale o pior entre o 1º tratamento e o da reinfecção
  status_calc <- reactive({
    st <- trat_calc()$status
    r  <- reinf_calc()
    if (!is.null(r) && !identical(r$status, "Completo")) r$status else st
  })
  
  output$motivo_tratamento_info <- renderUI({
    mot <- trat_calc()$motivo
    r <- reinf_calc()
    if (!is.null(r) && nzchar(r$motivo)) mot <- r$motivo
    if (is.null(mot) || !nzchar(mot)) return(NULL)
    classe <- if (grepl("^Atenção", mot)) "aviso aviso-amarelo" else "aviso aviso-vermelho"
    tags$div(class = classe, icon("circle-exclamation"), " ", mot)
  })
  
  # atualiza o select só quando mudar (evita loop e travamento)
  observeEvent(status_calc(), {
    st <- status_calc()
    if (!identical(input$status_tratamento, st)) {
      updateSelectInput(session, "status_tratamento", selected = st)
    }
    shinyjs::disable("status_tratamento")
    session$userData$status_calc <- st
  }, ignoreInit = TRUE)
  
  output$status_calc_badge <- renderUI({
    st <- status_calc()
    
    cor <- switch(st,
                  "Completo"              = "background:#16a34a;color:#fff;",
                  "Em andamento"          = "background:#2563eb;color:#fff;",
                  "Não iniciado"          = "background:#475569;color:#fff;",
                  "Tratamento inadequado" = "background:#b45309;color:#fff;",
                  "Abandonou"             = "background:#b91c1c;color:#fff;",
                  "background:#6b7280;color:#fff;"
    )
    
    tags$div(
      style = paste0("display:inline-block;padding:6px 10px;border-radius:999px;font-weight:600;margin:6px 0;", cor),
      st
    )
  })
  
  # ---- STATUS reinfecção (simples)
  observeEvent(list(input$tem_reinfeccao, input$data_primeira_dose_r2), {
    if (isTRUE(input$tem_reinfeccao)) {
      d <- as_date_or_na(input$data_primeira_dose_r2)
      session$userData$status_calc_r2 <- if (!is.na(d)) "Completo" else "Não iniciado"
    } else {
      session$userData$status_calc_r2 <- NULL
    }
  }, ignoreInit = TRUE)
  
  output$status_calc_badge_r2 <- renderUI({
    req(isTRUE(input$tem_reinfeccao))
    st2 <- session$userData$status_calc_r2 %||% "Não iniciado"
    
    cor <- switch(st2,
                  "Completo"     = "background:#16a34a;color:#fff;",
                  "Não iniciado" = "background:#475569;color:#fff;",
                  "background:#6b7280;color:#fff;"
    )
    
    tags$div(
      style = paste0("display:inline-block;padding:6px 10px;border-radius:999px;font-weight:600;margin:6px 0;", cor),
      st2
    )
  })
  
  
  
  
  
  ### ---------------------------------------------------------------
  ### 14.5 — Trimestre, fora de área, consultas e desfecho automático do RN
  ### ---------------------------------------------------------------
  # =========================================================
  # TRIMESTRE NO DIAGNÓSTICO (automático pela DUM)
  # =========================================================
  ig_diag <- reactive({
    if (isTRUE(input$dum_sem_info)) return(NA_real_)
    ig_semanas(input$dum, input$data_diagnostico)
  })
  
  # DUM sem informação: limpa e bloqueia o campo da DUM
  observeEvent(input$dum_sem_info, {
    if (isTRUE(input$dum_sem_info)) {
      updateAirDateInput(session, "dum", value = NULL)
      shinyjs::disable("dum")
    } else shinyjs::enable("dum")
  })
  
  # Reinfecção: regra dos 30 dias antes do parto/aborto
  reinf_calc <- reactive({
    if (!isTRUE(input$tem_reinfeccao)) return(NULL)
    calc_reinfeccao(input$data_primeira_dose_r2, input$data_parto)
  })
  output$status_r2_info <- renderUI({
    r <- reinf_calc(); if (is.null(r)) return(NULL)
    cor <- switch(r$status, "Completo" = "aviso aviso-verde", "Tratamento inadequado" = "aviso aviso-vermelho", "aviso aviso-amarelo")
    tags$div(class = cor, tags$b(r$status), if (nzchar(r$motivo)) paste0(" — ", r$motivo))
  })
  
  # 2º TR no 3º trimestre: janela pela DUM e alerta se reagente
  output$tr3_info <- renderUI({
    res <- input$resultado_tr_3tri %||% ""
    if (identical(res, "Reagente")) {
      return(tags$div(class = "aviso aviso-vermelho", icon("circle-exclamation"),
                      " TR reagente no 3º trimestre: investigar reinfecção (comparar com o VDRL), tratar e marcar 'Reinfecção' se for o caso."))
    }
    if (!is.na(as_date_or_na(input$data_tr_3tri))) return(tags$div(class = "aviso aviso-verde", "2º TR registrado."))
    if (isTRUE(input$dum_sem_info)) return(tags$div(class = "aviso aviso-amarelo", "DUM sem informação: programar o TR pela idade gestacional estimada (USG)."))
    dum <- as_date_or_na(input$dum)
    if (is.na(dum)) return(NULL)
    tags$div(class = "aviso aviso-azul", "Janela do 2º TR: de ", format(dum + 196, "%d/%m/%Y"), " (28 sem) a ",
             format(dum + 224, "%d/%m/%Y"), " (32 sem). IG hoje: ",
             format(round(as.numeric(Sys.Date() - dum) / 7, 1), decimal.mark = ","), " semanas.")
  })
  
  observeEvent(ig_diag(), {
    tri <- trimestre_de(ig_diag())
    atual <- input$trimestre_diagnostico %||% ""
    if (!is.na(tri) && atual %in% c("", "1º trimestre", "2º trimestre", "3º trimestre", "Ignorado") &&
        !identical(atual, tri)) {
      updateSelectInput(session, "trimestre_diagnostico", selected = tri)
    }
  }, ignoreInit = TRUE)
  
  output$trimestre_info <- renderUI({
    ig <- ig_diag()
    if (is.na(ig)) {
      return(tags$div(style = "font-size:12px; color:#4B5563; margin:-6px 0 6px 0;",
                      if (isTRUE(input$dum_sem_info)) "DUM sem informação: escolha o momento do diagnóstico manualmente."
                      else "Informe a DUM e a data do diagnóstico para calcular o trimestre automaticamente."))
    }
    tri <- trimestre_de(ig)
    classe <- if (identical(tri, "3º trimestre")) "aviso aviso-vermelho" else "aviso aviso-azul"
    tags$div(class = classe, sprintf("IG no diagnóstico: %.1f semanas — %s", ig, tri),
             if (identical(tri, "3º trimestre")) " (diagnóstico tardio)")
  })
  
  # =========================================================
  # ENDEREÇO FORA DE ÁREA
  # =========================================================
  output$fora_area_badge <- renderUI({
    if (!eh_fora_area(input$ra)) return(NULL)
    tags$div(class = "aviso aviso-vermelho", icon("location-dot"), " ",
             tags$b("FORA DE ÁREA"), " — residência fora da Região de Saúde Norte. ",
             "Comunicar a região de residência e não contar na meta da GSAP.")
  })
  
  # =========================================================
  # CONSULTAS DE PRÉ-NATAL
  # =========================================================
  output$consultas_info <- renderUI({
    n <- suppressWarnings(as.integer(input$consultas_prenatal))
    if (length(n) == 0 || is.na(n)) return(NULL)
    if (n < PN_MIN_CONSULTAS) return(tags$div(class = "aviso aviso-vermelho",
                                              sprintf("%d consulta(s) presencial(is): abaixo do mínimo de %d.", n, PN_MIN_CONSULTAS)))
    tags$div(class = "aviso aviso-verde", sprintf("%d consultas presenciais: adequado (mínimo %d).", n, PN_MIN_CONSULTAS))
  })
  
  # IG hoje e 1ª consulta
  output$ig_atual_info <- renderUI({
    if (isTRUE(input$dum_sem_info)) return(NULL)
    parto <- as_date_or_na(input$data_parto)
    if (!is.na(parto)) return(NULL)
    ig <- ig_hoje(input$dum)
    if (is.na(ig)) return(NULL)
    tags$div(class = "aviso aviso-azul", icon("person-pregnant"), " Idade gestacional hoje: ",
             tags$b(format(ig, decimal.mark = ","), " semanas"), " (", trimestre_de(ig), ")")
  })
  output$ig_1a_consulta_info <- renderUI({
    d1c <- as_date_or_na(input$data_1a_consulta)
    if (is.na(d1c)) return(NULL)
    if (isTRUE(input$dum_sem_info) || is.na(as_date_or_na(input$dum)))
      return(tags$div(class = "aviso aviso-amarelo", "Sem DUM: não é possível calcular a IG da 1ª consulta."))
    ig <- round(as.numeric(d1c - as_date_or_na(input$dum)) / 7, 1)
    if (ig > IG_MAX_1A_CONSULTA)
      tags$div(class = "aviso aviso-vermelho", sprintf("1ª consulta com %s semanas: captação tardia (após %d semanas).",
                                                       format(ig, decimal.mark = ","), IG_MAX_1A_CONSULTA))
    else tags$div(class = "aviso aviso-verde", sprintf("1ª consulta com %s semanas: captação precoce.", format(ig, decimal.mark = ",")))
  })
  
  # Parto x status do tratamento
  output$situacao_parto_info <- renderUI({
    parto <- as_date_or_na(input$data_parto)
    if (is.na(parto)) {
      return(tags$div(class = "aviso aviso-azul", icon("person-pregnant"),
                      " Gestante sem parto registrado: o status ainda pode mudar (regra dos 30 dias antes do parto)."))
    }
    d1 <- as_date_or_na(input$data_primeira_dose)
    st <- status_calc()
    txt <- if (is.na(d1)) "nenhuma dose antes do parto" else paste0(as.numeric(parto - d1), " dias entre a 1ª dose e o parto/aborto")
    tags$div(class = if (identical(st, "Completo")) "aviso aviso-verde" else "aviso aviso-vermelho",
             icon("baby"), " Parto/aborto em ", format(parto, "%d/%m/%Y"), " — ", txt, ". Status no parto: ", tags$b(st))
  })
  
  # Nº da notificação da reinfecção: confere se existe e se é diferente da 1ª notificação
  output$reinf_notif_info <- renderUI({
    n <- trimws(input$numero_notificacao_reinf %||% "")
    if (!nzchar(n)) return(tags$div(class = "aviso aviso-vermelho", "Informe o nº da notificação da reinfecção."))
    if (identical(chave_notif(n), chave_notif(input$numero_notificacao %||% "")))
      return(tags$div(class = "aviso aviso-vermelho", "O nº da reinfecção é igual ao da 1ª notificação: reinfecção exige nova notificação."))
    ficha <- tryCatch(buscar_ficha(n, input$ano), error = function(e) NULL)
    if (is.null(ficha)) return(tags$div(class = "aviso aviso-amarelo", "Nº não encontrado no SIFGENET (ano do caso e ano corrente). Conferir no SINAN."))
    dt <- sifgenet_date(get_sif_col(ficha, c("DT_NOTIFIC")))
    tags$div(class = "aviso aviso-verde", "Notificação encontrada em ", attr(ficha, "arquivo"),
             if (!is.na(dt)) paste0(" (notificada em ", format(dt, "%d/%m/%Y"), ")"), ".")
  })
  
  # =========================================================
  # DESFECHO DO RN AUTOMÁTICO
  # =========================================================
  desfecho_sug <- reactive({
    sugerir_desfecho(
      status  = {
        r <- reinf_calc()
        if (!is.null(r) && !identical(r$status, "Completo")) "Tratamento inadequado" else status_calc()
      },
      d_parto = input$data_parto,
      tit_mae = ultimo_titulo(vdrl_mae()),
      tit_rn  = ultimo_titulo(vdrl_bebe())
    )
  })
  
  observeEvent(desfecho_sug(), {
    sug <- desfecho_sug()$desfecho
    atual <- input$desfecho_rn %||% ""
    # não sobrescreve natimorto/aborto escolhidos manualmente
    if (!is.na(sug) && atual %in% c("", "Sem informação", DESFECHOS_AUTO) && !identical(atual, sug)) {
      updateSelectInput(session, "desfecho_rn", selected = sug)
    }
  }, ignoreInit = TRUE)
  
  output$desfecho_auto_info <- renderUI({
    x <- desfecho_sug()
    classe <- if (is.na(x$desfecho)) "aviso aviso-azul"
    else if (x$desfecho == "Sífilis Congênita") "aviso aviso-vermelho" else "aviso aviso-verde"
    tags$div(class = classe,
             if (!is.na(x$desfecho)) tagList(tags$b(x$desfecho), " — "),
             x$motivo)
  })
  
  ### ---------------------------------------------------------------
  ### 14.6 — GSAP -> UBS -> Equipe, IVS e seguimento do RN
  ### ---------------------------------------------------------------
  ## KPIs natimorto/aborto
  dados_filtrados <- reactive({
    df <- dados(); if (!nrow(df)) return(df)
    if (!is.null(input$filtro_ano) && input$filtro_ano != "Todos") df <- df %>% filter(ano == suppressWarnings(as.numeric(input$filtro_ano)))
    if (!is.null(input$filtro_gsap) && input$filtro_gsap != "Todos") df <- df %>% filter(norm_str(gsap) == norm_str(input$filtro_gsap))
    if (!is.null(input$filtro_ubs) && input$filtro_ubs != "Todos")   df <- df %>% filter(norm_str(ubs) == norm_str(input$filtro_ubs))
    if (!is.null(input$filtro_equipe) && input$filtro_equipe != "Todos") df <- df %>% filter(norm_str(equipe) == norm_str(input$filtro_equipe))
    df
  })
  
  output$bx_natimorto <- renderValueBox({
    df <- dados_filtrados()
    valueBox(sum(df$desfecho_rn == "Natimorto", na.rm = TRUE), "Natimorto", icon = icon("heartbeat"), color = "maroon")
  })
  output$bx_aborto <- renderValueBox({
    df <- dados_filtrados()
    valueBox(sum(df$desfecho_rn == "Aborto", na.rm = TRUE), "Aborto", icon = icon("ban"), color = "black")
  })
  
  # ---- GSAP -> UBS -> Equipe (form)
  observe({ updateSelectInput(session, "gsap", choices = c("", sort(unique(ubs_ref$GSAP))), selected = "") })
  observeEvent(input$gsap, {
    if (is.null(input$gsap) || input$gsap == "") {
      updateSelectInput(session, "ubs",    choices = c(""), selected = "")
      updateSelectInput(session, "equipe", choices = c(""), selected = "")
      output$ivt_info <- renderUI(NULL); return()
    }
    ops_ubs <- ubs_ref |>
      dplyr::filter(norm_key(GSAP) == norm_key(input$gsap)) |>
      dplyr::pull(UBS) |> unique() |> sort()
    # mantém valor atual se não estiver nas choices
    if (!is.null(input$ubs) && nzchar(input$ubs) &&
        !any(norm_key(ops_ubs) == norm_key(input$ubs))) {
      ops_ubs <- sort(c(ops_ubs, input$ubs))
    }
    updateSelectInput(session, "ubs", choices = c("", ops_ubs),
                      selected = if (!is.null(input$ubs)) input$ubs else "")
    updateSelectInput(session, "equipe", choices = c(""), selected = "")
    output$ivt_info <- renderUI(NULL)
  })
  
  
  observeEvent(list(input$gsap, input$ubs), {
    if (is.null(input$gsap) || input$gsap == "" ||
        is.null(input$ubs)  || input$ubs  == "") {
      updateSelectInput(session, "equipe", choices = c(""), selected = ""); return()
    }
    ops_eqp <- ubs_ref |>
      dplyr::filter(norm_key(GSAP) == norm_key(input$gsap),
                    norm_key(UBS)  == norm_key(input$ubs)) |>
      dplyr::pull(Equipe) |> unique() |> sort()
    if (!is.null(input$equipe) && nzchar(input$equipe) &&
        !any(norm_key(ops_eqp) == norm_key(input$equipe))) {
      ops_eqp <- sort(c(ops_eqp, input$equipe))
    }
    updateSelectInput(session, "equipe", choices = c("", ops_eqp),
                      selected = if (!is.null(input$equipe)) input$equipe else "")
  })
  
  observeEvent(input$equipe, {
    req(input$gsap, input$ubs)
    if (is.null(input$equipe) || input$equipe == "") { output$ivt_info <- renderUI(NULL); return() }
    linha <- ubs_ref |> dplyr::filter(GSAP == input$gsap, UBS == input$ubs, Equipe == input$equipe) |> dplyr::slice(1)
    ivt <- if (nrow(linha)) linha$IVS else NA_character_
    output$ivt_info <- renderUI({
      if (is.na(ivt) || ivt == "") return(NULL)
      infoBox("IVS (vulnerabilidade social)", ivt, icon = icon("exclamation-triangle"), color = cor_ivs(ivt), fill = TRUE)
    })
  })
  observe({ updateSelectInput(session, "ra", choices = c("", RA_OPTS), selected = "") })
  
  ## GARANTIR CONTAGEM NO ACOMPANHAMENTO DO RN
  
  has_two_NR_acomp <- function(df) {
    if (is.null(df) || !NROW(df)) return(FALSE)
    # garantir colunas
    if (!"Observacao" %in% names(df)) df$Observacao <- ""
    if (!"Valor" %in% names(df)) df$Valor <- ""
    
    # mantém só o acompanhamento (tira o que for do parto)
    df2 <- df[ !grepl("parto", df$Observacao %||% "", ignore.case = TRUE), , drop = FALSE ]
    
    if (!NROW(df2)) return(FALSE)
    
    # normaliza o valor para maiúsculo e tira espaços
    vals <- toupper(trimws(as.character(df2$Valor)))
    # conta quantos são "NR"
    sum(vals == "NR", na.rm = TRUE) >= 2
  }
  
  
  
  # ---- Próximos VDRL RN
  
  vdrl_rn_norm <- reactive({
    df <- vdrl_rn()
    if (!nrow(df)) return(df)
    df$Data <- as_date_or_na(df$Data)
    df$Valor <- toupper(trimws(as.character(df$Valor %||% "")))
    df
  })
  
  vdrl_bebe_norm <- reactive({
    df <- vdrl_bebe()
    if (!nrow(df)) return(df)
    df$Data <- as_date_or_na(df$Data)
    df$Valor <- toupper(trimws(as.character(df$Valor %||% "")))
    df
  })
  
  output$proximos_vdrl <- renderUI({
    
    # históricos
    
    hist_rn  <- vdrl_rn_norm()
    hist_beb <- vdrl_bebe_norm()
    
    # 1) se já tem 2 NR de acompanhamento → finalizado
    if (has_two_NR_acomp(hist_rn)) {
      return(tagList(
        infoBox("Seguimento do RN", "Finalizado",
                icon = icon("circle-check"), color = "green", fill = TRUE),
        tags$p(
          style = "margin-top:8px;color:#2e7d32;font-weight:600;",
          "Após dois resultados não reagentes (NR) de acompanhamento do VDRL, o bebê está liberado para não realizar o seguimento."
        )
      ))
    }
    
    # 2) ainda não finalizou → calcular datas
    # data basal = menor data entre parto e acompanhamento
    d0_candidates <- c(hist_rn$Data, hist_beb$Data)
    if (!length(d0_candidates) || all(is.na(d0_candidates))) return(NULL)
    d0 <- min(d0_candidates, na.rm = TRUE)
    
    d1 <- d0 %m+% months(1)
    d3 <- d0 %m+% months(3)
    d6 <- d0 %m+% months(6)
    
    tagList(
      infoBox("VDRL (1 mês)",  value = format(d1, "%d/%m/%Y"),
              icon = icon("calendar-check"), color = "light-blue", fill = TRUE),
      infoBox("VDRL (3 meses)", value = format(d3, "%d/%m/%Y"),
              icon = icon("calendar"), color = "blue", fill = TRUE),
      infoBox("VDRL (6 meses)", value = format(d6, "%d/%m/%Y"),
              icon = icon("calendar"), color = "blue", fill = TRUE),
      tags$p(
        style = "margin-top:8px;color:#555;",
        "Após dois resultados não reagentes (NR) de acompanhamento do VDRL, o bebê está liberado para não realizar o seguimento."
      )
    )
  })
  
  
  # ===== Selo "FINALIZADO" no acompanhamento do RN =====
  output$selo_finalizado_rn <- renderUI({
    hist_rn <- vdrl_rn_norm()    
    hist_rn$Data <- as_date_or_na(hist_rn$Data)
    
    if (has_two_NR_acomp(hist_rn)) {
      tags$div(
        style = paste0(
          "display:inline-block;padding:6px 12px;border-radius:999px;",
          "font-weight:700;letter-spacing:0.5px;",
          "background:#16a34a;color:#fff;margin-bottom:8px;"
        ),
        HTML("&check;&nbsp; FINALIZADO")
      )
    } else {
      NULL
    }
  })
  
  
  
  ### ---------------------------------------------------------------
  ### 14.7 — Pendências (tabela e regras)
  ### ---------------------------------------------------------------
  # ------- KPIs Pendências
  output$bx_pend_ativas <- renderValueBox({
    df <- pendencias(); n <- sum(!df$status %in% c("Concluído","Cancelado"))
    valueBox(n, "Pendências ativas", icon = icon("inbox"), color = "purple")
  })
  
  
  # ------- Filtros dinâmicos para flags (pendências)
  observe({
    df <- pendencias()
    flags <- sort(unique(df$tipo_flag))
    updateSelectInput(session, "pend_filtro_flag", choices = c("Todas", flags), selected = "Todas")
    # ------- Filtros GSAP > UBS > equipe (pendências)
    observe({
      p <- pendencias()
      gs <- sort(unique(p$gsap_snap[!is.na(p$gsap_snap) & p$gsap_snap != ""]))
      updateSelectInput(session, "pend_f_gsap", choices = c("Todas", gs), selected = "Todas")
    })
    observeEvent(input$pend_f_gsap, {
      p <- pendencias()
      if (!identical(input$pend_f_gsap, "Todas")) p <- p[norm_str(p$gsap_snap) %in% norm_str(input$pend_f_gsap), , drop = FALSE]
      u <- sort(unique(p$ubs_snap[!is.na(p$ubs_snap) & p$ubs_snap != ""]))
      updateSelectInput(session, "pend_f_ubs", choices = c("Todas", u), selected = "Todas")
    })
    observeEvent(list(input$pend_f_gsap, input$pend_f_ubs), {
      p <- pendencias()
      if (!identical(input$pend_f_ubs, "Todas")) p <- p[norm_str(p$ubs_snap) %in% norm_str(input$pend_f_ubs), , drop = FALSE]
      e <- sort(unique(p$equipe_snap[!is.na(p$equipe_snap) & p$equipe_snap != ""]))
      updateSelectInput(session, "pend_f_equipe", choices = c("Todas", e), selected = "Todas")
    })
  })
  
  # ------- Data frame para a tabela de pendências (com regras SC)
  
  pend_table_df <- reactive({
    p  <- pendencias()
    dd <- dados()
    
    if (!nrow(p)) return(pend_template[0,])
    
    # --- [1] GARANTIA: criar pendências de SC que estiverem faltando --------------
    tem_sc <- vapply(dd$checklist_flags, function(js) {
      any(parse_flags(js) %in% "Seguimento da criança")
    }, logical(1))
    
    ids_sc <- dd$id_registro[tem_sc]
    ja_tem_sc <- with(p, id_registro[tipo_flag == "Seguimento da criança"])
    falta_criar <- setdiff(ids_sc, ja_tem_sc)
    
    if (length(falta_criar)) {
      p_novas <- lapply(falta_criar, function(idc) {
        caso_now <- dd %>% dplyr::filter(id_registro == idc) %>% dplyr::slice(1)
        data.frame(
          id_pendencia     = novo_id_pend(),
          id_registro      = idc,
          tipo_flag        = "Seguimento da criança",
          status           = "A Fazer",
          prioridade       = "Normal",
          responsavel_tipo = "",
          responsavel_id   = "",
          canal            = "SEI",
          sla_data         = sla_por_flag("Seguimento da criança"),
          criado_em        = Sys.Date(),
          atualizado_em    = Sys.Date(),
          numero_sei       = "",
          enviado_em       = as.Date(NA),
          respondido_em    = as.Date(NA),
          motivo_encerramento = "",
          nota_encerramento   = "",
          data_conclusao      = as.Date(NA),
          nome_gestante_snap = as.character(caso_now$nome_gestante %||% ""),
          gsap_snap          = as.character(caso_now$gsap          %||% ""),
          ubs_snap           = as.character(caso_now$ubs           %||% ""),
          equipe_snap        = as.character(caso_now$equipe        %||% ""),
          stringsAsFactors   = FALSE
        )
      }) |> dplyr::bind_rows()
      
      p <- dplyr::bind_rows(p_novas, p)
      p <- ensure_cols_like(p, pend_template)
      pendencias(p); write_pend(p)
      
      # log opcional
      lg <- pend_log()
      add_logs <- lapply(p_novas$id_pendencia, function(pid) {
        data.frame(
          id_pendencia = pid, data_evento = Sys.time(),
          acao = "criado", autor = "Vigilância",
          detalhe = "Criada automaticamente (reconciliação) a partir do flag: Seguimento da criança",
          stringsAsFactors = FALSE
        )
      }) |> dplyr::bind_rows()
      lg <- dplyr::bind_rows(lg, add_logs)
      pend_log(lg); write_pend_log(lg)
    }
    
    # --- [2] Join (UMA VEZ SÓ) para exibir nome/gsap/ubs/equipe
    pj <- p %>%
      dplyr::mutate(key = norm_key(id_registro)) %>%
      dplyr::left_join(
        dd %>%
          dplyr::mutate(key = norm_key(id_registro)) %>%
          dplyr::select(key, gsap, ubs, equipe, nome_gestante),
        by = "key"
      ) %>%
      dplyr::mutate(
        nome_gestante = dplyr::coalesce(dplyr::na_if(nome_gestante, ""), dplyr::na_if(nome_gestante_snap, ""), ""),
        gsap          = dplyr::coalesce(dplyr::na_if(gsap,          ""), dplyr::na_if(gsap_snap,          ""), ""),
        ubs           = dplyr::coalesce(dplyr::na_if(ubs,           ""), dplyr::na_if(ubs_snap,           ""), ""),
        equipe        = dplyr::coalesce(dplyr::na_if(equipe,        ""), dplyr::na_if(equipe_snap,        ""), "")
      )
    
    # --- [3] FILTROS básicos
    f_flag   <- input$pend_filtro_flag   %||% "Todas"
    f_status <- input$pend_filtro_status %||% "Todos"
    f_prior  <- input$pend_filtro_prioridade  %||% "Todas"
    
    if (!is.null(f_flag) && f_flag != "Todas")   pj <- pj %>% dplyr::filter(tipo_flag == f_flag)
    if (!is.null(f_status) && f_status != "Todos") pj <- pj %>% dplyr::filter(status == f_status)
    if (!is.null(f_prior) && f_prior != "Todas") pj <- pj %>% dplyr::filter(prioridade == f_prior)
    
    # --- [4] Some da lista quando concluído/cancelado 
    if (!is.null(input$pend_f_gsap)   && input$pend_f_gsap   != "Todas") pj <- pj %>% dplyr::filter(norm_str(gsap)   == norm_str(input$pend_f_gsap))
    if (!is.null(input$pend_f_ubs)    && input$pend_f_ubs    != "Todas") pj <- pj %>% dplyr::filter(norm_str(ubs)    == norm_str(input$pend_f_ubs))
    if (!is.null(input$pend_f_equipe) && input$pend_f_equipe != "Todas") pj <- pj %>% dplyr::filter(norm_str(equipe) == norm_str(input$pend_f_equipe))
    pj <- pj %>% dplyr::filter(!status %in% c("Concluído", "Cancelado"))
    
    pj
  })
  
  
  # ===== FILTROS DA TELA  =====
  
  
  output$tbl_pendencias <- DT::renderDT({
    p  <- pendencias()
    dd <- dados()
    
    if (!nrow(p)) {
      return(DT::datatable(
        data.frame(),
        rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE)
      ))
    }
    
    # JOIN pendências com dados (para pegar mãe/criança/ubs/gsap/equipe)
    pj <- p %>%
      dplyr::mutate(key = norm_key(id_registro)) %>%
      dplyr::left_join(
        dd %>%
          dplyr::mutate(key = norm_key(id_registro)) %>%
          dplyr::select(key, nome_gestante, nome_rn, gsap, ubs, equipe),
        by = "key"
      ) %>%
      dplyr::mutate(
        nome_gestante = dplyr::coalesce(dplyr::na_if(nome_gestante, ""), dplyr::na_if(nome_gestante_snap, ""), ""),
        gsap          = dplyr::coalesce(dplyr::na_if(gsap,          ""), dplyr::na_if(gsap_snap,          ""), ""),
        ubs           = dplyr::coalesce(dplyr::na_if(ubs,           ""), dplyr::na_if(ubs_snap,           ""), ""),
        equipe        = dplyr::coalesce(dplyr::na_if(equipe,        ""), dplyr::na_if(equipe_snap,        ""), ""),
        nome_rn       = dplyr::coalesce(dplyr::na_if(nome_rn, ""), "")
      )
    
    # ===== filtros do SEU UI (IDs novos) =====
    f_flag   <- input$pend_filtro_flag       %||% "Todas"
    f_status <- input$pend_filtro_status     %||% "Todos"
    f_prior  <- input$pend_filtro_prioridade %||% "Todas"
    
    if (!is.null(f_flag) && f_flag != "Todas") {
      pj <- pj %>% dplyr::filter(tipo_flag == f_flag)
    }
    if (!is.null(f_status) && f_status != "Todos") {
      pj <- pj %>% dplyr::filter(status == f_status)
    }
    if (!is.null(f_prior) && f_prior != "Todas") {
      pj <- pj %>% dplyr::filter(prioridade == f_prior)
    }
    
    # some da lista quando concluído/cancelado 
    if (!is.null(input$pend_f_gsap)   && input$pend_f_gsap   != "Todas") pj <- pj %>% dplyr::filter(norm_str(gsap)   == norm_str(input$pend_f_gsap))
    if (!is.null(input$pend_f_ubs)    && input$pend_f_ubs    != "Todas") pj <- pj %>% dplyr::filter(norm_str(ubs)    == norm_str(input$pend_f_ubs))
    if (!is.null(input$pend_f_equipe) && input$pend_f_equipe != "Todas") pj <- pj %>% dplyr::filter(norm_str(equipe) == norm_str(input$pend_f_equipe))
    pj <- pj %>% dplyr::filter(!status %in% c("Concluído", "Cancelado"))
    
    # saída final: só as colunas que você pediu
    out <- pj %>%
      dplyr::transmute(
        id_pendencia, id_registro, # ocultos (para editar)
        `Tipo de flag`    = tipo_flag,
        `Nome da mãe`     = nome_gestante,
        `Nome da criança` = nome_rn,
        UBS   = ubs,
        GSAP  = gsap,
        Equipe = equipe,
        Status = status,
        Prioridade = prioridade
      )
    
    DT::datatable(
      out,
      selection = "single",
      rownames = FALSE,
      options = list(
        scrollX = TRUE,
        pageLength = 10,
        columnDefs = list(list(targets = c(0,1), visible = FALSE))
      )
    )
  })
  
  
  pend_proxy <- dataTableProxy("tbl_pendencias")
  
  
  get_pend_selected <- function() {
    sel <- input$tbl_pendencias_rows_selected
    if (!length(sel)) return(NULL)
    row_ui <- pend_table_df()[sel[1], , drop = FALSE]
    if (!nrow(row_ui)) return(NULL)
    p_all <- pendencias()
    idx <- which(p_all$id_pendencia == row_ui$id_pendencia[1])
    if (!length(idx)) return(NULL)
    p_all[idx, , drop = FALSE]
  }
  
  observeEvent(input$pend_btn_status, {
    row <- get_pend_selected()
    if (is.null(row)) { showNotification("Selecione uma pendência.", type="warning"); return() }
    
    showModal(modalDialog(
      title = "Mudar status e prioridade",
      easyClose = TRUE,
      fluidRow(
        column(6,
               selectInput("md_status", "Status",
                           choices = c("A Fazer","Em andamento","Concluído","Cancelado"),
                           selected = row$status[1] %||% "A Fazer")
        ),
        column(6,
               selectInput("md_prior", "Prioridade",
                           choices = c("Baixa","Normal","Alta","Urgente"),
                           selected = row$prioridade[1] %||% "Normal")
        )
      ),
      textInput("md_motivo", "Motivo (opcional)", value = row$motivo_encerramento[1] %||% ""),
      footer = tagList(
        modalButton("Cancelar"),
        actionButton("md_do_status", "Salvar", class = "btn-primary")
      )
    ))
  })
  
  
  observeEvent(input$md_do_status, {
    removeModal()
    
    row <- get_pend_selected()
    if (is.null(row)) return()
    
    p <- pendencias()
    idx <- which(p$id_pendencia == row$id_pendencia[1])
    if (!length(idx)) return()
    
    p$status[idx]       <- input$md_status %||% p$status[idx]
    p$prioridade[idx]   <- input$md_prior  %||% p$prioridade[idx]
    p$atualizado_em[idx] <- Sys.Date()
    
    if (p$status[idx] %in% c("Concluído","Cancelado")) {
      p$motivo_encerramento[idx] <- input$md_motivo %||% ""
      p$data_conclusao[idx]      <- Sys.Date()
    } else {
      p$data_conclusao[idx] <- as.Date(NA)
    }
    
    pendencias(p); write_pend(p)
    
    showNotification("Pendência atualizada.", type="message")
    replaceData(pend_proxy, pend_table_df(), resetPaging = FALSE, rownames = FALSE)
  })
  
  
  
  
  ### ---------------------------------------------------------------
  ### 14.8 — Ficha de notificação -> preenchimento automático
  ### ---------------------------------------------------------------
  # =========================================================
  # FICHA DE NOTIFICAÇÃO -> preenchimento automático do formulário
  #  - ao importar do SIFGENET
  #  - ao abrir um caso para edição (completa só os campos vazios)
  #  - ao digitar o nº da notificação num registro novo (ou pelo botão)
  # =========================================================
  ficha_msg     <- reactiveVal(NULL)
  ultima_chave  <- reactiveVal("")
  
  completar_rec_pela_ficha <- function(rec, avisar = TRUE) {
    ficha <- tryCatch(buscar_ficha(rec$numero_notificacao, rec$ano), error = function(e) NULL)
    if (is.null(ficha)) {
      ficha_msg(if (!vazio1(rec$numero_notificacao)) list(ok = FALSE) else NULL)
      return(rec)
    }
    res <- completar_com_ficha(rec, ficha)
    ficha_msg(list(ok = TRUE, arquivo = attr(ficha, "arquivo"), campos = res$preenchidos))
    ultima_chave(chave_notif(rec$numero_notificacao))
    if (avisar) {
      if (length(res$preenchidos)) {
        showNotification(paste0(length(res$preenchidos), " campo(s) preenchido(s) com a ficha do SINAN."),
                         type = "message")
      }
      for (a in res$avisos) showNotification(a, type = "warning", duration = 10)
    }
    res$rec
  }
  
  buscar_e_preencher_novo <- function() {
    rec <- coletar_registro()
    rec$id_registro <- current_id()     # continua sendo um registro novo
    rec <- coerce_types_to_template(ensure_cols(rec, template_df), template_df)
    rec2 <- completar_rec_pela_ficha(rec)
    if (!identical(rec2, rec)) preencher_form(rec2)
  }
  
  observeEvent(input$buscar_ficha, {
    if (vazio1(input$numero_notificacao)) {
      showNotification("Digite o número da notificação.", type = "warning"); return()
    }
    ultima_chave("")
    buscar_e_preencher_novo()
  })
  
  # automático: registro novo + nº da notificação digitado
  notif_digitada <- debounce(reactive(input$numero_notificacao), 900)
  observeEvent(notif_digitada(), {
    k <- chave_notif(notif_digitada() %||% "")
    if (!nzchar(k) || nchar(k) < 6) { ficha_msg(NULL); return() }
    if (identical(k, ultima_chave())) return()
    if (!identical(current_id(), "")) return()   # edição: a ficha já foi aplicada ao abrir
    ultima_chave(k)
    buscar_e_preencher_novo()
  }, ignoreInit = TRUE)
  
  output$ficha_status <- renderUI({
    m <- ficha_msg()
    if (is.null(m)) return(NULL)
    if (!isTRUE(m$ok)) {
      return(tags$div(class = "aviso aviso-amarelo", icon("circle-question"),
                      " Nenhuma ficha com esse número no SIFGENET (ano do caso e ano corrente)."))
    }
    campos <- unname(ROTULOS_CAMPOS[m$campos]); campos <- campos[!is.na(campos)]
    tags$div(class = "aviso aviso-verde", icon("file-circle-check"),
             " Ficha encontrada em ", tags$b(m$arquivo), ". ",
             if (length(campos)) paste0("Preenchido automaticamente: ", paste(campos, collapse = ", "), ".")
             else "Os campos da ficha já estavam preenchidos.")
  })
  
  ### ---------------------------------------------------------------
  ### 14.9 — Limpar, coletar e salvar o formulário
  ### ---------------------------------------------------------------
  # ---- reset form (ao carregar e após salvar)
  reset_form <- function(session) {
    current_id("")
    ficha_msg(NULL)
    ultima_chave("")
    
    # ano do caso e ano do RN
    updateNumericInput(session, "ano",    value = as.integer(format(Sys.Date(), "%Y")))
    updateNumericInput(session, "ano_rn", value = as.integer(format(Sys.Date(), "%Y")))
    
    # dados básicos
    updateTextInput(session, "numero_notificacao", value = "")         
    updateTextInput(session, "nome_gestante", value = "")
    updateAirDateInput(session, "data_nascimento", value = NULL)
    updateTextInput(session, "cpf_cns", value = "")
    updateSelectInput(session, "ra", choices = c("", RA_OPTS), selected = "")
    updateSelectInput(session, "gsap",   selected = "")
    updateTextInput(session, "endereco", value = "")
    updateTextInput(session, "telefone", value = "")
    updateSelectInput(session, "ubs", choices = c(""), selected = "")
    updateSelectInput(session, "equipe", choices = c(""), selected = "")
    
    # datas da gestação / sífilis
    updateAirDateInput(session, "dum", value = NULL)
    updateCheckboxInput(session, "dum_sem_info", value = FALSE)
    updateAirDateInput(session, "data_1a_consulta", value = NULL)
    updateCheckboxInput(session, "reinf_parto", value = FALSE)
    updateSelectInput(session, "resultado_tr_diagnostico", selected = "")
    updateAirDateInput(session, "data_tr_3tri", value = NULL)
    updateSelectInput(session, "resultado_tr_3tri", selected = "")
    updateSelectInput(session, "classificacao_sifilis", selected = "")
    updateAirDateInput(session, "data_diagnostico", value = NULL)
    updateSelectInput(session, "exame_diagnostico", selected = "")
    updateTextInput(session, "titulo_diagnostico", value = "")
    updateSelectInput(session, "trimestre_diagnostico", selected = "")
    updateAirDateInput(session, "data_primeira_dose", value = NULL)
    updateAirDateInput(session, "data_segunda_dose",  value = NULL)
    updateAirDateInput(session, "data_terceira_dose", value = NULL)
    updateSelectInput(session, "status_tratamento", selected = "")
    updateSelectInput(session, "tratamento_parceiro", selected = "")
    updateNumericInput(session, "consultas_prenatal", value = NA)
    updateAirDateInput(session, "data_parto", value = NULL)
    
    # RN
    updateTextInput(session, "numero_notificacao_rn", value = "")
    updateTextInput(session, "nome_rn", value = "")
    updateTextInput(session, "cpf_cns_rn", value = "")
    updateSelectInput(session, "desfecho_rn", selected = "")
    
    # reinfecção – limpar tudo
    updateCheckboxInput(session, "tem_reinfeccao", value = FALSE)
    updateTextInput(session, "numero_notificacao_reinf", value = "")
    updateAirDateInput(session, "data_primeira_dose_r2", value = NULL)
    updateAirDateInput(session, "data_segunda_dose_r2",  value = NULL)
    updateAirDateInput(session, "data_terceira_dose_r2", value = NULL)
    
    # flags
    updateCheckboxGroupInput(session, "flags", selected = character(0))
    updateTextAreaInput(session, "flags_obs", value = "")
    
    # info de vulnerabilidade
    output$ivt_info <- renderUI(NULL)
    
    # históricos VDRL: volta pro padrão
    vdrl_mae (nova_linha_vdrl())
    vdrl_bebe(nova_linha_vdrl())
    vdrl_rn  (nova_linha_vdrl())
    vdrl_gest(nova_linha_vdrl())
  }
  
  session$onFlushed(function() reset_form(session), once = TRUE)
  
  # coleta dados do form numa linha
  coletar_registro <- function() {
    d_dum <- if (isTRUE(input$dum_sem_info)) as.Date(NA) else as_date_or_na(input$dum)
    dpp <- if (!is.na(d_dum)) d_dum + weeks(40) else as.Date(NA)
    
    rn_hist  <- vdrl_rn_norm()
    beb_hist <- vdrl_bebe_norm()
    
    finalizou_rn <- has_two_NR_acomp(rn_hist)
    
    
    d0_candidates <- c(rn_hist$Data, beb_hist$Data)
    d0 <- if (length(d0_candidates) && any(!is.na(d0_candidates))) {
      min(d0_candidates, na.rm = TRUE)
    } else {
      as.Date(NA)
    }
    
    data.frame(
      id_registro = if (current_id() == "") novo_id() else current_id(),
      ano = suppressWarnings(as.numeric(input$ano)),
      numero_notificacao = input$numero_notificacao,             
      nome_gestante = input$nome_gestante,
      data_nascimento = as_date_or_na(input$data_nascimento),
      cpf_cns = as.character(input$cpf_cns),
      ra     = blank_to_na(trimws(input$ra)),
      endereco = input$endereco,
      telefone = input$telefone,
      gsap   = blank_to_na(trimws(input$gsap)),
      ubs    = blank_to_na(trimws(input$ubs)),
      equipe = blank_to_na(trimws(input$equipe)),
      dum = d_dum,
      dpp = dpp,
      classificacao_sifilis = input$classificacao_sifilis,
      data_diagnostico = as_date_or_na(input$data_diagnostico),
      exame_diagnostico = blank_to_na(input$exame_diagnostico %||% ""),
      titulo_diagnostico = blank_to_na(normalize_vdrl_value(input$titulo_diagnostico %||% "")),
      resultado_tr_diagnostico = blank_to_na(input$resultado_tr_diagnostico %||% ""),
      data_tr_3tri = as_date_or_na(input$data_tr_3tri),
      resultado_tr_3tri = blank_to_na(input$resultado_tr_3tri %||% ""),
      dum_sem_info = isTRUE(input$dum_sem_info),
      data_1a_consulta = as_date_or_na(input$data_1a_consulta),
      reinf_parto = isTRUE(input$reinf_parto),
      trimestre_diagnostico = blank_to_na(input$trimestre_diagnostico %||% ""),
      ig_diagnostico = round(ig_diag(), 1),
      data_primeira_dose = as_date_or_na(input$data_primeira_dose),
      data_segunda_dose  = as_date_or_na(input$data_segunda_dose),
      data_terceira_dose = as_date_or_na(input$data_terceira_dose),
      status_tratamento = status_calc(),
      motivo_tratamento = blank_to_na(if (!is.null(reinf_calc()) && nzchar(reinf_calc()$motivo)) reinf_calc()$motivo else trat_calc()$motivo),
      tratamento_parceiro = input$tratamento_parceiro,
      consultas_prenatal = {
        n <- suppressWarnings(as.numeric(input$consultas_prenatal))
        if (is.na(n)) NA_character_ else as.character(as.integer(n))
      },
      data_parto = as_date_or_na(input$data_parto),
      vdrl_mae_hist  = hist_to_json(vdrl_mae()),
      vdrl_gest_hist = hist_to_json(vdrl_gest()),
      vdrl_bebe_hist = hist_to_json(vdrl_bebe()),
      vdrl_rn_hist   = hist_to_json(vdrl_rn()),
      checklist_flags = if (length(input$flags)) as.character(jsonlite::toJSON(input$flags, auto_unbox = TRUE)) else NA_character_,
      checklist_obs   = if (!is_blank_scalar(input$flags_obs)) as.character(input$flags_obs) else NA_character_,
      numero_notificacao_rn = input$numero_notificacao_rn,   
      ano_rn = suppressWarnings(as.numeric(input$ano_rn)),
      nome_rn = input$nome_rn,
      cpf_cns_rn = input$cpf_cns_rn,
      desfecho_rn = input$desfecho_rn,
      motivo_desfecho = if (input$desfecho_rn %in% DESFECHOS_AUTO &&
                            identical(input$desfecho_rn, desfecho_sug()$desfecho)) desfecho_sug()$motivo else NA_character_,
      data_vdrl_inicial = d0,
      data_vdrl_1mes    = if (!is.na(d0) && !finalizou_rn) d0 %m+% months(1)  else as.Date(NA),
      data_vdrl_3meses  = if (!is.na(d0) && !finalizou_rn) d0 %m+% months(3)  else as.Date(NA),
      data_vdrl_6meses  = if (!is.na(d0) && !finalizou_rn) d0 %m+% months(6)  else as.Date(NA),
      data_vdrl_12meses = if (!is.na(d0) && !finalizou_rn) d0 %m+% months(12) else as.Date(NA),
      data_vdrl_18meses = if (!is.na(d0) && !finalizou_rn) d0 %m+% months(18) else as.Date(NA),
      
      
      
      # =========================
      # >>> CAMPOS NOVOS: REINFECÇÃO <<<
      # =========================
      tem_reinfeccao = isTRUE(input$tem_reinfeccao),
      numero_notificacao_reinf = as.character(input$numero_notificacao_reinf),
      data_primeira_dose_r2 = as_date_or_na(input$data_primeira_dose_r2),
      status_tratamento_r2  = if (isTRUE(input$tem_reinfeccao)) reinf_calc()$status else NA_character_,
      motivo_tratamento_r2  = if (isTRUE(input$tem_reinfeccao)) blank_to_na(reinf_calc()$motivo) else NA_character_,
      
      data_registro = Sys.Date(),
      stringsAsFactors = FALSE
    )
  }
  
  # salvar
  observeEvent(input$salvar_registro, {
    obrig <- list(input$nome_gestante, input$data_nascimento, input$classificacao_sifilis)
    if (any(vapply(obrig, is_blank_scalar, logical(1)))) {
      showNotification("Preencha todos os campos obrigatórios (*)", type = "error"); return()
    }
    
    
    # força atualização antes de salvar
    st_auto <- trat_calc()$status
    updateSelectInput(session, "status_tratamento", selected = st_auto)
    
    
    novo <- coletar_registro()
    df   <- dados()
    df   <- coerce_types_to_template(ensure_cols(df, template_df), template_df)
    
    pos_saved <- NA_integer_
    
    # garante coluna e tipo lógico
    if (!"tem_reinfeccao" %in% names(df))   df$tem_reinfeccao   <- NA
    if (!"tem_reinfeccao" %in% names(novo)) novo$tem_reinfeccao <- NA
    df$tem_reinfeccao   <- norm_logi(df$tem_reinfeccao)
    novo$tem_reinfeccao <- norm_logi(novo$tem_reinfeccao)
    
    # alinhar ao template (MANTER estas duas linhas)
    df   <- coerce_types_to_template(ensure_cols(df,   template_df), template_df)
    novo <- coerce_types_to_template(ensure_cols(novo, template_df), template_df)
    
    
    
    if (current_id() == "") {
      df <- bind_rows(novo, df)
      showNotification("Registro criado.", type = "message")
    } else {
      pos <- which(as.character(df$id_registro) == as.character(current_id()))
      if (length(pos) == 1) {
        df[pos, names(novo)] <- novo[1, names(novo)]
        pos_saved <- pos
        showNotification("Registro atualizado.", type = "message")
      } else {
        df <- bind_rows(novo, df)
        showNotification("Registro não encontrado. Um novo foi criado.", type = "warning")
      }
    }
    
    df <- coerce_types_to_template(ensure_cols(df, template_df), template_df)
    df <- repair_ids(df)
    
    reg_id_final <- if (current_id() == "") {
      as.character(novo$id_registro[1])
    } else if (!is.na(pos_saved)) {
      as.character(df$id_registro[pos_saved])
    } else {
      as.character(novo$id_registro[1])
    }
    
    dados(df)
    salvar_dados(df)
    
    # ==== cria/atualiza pendências a partir dos flags ====
    if (!is.null(input$flags) && length(input$flags) > 0) {
      p_df  <- pendencias()
      p_log <- pend_log()
      caso_now <- dados() %>% dplyr::filter(id_registro == reg_id_final) %>% dplyr::slice(1)
      
      for (fl in input$flags) {
        existe_aberta <- with(p_df, which(id_registro == reg_id_final & tipo_flag == fl & !status %in% c("Concluído","Cancelado")))
        if (length(existe_aberta) == 0) {
          novo_p <- data.frame(
            id_pendencia     = novo_id_pend(),
            id_registro      = reg_id_final,
            tipo_flag        = fl,
            status           = "A Fazer",
            prioridade       = if (fl %in% c("Reiniciar tratamento materno","Falta tratamento do parceiro")) "Alta" else "Normal",
            responsavel_tipo = "",
            responsavel_id   = "",
            canal            = "SEI",
            sla_data         = sla_por_flag(fl),
            criado_em        = Sys.Date(),
            atualizado_em    = Sys.Date(),
            numero_sei       = "",
            enviado_em       = as.Date(NA),
            respondido_em    = as.Date(NA),
            motivo_encerramento = "",
            nota_encerramento   = "",
            data_conclusao      = as.Date(NA),
            nome_gestante_snap = as.character(caso_now$nome_gestante %||% ""),
            gsap_snap          = as.character(caso_now$gsap          %||% ""),
            ubs_snap           = as.character(caso_now$ubs           %||% ""),
            equipe_snap        = as.character(caso_now$equipe        %||% ""),
            stringsAsFactors   = FALSE
          )
          p_df  <- dplyr::bind_rows(novo_p, p_df)
          p_log <- dplyr::bind_rows(p_log, data.frame(
            id_pendencia = novo_p$id_pendencia, data_evento = Sys.time(),
            acao = "criado", autor = "Vigilância",
            detalhe = paste("Criada a partir do flag:", fl),
            stringsAsFactors = FALSE
          ))
        }
      }
      p_df  <- ensure_cols_like(p_df,  pend_template)
      p_log <- ensure_cols_like(p_log, pend_log_template)
      pendencias(p_df);  write_pend(p_df)
      pend_log(p_log);   write_pend_log(p_log)
    }
    
    reset_form(session)
    updateTabItems(session, "tabs", "monitoramento")
  })
  
  ### ---------------------------------------------------------------
  ### 14.10 — Monitoramento: filtros, cards e gráficos
  ### ---------------------------------------------------------------
  # ------- Filtros monitoramento
  observe({
    df <- dados()
    anos <- sort(unique(df$ano[!is.na(df$ano)]), decreasing = TRUE)
    if (!length(anos)) anos <- as.integer(format(Sys.Date(), "%Y"))
    gsaps_df  <- sort(unique(df$gsap[!is.na(df$gsap) & trimws(df$gsap)!=""]))
    gsaps_ref <- if (nrow(ubs_ref)) sort(unique(ubs_ref$GSAP)) else character(0)
    gsaps_all <- sort(unique(c(gsaps_ref, gsaps_df)))
    updateSelectInput(session, "filtro_ano",  choices = c("Todos", anos),   selected = "Todos")
    updateSelectInput(session, "filtro_gsap", choices = c("Todos", gsaps_all), selected = "Todos")
    updateSelectInput(session, "filtro_ubs",    choices = c("Todos"), selected = "Todos")
    updateSelectInput(session, "filtro_equipe", choices = c("Todos"), selected = "Todos")
  })
  observeEvent(input$filtro_gsap, {
    df <- dados()
    if (is.null(input$filtro_gsap) || input$filtro_gsap == "Todos") {
      updateSelectInput(session, "filtro_ubs",    choices = c("Todos"), selected = "Todos")
      updateSelectInput(session, "filtro_equipe", choices = c("Todos"), selected = "Todos")
      return()
    }
    ubs_csv <- df %>% filter(norm_str(gsap) == norm_str(input$filtro_gsap)) %>% pull(ubs) %>%
      unique() %>% { .[!is.na(.) & trimws(.)!=""] } %>% sort()
    ubs_ref_ops <- ubs_ref %>% filter(norm_str(GSAP) == norm_str(input$filtro_gsap)) %>% pull(UBS) %>% unique() %>% sort()
    ubs_all <- sort(unique(c(ubs_ref_ops, ubs_csv)))
    updateSelectInput(session, "filtro_ubs", choices = c("Todos", ubs_all), selected = "Todos")
    updateSelectInput(session, "filtro_equipe", choices = c("Todos"), selected = "Todos")
  })
  
  
  observeEvent(list(input$filtro_gsap, input$filtro_ubs), {
    if (is.null(input$filtro_gsap) || input$filtro_gsap == "Todos" ||
        is.null(input$filtro_ubs)  || input$filtro_ubs  == "Todos") {
      updateSelectInput(session, "filtro_equipe", choices = c("Todos"), selected = "Todos"); return()
    }
    df <- dados()
    eq_csv <- df %>% filter(norm_str(gsap) == norm_str(input$filtro_gsap),
                            norm_str(ubs)  == norm_str(input$filtro_ubs)) %>% pull(equipe) %>%
      unique() %>% { .[!is.na(.) & trimws(.)!=""] } %>% sort()
    eq_ref <- ubs_ref %>% filter(norm_str(GSAP) == norm_str(input$filtro_gsap),
                                 norm_str(UBS)  == norm_str(input$filtro_ubs)) %>%
      pull(Equipe) %>% unique() %>% sort()
    eq_all <- sort(unique(c(eq_ref, eq_csv)))
    updateSelectInput(session, "filtro_equipe", choices = c("Todos", eq_all), selected = "Todos")
  })
  
  
  
  observeEvent(list(pendencias(), dados()), {
    p  <- pendencias(); if (!nrow(p)) return()
    dd <- dados()
    
    falta <- is.na(p$nome_gestante_snap) | is.na(p$gsap_snap) | is.na(p$ubs_snap) | is.na(p$equipe_snap) |
      p$nome_gestante_snap == ""  | p$gsap_snap == ""  | p$ubs_snap == ""  | p$equipe_snap == ""
    if (!any(falta)) return()
    
    pj <- p %>%
      dplyr::mutate(key = norm_key(id_registro)) %>%
      dplyr::left_join(
        dd %>% dplyr::mutate(key = norm_key(id_registro)) %>%
          dplyr::select(key, nome_gestante, gsap, ubs, equipe),
        by = "key"
      )
    
    p$nome_gestante_snap[falta] <- dplyr::coalesce(pj$nome_gestante[falta], p$nome_gestante_snap[falta], "")
    p$gsap_snap[falta]          <- dplyr::coalesce(pj$gsap[falta],          p$gsap_snap[falta],          "")
    p$ubs_snap[falta]           <- dplyr::coalesce(pj$ubs[falta],           p$ubs_snap[falta],           "")
    p$equipe_snap[falta]        <- dplyr::coalesce(pj$equipe[falta],        p$equipe_snap[falta],        "")
    
    pendencias(p); write_pend(p)
  }, ignoreInit = TRUE)
  
  
  output$bx_gestacionais <- renderValueBox({ valueBox(nrow(dados_filtrados()), "Casos Gestacionais", icon = icon("female"), color = "purple") })
  output$bx_congenita     <- renderValueBox({ df <- dados_filtrados(); valueBox(sum(df$desfecho_rn == "Sífilis Congênita", na.rm = TRUE), "Sífilis Congênita", icon = icon("baby"), color = "red") })
  output$bx_crianca_exp   <- renderValueBox({ df <- dados_filtrados(); valueBox(sum(df$desfecho_rn == "Criança exposta", na.rm = TRUE), "Criança exposta à sífilis", icon = icon("child"), color = "green") })
  
  output$grafico_classificacao_materna <- renderPlotly({
    df <- dados_filtrados() %>% mutate(class = if_else(is.na(classificacao_sifilis) | classificacao_sifilis=="", "Sem informação", classificacao_sifilis)) %>% count(class, name="n")
    plot_ly(df, labels = ~class, values = ~n, type = "pie", textinfo = "label+percent") %>% layout(showlegend = TRUE)
  })
  output$grafico_tratamento_materno <- renderPlotly({
    lvls <- c("Não iniciado", "Em andamento", "Tratamento inadequado", "Completo", "Abandonou", "Sem informação")
    df <- dados_filtrados() %>% mutate(st = dplyr::case_when(is.na(status_tratamento) | trimws(status_tratamento) == "" ~ "Sem informação", TRUE ~ status_tratamento),
                                       st = factor(st, levels = lvls)) %>% count(st, name = "n")
    plot_ly(df, x = ~st, y = ~n, type = "bar", marker = list(color = "#0D1F3C")) %>% layout(xaxis = list(title = ""), yaxis = list(title = "N"))
  })
  output$grafico_vdrl_crianca <- renderPlotly({
    df <- dados_filtrados(); if (!"vdrl_rn_hist" %in% names(df)) return(plot_ly() %>% layout(title = "Sem coluna vdrl_rn_hist nos dados"))
    cats <- vapply(df$vdrl_rn_hist, last_vdrl_child_cat, FUN.VALUE = character(1))
    tb <- as.data.frame(table(cats), stringsAsFactors = FALSE); names(tb) <- c("categoria","n")
    plot_ly(tb, labels = ~categoria, values = ~n, type = "pie", textinfo = "label+percent") %>% layout(showlegend = TRUE)
  })
  output$grafico_tratamento_parceiro <- renderPlotly({
    df <- dados_filtrados() %>% mutate(tp = if_else(is.na(tratamento_parceiro) | tratamento_parceiro=="", "Sem informação", tratamento_parceiro)) %>% count(tp, name="n")
    plot_ly(df, x = ~tp, y = ~n, type = "bar", marker = list(color = "#0D1F3C")) %>% layout(xaxis = list(title = ""), yaxis = list(title = "N"))
  })
  
  
  # ===== Parâmetro para "recente" no VDRL materno (em dias)
  VDRL_RECENT_DAYS <- 40
  
  # Helper: último VDRL da gestante (data)
  last_vdrl_gest_date <- function(js) {
    h <- json_to_hist(js)
    if (is.null(h) || !"Data" %in% names(h)) return(as.Date(NA))
    d <- as_date_or_na(h$Data)
    if (length(d) == 0 || all(is.na(d))) return(as.Date(NA))
    max(d, na.rm = TRUE)
  }
  
  # --- Gráfico 1: Tratamento materno — ≥30 dias antes do parto vs no diagnóstico
  output$grafico_tratamento_timing <- renderPlotly({
    df <- dados_filtrados()
    if (!nrow(df)) return(plot_ly() %>% layout(title = "Sem dados"))
    
    df2 <- df %>%
      mutate(
        dias_antes_parto = as.integer(as_date_or_na(data_parto) - as_date_or_na(data_primeira_dose)),
        trat_30_antes    = !is.na(data_parto) & !is.na(data_primeira_dose) & dias_antes_parto >= 30,
        trat_no_diag     = !is.na(data_diagnostico) & !is.na(data_primeira_dose) &
          as_date_or_na(data_primeira_dose) == as_date_or_na(data_diagnostico)
      )
    
    resumo <- tibble::tibble(
      categoria = c("≥30 dias antes do parto", "No dia do diagnóstico"),
      n = c(sum(df2$trat_30_antes, na.rm = TRUE),
            sum(df2$trat_no_diag,  na.rm = TRUE))
    )
    
    plot_ly(resumo, x = ~categoria, y = ~n, type = "bar", marker = list(color = "#0D1F3C")) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "N"))
  })
  
  # --- Gráfico 2: VDRL materno — quem está realizando (últimos VDRL em até VDRL_RECENT_DAYS)
  output$grafico_vdrl_gestante_andamento <- renderPlotly({
    df <- dados_filtrados()
    if (!nrow(df)) return(plot_ly() %>% layout(title = "Sem dados"))
    
    # garante colunas
    for (nm in c("vdrl_gest_hist")) if (!nm %in% names(df)) df[[nm]] <- NA
    
    hoje <- Sys.Date()
    ultimas <- vapply(df$vdrl_gest_hist, last_vdrl_gest_date, FUN.VALUE = as.Date(NA))
    
    df2 <- df %>%
      mutate(
        ultimo_vdrl_gest = ultimas,
        realizando = !is.na(ultimo_vdrl_gest) & (hoje - ultimo_vdrl_gest) <= VDRL_RECENT_DAYS
      )
    
    resumo <- tibble::tibble(
      status = c("Realizando (≤ 60 dias)", "Sem registro recente"),
      n = c(sum(df2$realizando, na.rm = TRUE),
            sum(!df2$realizando, na.rm = TRUE))
    )
    
    plot_ly(resumo, x = ~status, y = ~n, type = "bar", marker = list(color = "#0D1F3C")) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "N"))
  })  
  
  ### ---------------------------------------------------------------
  ### 14.11 — Lista de casos, edição e exclusão
  ### ---------------------------------------------------------------
  output$tabela_casos <- renderDT({
    df <- dados_filtrados() %>% mutate(
      id_registro = as.character(id_registro),
      Observacoes = mapply(flags_to_text, checklist_flags, checklist_obs, SIMPLIFY = TRUE, USE.NAMES = FALSE)
    ) %>%
      mutate(`Situação hoje` = situacao_gestacao(.), `Reinfecção` = reinfeccao_txt(.)) %>%
      transmute(id_registro, ano, numero_notificacao, nome_gestante, `Situação hoje`,
                `Área` = ifelse(eh_fora_area(ra), "FORA DE ÁREA", show_or_blank(ra)),
                gsap = show_or_blank(gsap), ubs = show_or_blank(ubs), equipe = show_or_blank(equipe),
                classificacao_sifilis, data_diagnostico,
                exame = show_or_blank(exame_diagnostico), trimestre = show_or_blank(trimestre_diagnostico),
                consultas_pn = show_or_blank(consultas_prenatal),
                status_tratamento, motivo = show_or_blank(motivo_tratamento), desfecho_rn, `Reinfecção`, Observacoes)
    datatable(df, selection = "single", options = list(scrollX = TRUE, pageLength = 10)) %>%
      formatStyle("Área", color = styleEqual("FORA DE ÁREA", "#BF0413"),
                  fontWeight = styleEqual("FORA DE ÁREA", "bold"))
  })
  proxy_tabela <- dataTableProxy("tabela_casos")
  
  preencher_form <- function(rec) {
    current_id(as.character(rec$id_registro))
    updateNumericInput(session, "ano",    value = ifelse(is.na(rec$ano),    as.integer(format(Sys.Date(), "%Y")), rec$ano))
    updateNumericInput(session, "ano_rn", value = ifelse(is.na(rec$ano_rn), as.integer(format(Sys.Date(), "%Y")), rec$ano_rn))
    updateTextInput(session, "numero_notificacao",    value = rec$numero_notificacao)
    updateTextInput(session, "numero_notificacao_rn", value = rec$numero_notificacao_rn)
    
    gsaps_ref <- sort(unique(ubs_ref$GSAP))
    gsaps_all <- sort(unique(c(gsaps_ref, rec$gsap)))
    updateSelectInput(session, "gsap", choices = c("", gsaps_all), selected = rec$gsap)
    
    ops_ubs <- ubs_ref |>
      dplyr::filter(norm_key(GSAP) == norm_key(rec$gsap)) |>
      dplyr::pull(UBS) |> unique() |> sort()
    if (!is.na(rec$ubs) && nzchar(rec$ubs) &&
        !any(norm_key(ops_ubs) == norm_key(rec$ubs))) {
      ops_ubs <- sort(c(ops_ubs, rec$ubs))
    }
    updateSelectInput(session, "ubs", choices = c("", ops_ubs), selected = rec$ubs)
    
    ops_eqp <- ubs_ref |>
      dplyr::filter(norm_key(GSAP) == norm_key(rec$gsap),
                    norm_key(UBS)  == norm_key(rec$ubs)) |>
      dplyr::pull(Equipe) |> unique() |> sort()
    if (!is.na(rec$equipe) && nzchar(rec$equipe) &&
        !any(norm_key(ops_eqp) == norm_key(rec$equipe))) {
      ops_eqp <- sort(c(ops_eqp, rec$equipe))
    }
    updateSelectInput(session, "equipe", choices = c("", ops_eqp), selected = rec$equipe)
    
    linha <- ubs_ref |> filter(GSAP == rec$gsap, UBS == rec$ubs, Equipe == rec$equipe) |> slice(1)
    ivt <- if (nrow(linha)) linha$IVS else NA_character_
    output$ivt_info <- renderUI({
      if (is.na(ivt) || ivt == "") return(NULL)
      infoBox("IVS (vulnerabilidade social)", ivt, icon = icon("exclamation-triangle"), color = cor_ivs(ivt), fill = TRUE)
    })
    updateTextInput(session, "nome_gestante",      value = rec$nome_gestante)
    updateAirDateInput(session, "data_nascimento", value = rec$data_nascimento)
    updateTextInput(session, "cpf_cns",            value = rec$cpf_cns)
    updateSelectInput(session, "ra", choices = c("", RA_OPTS), selected = rec$ra)
    updateTextInput(session, "endereco", value = rec$endereco)
    updateTextInput(session, "telefone", value = rec$telefone)
    updateAirDateInput(session, "dum",                value = rec$dum)
    updateSelectInput(session, "classificacao_sifilis", selected = rec$classificacao_sifilis)
    updateAirDateInput(session, "data_diagnostico",   value = rec$data_diagnostico)
    updateSelectInput(session, "exame_diagnostico",   selected = na_to_empty(rec$exame_diagnostico))
    updateTextInput(session, "titulo_diagnostico",    value = na_to_empty(rec$titulo_diagnostico))
    updateSelectInput(session, "resultado_tr_diagnostico", selected = na_to_empty(rec$resultado_tr_diagnostico))
    updateAirDateInput(session, "data_tr_3tri",       value = rec$data_tr_3tri)
    updateSelectInput(session, "resultado_tr_3tri",   selected = na_to_empty(rec$resultado_tr_3tri))
    updateCheckboxInput(session, "dum_sem_info",      value = isTRUE(norm_logi(rec$dum_sem_info)))
    updateAirDateInput(session, "data_1a_consulta",   value = rec$data_1a_consulta)
    updateCheckboxInput(session, "reinf_parto",       value = isTRUE(norm_logi(rec$reinf_parto)))
    updateSelectInput(session, "trimestre_diagnostico", selected = na_to_empty(rec$trimestre_diagnostico))
    updateAirDateInput(session, "data_primeira_dose", value = rec$data_primeira_dose)
    updateAirDateInput(session, "data_segunda_dose",  value = rec$data_segunda_dose)
    updateAirDateInput(session, "data_terceira_dose", value = rec$data_terceira_dose)
    updateSelectInput(session, "status_tratamento",   selected = rec$status_tratamento)
    updateSelectInput(session, "tratamento_parceiro", selected = rec$tratamento_parceiro)
    updateNumericInput(session, "consultas_prenatal", value = n_consultas(rec$consultas_prenatal))
    if (identical(toupper(trimws(as.character(rec$consultas_prenatal))), "1-5") ||
        identical(trimws(as.character(rec$consultas_prenatal)), "6 ou mais")) {
      showNotification(paste0("Este registro tinha consultas como faixa (", rec$consultas_prenatal,
                              "). Informe o número exato."), type = "warning", duration = 8)
    }
    updateAirDateInput(session, "data_parto",         value = rec$data_parto)
    updateTextInput(session, "nome_rn",               value = rec$nome_rn)
    updateTextInput(session, "cpf_cns_rn",            value = rec$cpf_cns_rn)
    updateSelectInput(session, "desfecho_rn",         selected = rec$desfecho_rn)
    updateCheckboxGroupInput(session, "flags", choices = FLAGS, selected = parse_flags(rec$checklist_flags))
    updateTextAreaInput(session, "flags_obs", value = ifelse(is_blank_scalar(rec$checklist_obs), "", rec$checklist_obs))
    vdrl_mae (json_to_hist(rec$vdrl_mae_hist))
    vdrl_bebe(json_to_hist(rec$vdrl_bebe_hist))
    vdrl_rn  (json_to_hist(rec$vdrl_rn_hist))
    vdrl_gest(json_to_hist(rec$vdrl_gest_hist))
    updateCheckboxInput(session, "tem_reinfeccao", value = isTRUE(rec$tem_reinfeccao))
    updateTextInput(session, "numero_notificacao_reinf",
                    value = rec$numero_notificacao_reinf %||% "")
    updateAirDateInput(session, "data_primeira_dose_r2",
                       value = rec$data_primeira_dose_r2)
  }
  
  observeEvent(input$editar_selecionado, {
    sel <- input$tabela_casos_rows_selected
    if (!length(sel)) { showNotification("Selecione um registro na tabela.", type = "warning"); return() }
    df_f  <- dados_filtrados(); linha <- df_f[sel[1], , drop = FALSE]
    base_df <- dados(); idx <- which(as.character(base_df$id_registro) == as.character(linha$id_registro))
    if (length(idx) != 1) { showNotification("Registro não encontrado.", type = "error"); return() }
    rec <- base_df[idx, , drop = FALSE]
    rec <- completar_rec_pela_ficha(rec)
    preencher_form(rec)
    updateTabItems(session, "tabs", "registro")
  })
  
  observeEvent(input$excluir_selecionado, {
    sel <- input$tabela_casos_rows_selected
    if (!length(sel)) { showNotification("Selecione um registro na tabela.", type = "warning"); return() }
    df_f <- dados_filtrados(); row  <- df_f[sel[1], , drop = FALSE]
    session$userData$to_delete_id <- row$id_registro
    showModal(modalDialog(
      title = "Confirmar exclusão", size  = "m", easyClose = TRUE,
      footer = tagList(modalButton("Cancelar"), actionButton("confirmar_excluir", "Excluir", class = "btn-danger")),
      tags$p("Você está prestes a excluir o registro de ", tags$b(row$nome_gestante), " (ID: ", tags$code(row$id_registro), ")."),
      tags$p("Essa ação não pode ser desfeita.")
    ))
  })
  observeEvent(input$confirmar_excluir, {
    removeModal()
    id <- session$userData$to_delete_id; if (is.null(id) || identical(id, "")) return(invisible(NULL))
    df  <- dados(); idx <- which(as.character(df$id_registro) == as.character(id))
    if (length(idx) == 1) {
      df <- df[-idx, , drop = FALSE]; df <- coerce_types_to_template(ensure_cols(df, template_df), template_df)
      dados(df); salvar_dados(df)
      if (identical(current_id(), id)) reset_form(session)
      try(DT::selectRows(proxy_tabela, NULL), silent = TRUE)
      showNotification("Registro excluído.", type = "message")
    } else showNotification("Registro não encontrado. Nada foi excluído.", type = "error")
  })
  
  ### ---------------------------------------------------------------
  ### 14.12 — Alertas e lembretes
  ### ---------------------------------------------------------------
  # -------- Alertas (ficam na tela até o registro ser preenchido; filtro por GSAP/UBS/equipe)
  observe({
    df <- dados()
    gs <- sort(unique(c(ubs_ref$GSAP, df$gsap[!is.na(df$gsap) & trimws(df$gsap) != ""])))
    if (isTRUE(session$userData$somente_leitura)) gs <- session$userData$gsaps   # perfil GSAP: só a própria
    updateSelectInput(session, "al_gsap", choices = c("Todas", gs), selected = "Todas")
  })
  observeEvent(input$al_gsap, {
    df <- dados()
    u <- if (identical(input$al_gsap, "Todas")) character(0) else
      sort(unique(c(ubs_ref$UBS[norm_str(ubs_ref$GSAP) == norm_str(input$al_gsap)],
                    df$ubs[norm_str(df$gsap) %in% norm_str(input$al_gsap)])))
    updateSelectInput(session, "al_ubs", choices = c("Todas", u[!is.na(u) & u != ""]), selected = "Todas")
  })
  observeEvent(list(input$al_gsap, input$al_ubs), {
    df <- dados()
    e <- if (identical(input$al_ubs, "Todas") || is.null(input$al_ubs)) character(0) else
      sort(unique(c(ubs_ref$Equipe[norm_str(ubs_ref$UBS) == norm_str(input$al_ubs)],
                    df$equipe[norm_str(df$ubs) %in% norm_str(input$al_ubs)])))
    updateSelectInput(session, "al_equipe", choices = c("Todas", e[!is.na(e) & e != ""]), selected = "Todas")
  })
  
  base_alertas <- reactive({
    df <- dados()
    if (!nrow(df)) return(df)
    if (!is.null(input$al_gsap)   && input$al_gsap   != "Todas") df <- df[norm_str(df$gsap)   %in% norm_str(input$al_gsap), , drop = FALSE]
    if (!is.null(input$al_ubs)    && input$al_ubs    != "Todas") df <- df[norm_str(df$ubs)    %in% norm_str(input$al_ubs), , drop = FALSE]
    if (!is.null(input$al_equipe) && input$al_equipe != "Todas") df <- df[norm_str(df$equipe) %in% norm_str(input$al_equipe), , drop = FALSE]
    df
  })
  
  # monta a tabela de um alerta: 'prazo' = data prevista; dias < 0 = atrasado
  tabela_alerta <- function(df, prazo, oque, extra = NULL, janela = 14) {
    if (!nrow(df)) return(NULL)
    hoje <- Sys.Date()
    prazo <- as_date_or_na(prazo)
    keep <- !is.na(prazo) & as.numeric(prazo - hoje) <= janela
    if (!any(keep)) return(NULL)
    d <- df[keep, , drop = FALSE]; pz <- prazo[keep]; dias <- as.integer(pz - hoje)
    out <- data.frame(
      GSAP = show_or_blank(d$gsap), UBS = show_or_blank(d$ubs), Equipe = show_or_blank(d$equipe),
      `Notificação` = show_or_blank(d$numero_notificacao), Gestante = show_or_blank(d$nome_gestante),
      `O que fazer` = if (length(oque) == 1) rep(oque, nrow(d)) else oque[keep],
      Prazo = format(pz, "%d/%m/%Y"),
      `Situação` = ifelse(dias < 0, paste0("ATRASADO há ", -dias, " dia(s)"),
                          ifelse(dias == 0, "Vence hoje", paste0("Vence em ", dias, " dia(s)"))),
      dias = dias, check.names = FALSE, stringsAsFactors = FALSE
    )
    if (!is.null(extra)) out <- cbind(out[, 1:5], extra[keep, , drop = FALSE], out[, 6:9])
    if (identical(input$al_situacao, "Somente atrasados")) out <- out[out$dias < 0, , drop = FALSE]
    out[order(out$dias), , drop = FALSE]
  }
  
  dt_alerta <- function(tb, vazio = "Nenhum alerta para os filtros selecionados.") {
    if (is.null(tb) || !nrow(tb)) return(datatable(data.frame(Mensagem = vazio), rownames = FALSE, options = list(dom = "t")))
    datatable(tb, rownames = FALSE, filter = "top", extensions = "Buttons",
              options = list(dom = "Bfrtip", buttons = c("copy", "excel"), pageLength = 10, scrollX = TRUE,
                             columnDefs = list(list(visible = FALSE, targets = which(names(tb) == "dias") - 1)))) %>%
      formatStyle("Situação", target = "row",
                  backgroundColor = styleInterval(c(-0.5, 7), c("#FDECEC", "#FFF7E0", "white")), valueColumns = "dias") %>%
      formatStyle("Situação", color = styleInterval(-0.5, c("#BF0413", "#111111")), valueColumns = "dias", fontWeight = "bold")
  }
  
  sem_parto <- function(df) is.na(as_date_or_na(df$data_parto))
  
  # 1) Doses: próxima dose pendente (3 doses) ou tratamento não iniciado
  alerta_doses <- reactive({
    df <- base_alertas(); if (!nrow(df)) return(NULL)
    df <- df[sem_parto(df), , drop = FALSE]; if (!nrow(df)) return(NULL)
    d1 <- as_date_or_na(df$data_primeira_dose); d2 <- as_date_or_na(df$data_segunda_dose); d3 <- as_date_or_na(df$data_terceira_dose)
    diag <- as_date_or_na(df$data_diagnostico)
    tres <- esquema_3_doses(df$classificacao_sifilis)
    prazo <- rep(as.Date(NA), nrow(df)); oque <- rep("", nrow(df))
    nao_iniciou <- is.na(d1) & !is.na(diag)
    prazo[nao_iniciou] <- diag[nao_iniciou]; oque[nao_iniciou] <- "Iniciar penicilina benzatina (tratamento não iniciado)"
    p2 <- tres & !is.na(d1) & is.na(d2)
    prazo[p2] <- d1[p2] + 7; oque[p2] <- "Aplicar 2ª dose (entre o 7º e o 9º dia)"
    p3 <- tres & !is.na(d2) & is.na(d3)
    prazo[p3] <- d2[p3] + 7; oque[p3] <- "Aplicar 3ª dose (entre o 7º e o 9º dia)"
    vencido9 <- (p2 & Sys.Date() > d1 + 9) | (p3 & Sys.Date() > d2 + 9)
    oque[vencido9] <- paste(oque[vencido9], "— passou de 9 dias: REINICIAR o esquema")
    tabela_alerta(df, prazo, oque, janela = 7)
  })
  
  # 2) Parto: DPP próxima ou já passada sem data de parto/aborto registrada
  alerta_parto <- reactive({
    df <- base_alertas(); if (!nrow(df)) return(NULL)
    df <- df[sem_parto(df), , drop = FALSE]
    tabela_alerta(df, df$dpp, "Registrar parto/aborto e desfecho do RN; garantir VDRL da mãe e do RN no parto")
  })
  
  # 3) TR no 3º trimestre (32 semanas pela DUM) — some quando o 2º TR for registrado
  alerta_tr3 <- reactive({
    df <- base_alertas(); if (!nrow(df)) return(NULL)
    dum <- as_date_or_na(df$dum)
    # continua aparecendo depois do parto; só sai quando o 2º TR for registrado
    df <- df[is.na(as_date_or_na(df$data_tr_3tri)) & !is.na(dum) &
               !df$trimestre_diagnostico %in% c("3º trimestre", "No parto", "No aborto"), , drop = FALSE]
    if (!nrow(df)) return(NULL)
    hoje  <- Sys.Date()
    dum   <- as_date_or_na(df$dum)
    parto <- as_date_or_na(df$data_parto)
    teve_parto <- !is.na(parto)
    prazo <- dum + 224                                   # 32 semanas
    # depois do parto a contagem congela: os dias passam a ser contados só até a data do parto
    prazo_aj <- prazo
    prazo_aj[teve_parto] <- prazo[teve_parto] + (hoje - parto[teve_parto])
    ig <- round(as.numeric(hoje - dum) / 7, 1)
    ig[teve_parto] <- NA
    oque <- ifelse(teve_parto,
                   "TR não realizado até o parto (contagem encerrada)",
                   "Fazer TR de sífilis entre 28 e 32 semanas (detectar reinfecção/infecção tardia)")
    extra <- data.frame(`IG hoje (sem)` = ig, `28 semanas` = format(dum + 196, "%d/%m/%Y"),
                        Parto = ifelse(teve_parto, format(parto, "%d/%m/%Y"), ""), check.names = FALSE)
    tabela_alerta(df, prazo_aj, oque, extra = extra, janela = 28)
  })
  # 4) VDRL mensal da gestante (até o parto) — atrasados continuam aparecendo
  alerta_vdrl_gest <- reactive({
    df <- base_alertas(); if (!nrow(df)) return(NULL)
    prox <- as.Date(unname(mapply(function(js, d_diag, d_parto) {
      out <- try(next_vdrl_gestante_due(json_to_hist(js), as_date_or_na(d_diag), as_date_or_na(d_parto)), silent = TRUE)
      if (inherits(out, "try-error") || !length(out)) NA_real_ else as.numeric(as_date_or_na(out))
    }, df$vdrl_gest_hist, df$data_diagnostico, df$data_parto)), origin = "1970-01-01")
    ult <- as.Date(unname(vapply(as.character(df$vdrl_gest_hist), ultima_data_hist, as.Date(NA))), origin = "1970-01-01")
    extra <- data.frame(`Último VDRL` = ifelse(is.na(ult), "nenhum", format(ult, "%d/%m/%Y")), check.names = FALSE)
    tabela_alerta(df, prox, "Coletar VDRL mensal (mesmo método do diagnóstico)", extra = extra)
  })
  
  # 5) Seguimento do RN: 1, 3, 6, 12 e 18 meses — some só com o registro ou com 2 NR consecutivos
  alerta_vdrl_rn <- reactive({
    df <- base_alertas(); if (!nrow(df)) return(NULL)
    df <- df[!df$desfecho_rn %in% c("Natimorto", "Aborto"), , drop = FALSE]
    if (!nrow(df)) return(NULL)
    marcos <- c(1, 3, 6, 12, 18)
    res <- lapply(seq_len(nrow(df)), function(i) {
      h <- json_to_hist(df$vdrl_rn_hist[i])
      h$Data <- as_date_or_na(h$Data); h$Valor <- normalize_vdrl_value(h$Valor)
      acomp <- h[!is.na(h$Data) & h$Valor != "" & !grepl("parto", h$Observacao %||% "", ignore.case = TRUE), , drop = FALSE]
      acomp <- acomp[order(acomp$Data), , drop = FALSE]
      if (nrow(acomp) >= 2 && all(tail(acomp$Valor, 2) == "NR")) return(NULL)      # seguimento encerrado
      d0 <- as_date_or_na(df$data_vdrl_inicial[i])
      if (is.na(d0)) d0 <- as_date_or_na(df$data_parto[i])
      if (is.na(d0)) return(NULL)
      feitos <- nrow(acomp)
      if (feitos >= length(marcos)) return(NULL)
      m <- marcos[feitos + 1]
      list(prazo = d0 %m+% months(m), oque = paste0("VDRL do RN — ", m, " mês(es) de vida"))
    })
    ok <- !vapply(res, is.null, logical(1))
    if (!any(ok)) return(NULL)
    df <- df[ok, , drop = FALSE]; res <- res[ok]
    extra <- data.frame(RN = show_or_blank(df$nome_rn), check.names = FALSE)
    tabela_alerta(df, as.Date(vapply(res, function(r) as.numeric(r$prazo), numeric(1)), origin = "1970-01-01"),
                  vapply(res, `[[`, character(1), "oque"), extra = extra)
  })
  
  # 6) Parceria sem tratamento — fica até marcar "Sim"
  alerta_parceiro <- reactive({
    df <- base_alertas(); if (!nrow(df)) return(NULL)
    tp <- ifelse(is.na(df$tratamento_parceiro) | trimws(df$tratamento_parceiro) == "", "Sem informação", df$tratamento_parceiro)
    df <- df[tp %in% c("Não", "Sem informação"), , drop = FALSE]
    if (!nrow(df)) return(NULL)
    tp <- ifelse(is.na(df$tratamento_parceiro) | trimws(df$tratamento_parceiro) == "", "Sem informação", df$tratamento_parceiro)
    extra <- data.frame(`Parceria` = tp, check.names = FALSE)
    ref <- dplyr::coalesce(as_date_or_na(df$data_diagnostico), as_date_or_na(df$data_registro), Sys.Date())
    tabela_alerta(df, ref + 7,
                  "Testar e tratar a parceria (pré-natal do parceiro) e registrar no e-SUS PEC", extra = extra, janela = 9999)
  })
  
  output$alertas_tratamento    <- renderDT(dt_alerta(alerta_doses()))
  output$alertas_parto         <- renderDT(dt_alerta(alerta_parto()))
  output$alertas_tr3           <- renderDT(dt_alerta(alerta_tr3()))
  output$alertas_vdrl_gestante <- renderDT(dt_alerta(alerta_vdrl_gest()))
  output$alertas_vdrl          <- renderDT(dt_alerta(alerta_vdrl_rn()))
  output$alertas_parceiros     <- renderDT(dt_alerta(alerta_parceiro()))
  
  output$al_resumo <- renderUI({
    conta_al <- function(x) if (is.null(x)) c(0, 0) else c(nrow(x), sum(x$dias < 0))
    v <- rbind(Doses = conta_al(alerta_doses()), Parto = conta_al(alerta_parto()), `TR 3º tri` = conta_al(alerta_tr3()),
               `VDRL gestante` = conta_al(alerta_vdrl_gest()), `VDRL RN` = conta_al(alerta_vdrl_rn()),
               Parceria = conta_al(alerta_parceiro()))
    fluidRow(lapply(rownames(v), function(nm) column(2, tags$div(class = "small-box", style = "padding:8px;",
                                                                 tags$p(nm, style = "margin:0;"), tags$h3(v[nm, 1], style = "margin:2px 0; font-size:24px;"),
                                                                 tags$div(style = "font-size:12px; color:#BF0413; font-weight:600;", paste0(v[nm, 2], " atrasado(s)"))))))
  })
  
  pend_filtrada_al <- reactive({
    p <- pendencias()
    if (!nrow(p)) return(p)
    if (!is.null(input$al_gsap)   && input$al_gsap   != "Todas") p <- p[norm_str(p$gsap_snap)   %in% norm_str(input$al_gsap), , drop = FALSE]
    if (!is.null(input$al_ubs)    && input$al_ubs    != "Todas") p <- p[norm_str(p$ubs_snap)    %in% norm_str(input$al_ubs), , drop = FALSE]
    if (!is.null(input$al_equipe) && input$al_equipe != "Todas") p <- p[norm_str(p$equipe_snap) %in% norm_str(input$al_equipe), , drop = FALSE]
    p
  })
  
  output$alertas_pend_semana <- renderDT({
    p <- pend_filtrada_al()
    if (!nrow(p)) return(dt_alerta(NULL))
    hoje <- Sys.Date()
    df <- p %>%
      dplyr::filter(!status %in% c("Concluído","Cancelado"), !is.na(sla_data), sla_data >= hoje, sla_data <= hoje + 7) %>%
      dplyr::transmute(GSAP = dplyr::coalesce(gsap_snap, ""), UBS = dplyr::coalesce(ubs_snap, ""), Equipe = dplyr::coalesce(equipe_snap, ""),
                       Nome = dplyr::coalesce(nome_gestante_snap, ""), Pendência = tipo_flag,
                       Status = status, Prioridade = prioridade, `Prazo` = format(sla_data, "%d/%m/%Y"),
                       `Dias` = as.integer(sla_data - hoje)) %>%
      dplyr::arrange(`Dias`, Prioridade)
    datatable(df, rownames = FALSE, filter = "top", options = list(pageLength = 8, scrollX = TRUE))
  })
  
  output$alertas_pend_atrasadas <- renderDT({
    p <- pend_filtrada_al()
    if (!nrow(p)) return(dt_alerta(NULL))
    hoje <- Sys.Date()
    df <- p %>%
      dplyr::filter(!status %in% c("Concluído","Cancelado"), !is.na(sla_data), sla_data < hoje) %>%
      dplyr::transmute(GSAP = dplyr::coalesce(gsap_snap, ""), UBS = dplyr::coalesce(ubs_snap, ""), Equipe = dplyr::coalesce(equipe_snap, ""),
                       Nome = dplyr::coalesce(nome_gestante_snap, ""), Pendência = tipo_flag,
                       Status = status, Prioridade = prioridade, `Atraso (dias)` = as.integer(hoje - sla_data)) %>%
      dplyr::arrange(dplyr::desc(`Atraso (dias)`), Prioridade)
    datatable(df, rownames = FALSE, filter = "top", options = list(pageLength = 8, scrollX = TRUE))
  })
  
  # --------- AÇÕES: Pendências
  
  
  
  observeEvent(input$md_status, {
    st <- input$md_status %||% ""
    if (st %in% c("Concluído")) {
      updateSelectInput(session, "md_motivo", choices = c("", MOTIVOS_CONCL), selected = "")
    } else if (st %in% c("Cancelado")) {
      updateSelectInput(session, "md_motivo", choices = c("", MOTIVOS_CANC), selected = "")
    } else {
      updateSelectInput(session, "md_motivo", choices = c("", "Em andamento", "Aguardando retorno", "Sem contato", "Outro"), selected = "")
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$md_do_status, {
    removeModal()
    row <- get_pend_selected(); if (is.null(row)) return()
    
    p <- pendencias()
    idx <- which(p$id_pendencia == row$id_pendencia[1])
    if (length(idx) != 1) return()
    
    p$status[idx] <- input$md_status %||% p$status[idx]
    p$motivo_encerramento[idx] <- input$md_motivo %||% ""
    p$nota_encerramento[idx]   <- input$md_obs_status %||% ""
    p$atualizado_em[idx] <- Sys.Date()
    
    if (p$status[idx] %in% c("Concluído","Cancelado")) {
      p$data_conclusao[idx] <- Sys.Date()
    }
    
    pendencias(p); write_pend(p)
    
    # log mínimo (opcional)
    lg <- pend_log()
    lg <- dplyr::bind_rows(lg, data.frame(
      id_pendencia = p$id_pendencia[idx], data_evento = Sys.time(),
      acao = "status", autor = "Vigilância",
      detalhe = paste("Status:", p$status[idx], "| Motivo:", p$motivo_encerramento[idx],
                      "| Obs:", p$nota_encerramento[idx]),
      stringsAsFactors = FALSE
    ))
    pend_log(lg); write_pend_log(lg)
    
    replaceData(pend_proxy, pend_table_df(), resetPaging = FALSE, rownames = FALSE)
    showNotification("Status atualizado.", type="message")
  })
  
  
  
  
  # ---- ENVIADO
  observeEvent(input$pend_btn_enviado, {
    row <- get_pend_selected()
    if (is.null(row)) { showNotification("Selecione uma pendência.", type="warning"); return() }
    showModal(modalDialog(
      title = "Marcar envio", easyClose = TRUE,
      fluidRow(
        column(6, dateInput("log_env_dt", "Data do envio", value = Sys.Date(), format = "yyyy-mm-dd")),
        column(6, selectInput("log_env_canal", "Canal", choices = c("SEI","E-mail","Telefone","Visita","Outro"),
                              selected = row$canal[1] %||% "SEI"))
      ),
      textAreaInput("log_env_obs", "Observação (opcional)", rows = 3, placeholder = "Protocolo SEI, destinatário, etc."),
      footer = tagList(modalButton("Cancelar"), actionButton("do_log_env", "Salvar", class = "btn-primary"))
    ))
  })
  observeEvent(input$do_log_env, {
    removeModal()
    row <- get_pend_selected(); if (is.null(row)) return()
    lg <- pend_log()
    lg <- dplyr::bind_rows(lg, data.frame(
      id_pendencia = row$id_pendencia[1],
      data_evento  = as.POSIXct(input$log_env_dt),
      acao         = "enviado",
      autor        = "Vigilância",
      detalhe      = paste("Canal:", input$log_env_canal %||% "", "| Obs:", input$log_env_obs %||% ""),
      stringsAsFactors = FALSE
    ))
    pend_log(lg); write_pend_log(lg)
    showNotification("Envio registrado.", type="message")
    replaceData(pend_proxy, pend_table_df(), resetPaging = FALSE, rownames = FALSE)
    
  })
  
  # ---- RESPOSTA
  observeEvent(input$pend_btn_resposta, {
    row <- get_pend_selected()
    if (is.null(row)) { showNotification("Selecione uma pendência.", type="warning"); return() }
    showModal(modalDialog(
      title = "Marcar resposta", easyClose = TRUE,
      fluidRow(
        column(6, dateInput("log_resp_dt", "Data da resposta", value = Sys.Date(), format = "yyyy-mm-dd")),
        column(6, selectInput("log_resp_canal", "Canal", choices = c("SEI","E-mail","Telefone","Visita","Outro"),
                              selected = row$canal[1] %||% "SEI"))
      ),
      textAreaInput("log_resp_obs", "Observação (opcional)", rows = 3, placeholder = "Resumo do retorno / providências"),
      footer = tagList(modalButton("Cancelar"), actionButton("do_log_resp", "Salvar", class = "btn-primary"))
    ))
  })
  observeEvent(input$do_log_resp, {
    removeModal()
    row <- get_pend_selected(); if (is.null(row)) return()
    lg <- pend_log()
    lg <- dplyr::bind_rows(lg, data.frame(
      id_pendencia = row$id_pendencia[1],
      data_evento  = as.POSIXct(input$log_resp_dt),
      acao         = "resposta",
      autor        = "Vigilância",
      detalhe      = paste("Canal:", input$log_resp_canal %||% "", "| Obs:", input$log_resp_obs %||% ""),
      stringsAsFactors = FALSE
    ))
    pend_log(lg); write_pend_log(lg)
    showNotification("Resposta registrada.", type="message")
    replaceData(pend_proxy, pend_table_df(), resetPaging = FALSE, rownames = FALSE)
    
  })
  
  ### ---------------------------------------------------------------
  ### 14.13 — Relatórios: informe para as GSAPs
  ### ---------------------------------------------------------------
  # -------- Relatórios (prévia e gráficos p/ Pendências - métricas) -----------------
  
  # ===== Informe Sífilis Gestacional e Congênita- NVEPI-Norte =====
  pn_insuf <- function(x) pn_abaixo_minimo(x)  # < PN_MIN_CONSULTAS (aceita valores antigos)
  
  informe_gsaps_data <- reactive({
    req(input$relatorio_tipo == "Informe Sífilis Gestacional e Congênita- NVEPI-Norte")
    df <- dados()
    if (!nrow(df)) return(NULL)
    
    # período pelo campo data_registro (igual aos demais relatórios)
    df <- df %>% dplyr::filter(
      !is.na(data_registro),
      data_registro >= as.Date(input$relatorio_periodo[1]),
      data_registro <= as.Date(input$relatorio_periodo[2])
    )
    
    if (!nrow(df)) return(NULL)
    
    # Tabelas por UBS
    top_ubs <- function(df_in, filtro_logico, rotulo, n = 5) {
      df_in %>%
        dplyr::filter(filtro_logico) %>%
        dplyr::mutate(ubs = dplyr::coalesce(ubs, "")) %>%
        dplyr::count(ubs, name = "N") %>%
        dplyr::arrange(dplyr::desc(N), ubs) %>%
        dplyr::slice_head(n = n) %>%
        dplyr::mutate(Métrica = rotulo) %>%
        dplyr::select(Métrica, UBS = ubs, N)
    }
    
    tb_sc     <- top_ubs(df, df$desfecho_rn == "Sífilis Congênita",              "Sífilis Congênita")
    tb_natim  <- top_ubs(df, df$desfecho_rn == "Natimorto",                      "Natimorto")
    tb_aborto <- top_ubs(df, df$desfecho_rn == "Aborto",                         "Aborto")
    tb_inad   <- top_ubs(df, df$status_tratamento == "Tratamento inadequado",    "Tratamento inadequado")
    tb_aband  <- top_ubs(df, df$status_tratamento == "Abandonou",                "Abandono")
    tb_pn     <- df %>%
      dplyr::filter(pn_insuf(consultas_prenatal)) %>%
      dplyr::count(ubs, name = "N") %>%
      dplyr::arrange(dplyr::desc(N), ubs) %>%
      dplyr::slice_head(n = 5) %>%
      dplyr::mutate(Métrica = paste0("Pré-natal insuficiente (< ", PN_MIN_CONSULTAS, " consultas)")) %>%
      dplyr::select(Métrica, UBS = ubs, N)
    
    # Destaques positivos por GSAP:
    pos <- df %>%
      dplyr::mutate(gsap = dplyr::coalesce(gsap, "")) %>%
      dplyr::group_by(gsap) %>%
      dplyr::summarise(
        n_total = dplyr::n(),
        n_completo = sum(status_tratamento == "Completo", na.rm = TRUE),
        pct_completo = ifelse(n_total > 0, 100 * n_completo / n_total, NA_real_),
        rn_plur = {
          tab <- table(desfecho_rn, useNA = "no")
          if (length(tab)) names(sort(tab, decreasing = TRUE))[1] else NA_character_
        },
        .groups = "drop"
      ) %>%
      dplyr::filter(!is.na(pct_completo), pct_completo > 50, rn_plur == "Criança exposta") %>%
      dplyr::arrange(dplyr::desc(pct_completo))
    
    list(
      periodo = paste(format(as.Date(input$relatorio_periodo[1]), "%d/%m/%Y"),
                      "a",
                      format(as.Date(input$relatorio_periodo[2]), "%d/%m/%Y")),
      negativos_ubs = dplyr::bind_rows(tb_sc, tb_natim, tb_aborto, tb_inad, tb_aband, tb_pn),
      positivos_gsap = pos
    )
  })
  
  # Prévia em tela (única) para todos os tipos de relatório
  output$previa_relatorio <- renderUI({
    tipo <- input$relatorio_tipo %||% "Casos por Período"
    
    if (identical(tipo, "Relatório de desfecho por GSAP")) {
      df <- falhas_base()
      shiny::validate(shiny::need(nrow(df) > 0, "Sem casos registrados."))
      df <- df[!eh_fora_area(df$ra) & !is.na(df$data_registro) &
                 df$data_registro >= as.Date(input$relatorio_periodo[1]) &
                 df$data_registro <= as.Date(input$relatorio_periodo[2]), , drop = FALSE]
      shiny::validate(shiny::need(nrow(df) > 0, "Sem dados no período selecionado."))
      df$gsap <- ifelse(is.na(df$gsap) | trimws(df$gsap) == "", "Sem GSAP", df$gsap)
      tb <- resumo_falhas(df, "gsap"); names(tb)[1] <- "GSAP"
      return(htmltools::tagList(
        htmltools::tags$h3("Desfecho por GSAP — período selecionado"),
        htmltools::tags$p(style = "color:#4B5563; font-size:13px;",
                          "Para filtros por ano, tipo de falha e a lista de casos, use a aba 'Desfecho por GSAP'."),
        DT::datatable(tb, rownames = FALSE, options = list(dom = "t", pageLength = 999, scrollX = TRUE))
      ))
    }
    
    if (identical(tipo, "Informe Sífilis Gestacional e Congênita- NVEPI-Norte")) {
      inf <- informe_gsaps_data()
      shiny::validate(shiny::need(!is.null(inf), "Sem dados no período selecionado."))
      
      hdr <- htmltools::tags$div(
        style = "margin-bottom:18px;",
        htmltools::tags$h2("Informe para GSAPs — NVEPI-Norte"),
        htmltools::tags$div(style="font-size:13px;color:#555;",
                            paste("Período:", inf$periodo))
      )
      
      bloco_msg <- htmltools::tags$div(
        style = "padding:12px;background:#f6f8fa;border:1px solid #e2e8f0;border-radius:8px;margin-bottom:16px;",
        htmltools::tags$b("Objetivo:"), " disseminar informação para apoio à gestão e qualificação do cuidado.",
        htmltools::tags$br(), htmltools::tags$br(),
        htmltools::tags$b("Reforço técnico:"), " realizar ",
        htmltools::tags$b("VDRL mensal nas gestantes"), " em acompanhamento e ",
        htmltools::tags$b("VDRL seriado no RN"),
        " (inclusive crianças expostas), conforme protocolos vigentes."
      )
      
      tb_neg <- DT::datatable(
        inf$negativos_ubs,
        options = list(dom = 't', pageLength = 9999, ordering = TRUE),
        rownames = FALSE
      )
      
      pos_tbl <- if (nrow(inf$positivos_gsap)) {
        DT::datatable(
          inf$positivos_gsap %>%
            dplyr::transmute(
              GSAP = gsap,
              `Casos no período` = n_total,
              `% tratamento completo` = round(pct_completo,1),
              `Desfecho predominante RN` = rn_plur
            ),
          options = list(dom = 't', pageLength = 9999, ordering = TRUE),
          rownames = FALSE
        )
      } else {
        htmltools::tags$em("Nenhuma GSAP atendeu simultaneamente aos dois critérios neste período.")
      }
      
      htmltools::tagList(
        htmltools::tags$style(
          "body{font-family:system-ui,-apple-system,Segoe UI,Roboto,Arial,sans-serif;}
         h2,h3{margin:0 0 10px 0;}
         table.dataTable{width:100%!important;}"
        ),
        hdr,
        bloco_msg,
        htmltools::tags$h3("UBS em destaque (maiores contagens no período)"),
        htmltools::tags$p(style="color:#666; font-size:13px; margin-top:-6px;",
                          paste0("Inclui: Sífilis Congênita, Natimorto, Aborto, Tratamento inadequado, Abandono, e Pré-natal insuficiente (< ", PN_MIN_CONSULTAS, " consultas).")),
        tb_neg,
        htmltools::tags$hr(),
        htmltools::tags$h3("Destaques positivos (por GSAP)"),
        htmltools::tags$p(style="color:#666; font-size:13px; margin-top:-6px;",
                          "Critérios: >50% dos tratamentos maternos completos e desfecho predominante do RN = Criança exposta."),
        pos_tbl,
        htmltools::tags$hr(),
        htmltools::tags$div(style="font-size:12px;color:#888;margin-top:10px;",
                            paste0("Fonte: Sistema de Monitoramento de Sífilis — NVEPI-Norte (", format(Sys.Date(), "%d/%m/%Y"), ")."))
      )
      
    } else {
      df <- dados() %>%
        dplyr::filter(data_registro >= input$relatorio_periodo[1] & data_registro <= input$relatorio_periodo[2])
      DT::datatable(df, options = list(scrollX = TRUE, pageLength = 5))
    }
  })
  
  
  ### ---------------------------------------------------------------
  ### 14.14 — Relatório de falhas por GSAP
  ### ---------------------------------------------------------------
  # =========================================================
  # RELATÓRIO DE FALHAS POR GSAP
  # =========================================================
  falhas_base <- reactive({
    df <- dados()
    if (!nrow(df)) return(df)
    calcular_falhas(df)
  })
  
  observe({
    df <- dados()
    anos <- sort(unique(df$ano[!is.na(df$ano)]), decreasing = TRUE)
    gs <- sort(unique(c(ubs_ref$GSAP, df$gsap[!is.na(df$gsap) & trimws(df$gsap) != ""])))
    if (isTRUE(session$userData$somente_leitura)) gs <- session$userData$gsaps   # perfil GSAP: só a própria
    updateSelectInput(session, "falhas_ano",  choices = c("Todos", anos), selected = "Todos")
    updateSelectInput(session, "falhas_gsap", choices = c("Todas", gs),  selected = "Todas")
  })
  
  falhas_filtradas <- reactive({
    df <- falhas_base()
    if (!nrow(df)) return(df)
    df <- df[!eh_fora_area(df$ra), , drop = FALSE]
    if (!is.null(input$falhas_ano) && input$falhas_ano != "Todos")
      df <- df[df$ano %in% suppressWarnings(as.numeric(input$falhas_ano)), , drop = FALSE]
    if (!is.null(input$falhas_gsap) && input$falhas_gsap != "Todas")
      df <- df[norm_str(df$gsap) %in% norm_str(input$falhas_gsap), , drop = FALSE]
    df$gsap   <- ifelse(is.na(df$gsap)   | trimws(df$gsap)   == "", "Sem GSAP",   df$gsap)
    df$ubs    <- ifelse(is.na(df$ubs)    | trimws(df$ubs)    == "", "Sem UBS",    df$ubs)
    df$equipe <- ifelse(is.na(df$equipe) | trimws(df$equipe) == "", "Sem equipe", df$equipe)
    df
  })
  
  # casos que entram nas tabelas de falha (respeita o filtro de tipo)
  falhas_casos <- reactive({
    df <- falhas_filtradas()
    if (!nrow(df)) return(df)
    if (!is.null(input$falhas_tipo) && input$falhas_tipo != "Todas") {
      df <- df[df[[input$falhas_tipo]], , drop = FALSE]
    } else {
      df <- df[df$n_falhas > 0 | df$n_fatores > 0, , drop = FALSE]
    }
    df
  })
  
  # lista os nº de notificação (sem repetir); caso sem número aparece como "sem nº"
  lista_notif <- function(x) {
    x <- trimws(as.character(x)); x[is.na(x) | x == ""] <- "sem nº"
    paste(sort(unique(x)), collapse = ", ")
  }
  
  resumo_falhas <- function(df, grupos, tipo = "Todas") {
    if (!nrow(df)) return(data.frame())
    df$sel <- if (is.null(tipo) || identical(tipo, "Todas")) (df$n_falhas > 0 | df$n_fatores > 0) else df[[tipo]]
    df %>%
      dplyr::group_by(dplyr::across(dplyr::all_of(grupos))) %>%
      dplyr::summarise(
        `Casos` = dplyr::n(),
        `Com desfecho (falha)` = sum(n_falhas > 0),
        `Com fator de risco` = sum(n_fatores > 0),
        dplyr::across(dplyr::all_of(c(DESFECHOS_LISTA, FATORES_RISCO, QUALIDADE_REGISTRO)), ~ sum(.x)),
        `% trat. adequado` = round(100 * mean(status_tratamento %in% "Completo"), 1),
        `Notificações selecionadas` = if (any(sel)) lista_notif(numero_notificacao[sel]) else "",
        .groups = "drop"
      ) %>%
      dplyr::arrange(dplyr::desc(`Com desfecho (falha)`), dplyr::desc(`Com fator de risco`))
  }
  output$fx_casos <- renderValueBox({
    valueBox(nrow(falhas_filtradas()), "Casos na Região Norte", icon = icon("female"), color = "navy")
  })
  output$fx_com_falha <- renderValueBox({
    df <- falhas_filtradas()
    n <- if (nrow(df)) sum(df$n_fatores > 0) else 0
    pct <- if (nrow(df)) round(100 * n / nrow(df)) else 0
    valueBox(paste0(n, " (", pct, "%)"), "Casos com ao menos um fator de risco", icon = icon("triangle-exclamation"), color = "orange")
  })
  output$fx_trat_adeq <- renderValueBox({
    df <- falhas_filtradas()
    pct <- if (nrow(df)) round(100 * mean(df$status_tratamento %in% "Completo"), 1) else 0
    valueBox(paste0(pct, "%"), "Tratamento adequado (meta ≥ 95%)", icon = icon("syringe"), color = "green")
  })
  output$fx_sc <- renderValueBox({
    df <- falhas_filtradas()
    n <- if (nrow(df)) sum(df$desfecho_rn %in% DESFECHOS_FALHA) else 0
    valueBox(n, "Falhas de desfecho (SC, aborto, natimorto)", icon = icon("baby"), color = "maroon")
  })
  
  output$tab_falhas_gsap <- renderDT({
    tb <- resumo_falhas(falhas_filtradas(), "gsap", input$falhas_tipo)
    shiny::validate(shiny::need(nrow(tb) > 0, "Sem casos para os filtros selecionados."))
    names(tb)[1] <- "GSAP"
    datatable(tb, rownames = FALSE, extensions = "Buttons",
              options = list(dom = "Bt", buttons = c("copy", "excel"), pageLength = 50, scrollX = TRUE)) %>%
      formatStyle(FALHAS, background = styleInterval(0, c("white", "#FDECEC")),
                  fontWeight = styleInterval(0, c("normal", "bold")))
  })
  
  output$tab_falhas_ubs <- renderDT({
    tb <- resumo_falhas(falhas_casos(), c("gsap", "ubs", "equipe"), input$falhas_tipo)
    shiny::validate(shiny::need(nrow(tb) > 0, "Nenhum caso com falha."))
    tb <- tb %>% dplyr::select(GSAP = gsap, UBS = ubs, Equipe = equipe, Casos,
                               `Com desfecho (falha)`, `Com fator de risco`, `Notificações selecionadas`)
    datatable(tb, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$graf_falhas_tipo <- renderPlotly({
    df <- falhas_filtradas()
    if (!nrow(df)) return(plot_ly() %>% layout(title = "Sem dados"))
    tb <- data.frame(falha = FATORES_RISCO, n = vapply(FATORES_RISCO, function(f) sum(df[[f]]), numeric(1)))
    tb <- tb[order(tb$n), ]
    tb$falha <- factor(tb$falha, levels = tb$falha)
    plot_ly(tb, x = ~n, y = ~falha, type = "bar", orientation = "h",
            marker = list(color = "#0D1F3C"), text = ~n, textposition = "outside") %>%
      layout(xaxis = list(title = "Nº de casos"), yaxis = list(title = ""), margin = list(l = 10))
  })
  
  tabela_casos_falha <- reactive({
    df <- falhas_casos()
    if (!nrow(df)) return(data.frame())
    df %>%
      dplyr::arrange(gsap, ubs, dplyr::desc(n_falhas)) %>%
      dplyr::transmute(
        GSAP = gsap, UBS = ubs, Equipe = equipe,
        `Notificação` = show_or_blank(numero_notificacao),
        Gestante = nome_gestante,
        `Diagnóstico` = format(as_date_or_na(data_diagnostico), "%d/%m/%Y"),
        Trimestre = show_or_blank(trimestre_diagnostico),
        Exame = show_or_blank(exame_diagnostico),
        `Consultas PN` = show_or_blank(consultas_prenatal),
        `Status tratamento` = show_or_blank(status_tratamento),
        `Motivo` = show_or_blank(motivo_tratamento),
        `Parceria tratada` = show_or_blank(tratamento_parceiro),
        `Desfecho` = ifelse(show_or_blank(desfecho_rn) == "", "Aguardando parto", desfecho_rn),
        `Falha de desfecho` = ifelse(desfecho_rn %in% DESFECHOS_FALHA, paste0("SIM — ", desfecho_rn), "Não"),
        `Reinfecção` = reinfeccao_txt(.),
        `Fatores de risco (nº)` = n_fatores,
        `Fatores de risco identificados` = falhas,
        `Pendência de registro` = pend_registro
      )
  })
  
  # uma linha por GSAP x tipo de falha, com os nº das notificações
  output$tab_falhas_notif <- renderDT({
    df <- falhas_filtradas()
    shiny::validate(shiny::need(nrow(df) > 0, "Sem casos para os filtros selecionados."))
    tipos <- if (is.null(input$falhas_tipo) || input$falhas_tipo == "Todas") FALHAS else input$falhas_tipo
    tb <- dplyr::bind_rows(lapply(tipos, function(f) {
      d <- df[df[[f]], , drop = FALSE]
      if (!nrow(d)) return(NULL)
      d %>% dplyr::group_by(GSAP = gsap) %>%
        dplyr::summarise(Falha = f, `Nº de casos` = dplyr::n(),
                         `Notificações` = lista_notif(numero_notificacao), .groups = "drop")
    }))
    shiny::validate(shiny::need(nrow(tb) > 0, "Nenhuma falha encontrada."))
    tb <- tb %>% dplyr::arrange(GSAP, dplyr::desc(`Nº de casos`))
    datatable(tb, rownames = FALSE, filter = "top", extensions = "Buttons",
              options = list(dom = "Bfrtip", buttons = c("copy", "excel"), pageLength = 20, scrollX = TRUE))
  })
  
  output$tab_falhas_casos <- renderDT({
    tb <- tabela_casos_falha()
    shiny::validate(shiny::need(nrow(tb) > 0, "Nenhum caso com falha para os filtros selecionados."))
    datatable(tb, rownames = FALSE, filter = "top", options = list(pageLength = 15, scrollX = TRUE))
  })
  
  output$baixar_falhas <- downloadHandler(
    filename = function() paste0("desfecho_por_gsap_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content = function(file) {
      resumo <- resumo_falhas(falhas_filtradas(), c("gsap"), input$falhas_tipo)
      casos  <- tabela_casos_falha()
      con <- file(file, open = "w", encoding = "UTF-8")
      on.exit(close(con))
      writeLines("﻿RESUMO POR GSAP", con)
      if (nrow(resumo)) utils::write.table(resumo, con, sep = ";", row.names = FALSE, na = "", dec = ",")
      writeLines(c("", "CASOS COM FALHA"), con)
      if (nrow(casos)) utils::write.table(casos, con, sep = ";", row.names = FALSE, na = "", dec = ",")
    }
  )
  
  ### ---------------------------------------------------------------
  ### 14.14a — Desfechos (falha = sífilis congênita) e gestantes em acompanhamento
  ### ---------------------------------------------------------------
  output$fx_desfechos <- renderUI({
    df <- falhas_filtradas()
    if (!nrow(df)) return(NULL)
    conta <- function(v) sum(df$desfecho_rn %in% v)
    aguard <- sum(is.na(as_date_or_na(df$data_parto)))
    card <- function(t, v, cor, nota = NULL) column(2, tags$div(class = "small-box", style = "padding:8px;",
                                                                tags$p(t, style = "margin:0;"), tags$h3(v, style = paste0("margin:2px 0; color:", cor, ";")),
                                                                if (!is.null(nota)) tags$div(nota, style = "font-size:11px; color:#4B5563;")))
    fluidRow(
      card("Sífilis congênita", conta("Sífilis Congênita"), "#BF0413", "FALHA"),
      card("Natimorto", conta("Natimorto"), "#BF0413", "FALHA"),
      card("Aborto", conta("Aborto"), "#BF0413", "FALHA"),
      card("Criança exposta", conta("Criança exposta"), "#1B7F3B", "desfecho"),
      card("Aguardando parto", aguard, "#0D1F3C"),
      card("Reinfecções", sum(reinfeccao_txt(df) != "Não"), "#B45309", "na gestação ou no parto")
    )
  })
  
  output$tab_desfechos <- renderDT({
    df <- falhas_filtradas()
    shiny::validate(shiny::need(nrow(df) > 0, "Sem casos."))
    tb <- df %>%
      dplyr::mutate(des = ifelse(is.na(as_date_or_na(data_parto)), "Aguardando parto",
                                 ifelse(show_or_blank(desfecho_rn) == "", "Sem informação", desfecho_rn)),
                    reinf = reinfeccao_txt(.) != "Não") %>%
      dplyr::group_by(GSAP = gsap) %>%
      dplyr::summarise(Casos = dplyr::n(),
                       `Total de falhas` = sum(des %in% DESFECHOS_FALHA),
                       `Sífilis congênita` = sum(des == "Sífilis Congênita"),
                       Natimorto = sum(des == "Natimorto"), Aborto = sum(des == "Aborto"),
                       `Criança exposta` = sum(des == "Criança exposta"),
                       `Aguardando parto` = sum(des == "Aguardando parto"),
                       `Reinfecção` = sum(reinf),
                       `Notificações com falha de desfecho` = lista_notif(numero_notificacao[des %in% DESFECHOS_FALHA]),
                       .groups = "drop") %>%
      dplyr::arrange(dplyr::desc(`Total de falhas`))
    datatable(tb, rownames = FALSE, extensions = "Buttons",
              options = list(dom = "Bt", buttons = c("copy", "excel"), pageLength = 50, scrollX = TRUE)) %>%
      formatStyle(c("Total de falhas", "Sífilis congênita", "Natimorto", "Aborto"),
                  color = styleInterval(0, c("#111111", "#BF0413")), fontWeight = "bold")
  })
  
  # ---- Gestantes em acompanhamento (IG de hoje)
  observe({
    df <- dados()
    gs <- sort(unique(df$gsap[!is.na(df$gsap) & trimws(df$gsap) != ""]))
    updateSelectInput(session, "ac_gsap", choices = c("Todas", gs), selected = "Todas")
  })
  observeEvent(input$ac_gsap, {
    df <- dados()
    u <- if (identical(input$ac_gsap, "Todas")) character(0) else
      sort(unique(df$ubs[norm_str(df$gsap) %in% norm_str(input$ac_gsap)]))
    updateSelectInput(session, "ac_ubs", choices = c("Todas", u[!is.na(u) & u != ""]), selected = "Todas")
  })
  
  acompanhamento_df <- reactive({
    df <- dados()
    if (!nrow(df)) return(NULL)
    df <- df[is.na(as_date_or_na(df$data_parto)) & !eh_fora_area(df$ra), , drop = FALSE]
    if (!is.null(input$ac_gsap) && input$ac_gsap != "Todas") df <- df[norm_str(df$gsap) %in% norm_str(input$ac_gsap), , drop = FALSE]
    if (!is.null(input$ac_ubs)  && input$ac_ubs  != "Todas") df <- df[norm_str(df$ubs)  %in% norm_str(input$ac_ubs), , drop = FALSE]
    if (!nrow(df)) return(NULL)
    hoje <- Sys.Date()
    ig <- ig_hoje(df$dum)
    tri <- ifelse(is.na(ig), "IG desconhecida", trimestre_de(ig))
    dum <- as_date_or_na(df$dum)
    ult_vdrl <- as.Date(unname(vapply(as.character(df$vdrl_gest_hist), ultima_data_hist, as.Date(NA))), origin = "1970-01-01")
    ref_vdrl <- dplyr::coalesce(ult_vdrl, as_date_or_na(df$data_diagnostico))
    st <- show_or_blank(df$status_tratamento)
    tr3 <- as_date_or_na(df$data_tr_3tri)
    pend <- lapply(seq_len(nrow(df)), function(i) {
      p <- character(0)
      if (st[i] %in% c("", "Não iniciado")) p <- c(p, "Iniciar tratamento")
      if (st[i] %in% c("Em andamento")) p <- c(p, "Concluir esquema")
      if (st[i] %in% c("Abandonou", "Tratamento inadequado")) p <- c(p, "Reiniciar/rever tratamento")
      if (!is.na(ref_vdrl[i]) && as.numeric(hoje - ref_vdrl[i]) > 40) p <- c(p, "VDRL mensal atrasado")
      if (!is.na(ig[i]) && ig[i] >= 28 && is.na(tr3[i]) &&
          !df$trimestre_diagnostico[i] %in% c("3º trimestre", "No parto", "No aborto")) p <- c(p, "Fazer 2º TR (28–32 sem)")
      if (!df$tratamento_parceiro[i] %in% "Sim") p <- c(p, "Tratar parceria")
      if (!is.na(ig[i]) && ig[i] >= 37) p <- c(p, "A termo: garantir VDRL no parto")
      paste(p, collapse = " · ")
    })
    out <- data.frame(
      GSAP = show_or_blank(df$gsap), UBS = show_or_blank(df$ubs), Equipe = show_or_blank(df$equipe),
      `Notificação` = show_or_blank(df$numero_notificacao), Gestante = show_or_blank(df$nome_gestante),
      `IG hoje (sem)` = ig, `Trimestre atual` = tri,
      DPP = ifelse(is.na(dum), "", format(dum + 280, "%d/%m/%Y")),
      `Status do tratamento` = st,
      `Último VDRL` = ifelse(is.na(ult_vdrl), "nenhum", format(ult_vdrl, "%d/%m/%Y")),
      `2º TR` = ifelse(is.na(tr3), "", format(tr3, "%d/%m/%Y")),
      `Parceria tratada` = show_or_blank(df$tratamento_parceiro),
      `Reinfecção` = reinfeccao_txt(df),
      `Pendências hoje` = unlist(pend),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    if (!is.null(input$ac_tri) && input$ac_tri != "Todos") out <- out[out$`Trimestre atual` == input$ac_tri, , drop = FALSE]
    if (isTRUE(input$ac_so_pendencia)) out <- out[nzchar(out$`Pendências hoje`), , drop = FALSE]
    out[order(-dplyr::coalesce(out$`IG hoje (sem)`, -1)), , drop = FALSE]
  })
  
  output$ac_cards <- renderUI({
    a <- acompanhamento_df()
    n <- function(x) if (is.null(a)) 0 else x
    card <- function(t, v, cor) column(2, tags$div(class = "small-box", style = "padding:8px;",
                                                   tags$p(t, style = "margin:0;"), tags$h3(v, style = paste0("margin:2px 0; color:", cor, ";"))))
    fluidRow(
      card("Gestantes", n(nrow(a)), "#0D1F3C"),
      card("1º trimestre", n(sum(a$`Trimestre atual` == "1º trimestre")), "#1B7F3B"),
      card("2º trimestre", n(sum(a$`Trimestre atual` == "2º trimestre")), "#B45309"),
      card("3º trimestre", n(sum(a$`Trimestre atual` == "3º trimestre")), "#BF0413"),
      card("IG desconhecida", n(sum(a$`Trimestre atual` == "IG desconhecida")), "#4B5563"),
      card("Com pendência", n(sum(nzchar(a$`Pendências hoje`))), "#BF0413")
    )
  })
  
  output$ac_tabela <- renderDT({
    a <- acompanhamento_df()
    shiny::validate(shiny::need(!is.null(a) && nrow(a) > 0, "Nenhuma gestante em acompanhamento para os filtros selecionados."))
    datatable(a, rownames = FALSE, filter = "top", extensions = "Buttons",
              options = list(dom = "Bfrtip", buttons = c("copy", "excel"), pageLength = 25, scrollX = TRUE)) %>%
      formatStyle("Trimestre atual", color = styleEqual(c("1º trimestre", "2º trimestre", "3º trimestre"),
                                                        c("#1B7F3B", "#B45309", "#BF0413")), fontWeight = "bold") %>%
      formatStyle("Pendências hoje", color = "#BF0413")
  })
  
  ### ---------------------------------------------------------------
  ### 14.14b — Plano de ação regional (5W2H)
  ### ---------------------------------------------------------------
  plano <- reactiveVal(ler_plano_acao())
  
  output$plano_fonte <- renderUI({
    p <- plano()
    if (is.null(p)) return(tags$div(class = "aviso aviso-amarelo", icon("circle-info"),
                                    " Planilha do plano de ação não encontrada. Salve-a na pasta do painel com o nome começando por '",
                                    PADRAO_PLANO, "'."))
    tags$div(class = "aviso aviso-azul", icon("file-excel"), " Fonte: ", tags$code(basename(attr(p, "arquivo"))),
             " | atualizada em ", format(file.mtime(attr(p, "arquivo")), "%d/%m/%Y %H:%M"))
  })
  
  output$plano_cards <- renderUI({
    p <- plano(); if (is.null(p)) return(NULL)
    card <- function(t, v, cor) column(2, tags$div(class = "small-box", style = "padding:8px;",
                                                   tags$p(t, style = "margin:0;"), tags$h3(v, style = paste0("margin:2px 0; color:", cor, ";"))))
    fluidRow(
      card("Ações", nrow(p), "#0D1F3C"),
      card("Em andamento", sum(grepl("andamento", p$status, ignore.case = TRUE)), "#1D4ED8"),
      card("A iniciar", sum(grepl("iniciar", p$status, ignore.case = TRUE)), "#B45309"),
      card("Concluídas", sum(p$situacao == "Concluída"), "#1B7F3B"),
      card("Vencem em 15 dias", sum(p$situacao == "Vence em até 15 dias"), "#B45309"),
      card("Atrasadas", sum(p$situacao == "Atrasada"), "#BF0413")
    )
  })
  
  output$plano_graf <- renderPlotly({
    p <- plano(); shiny::validate(shiny::need(!is.null(p), "Sem planilha do plano."))
    tb <- dplyr::count(p, eixo, status)
    plotly::plot_ly(tb, y = ~eixo, x = ~n, color = ~status, type = "bar", orientation = "h",
                    colors = c("#1D4ED8", "#B45309", "#1B7F3B", "#95A5A6")) %>%
      plotly::layout(barmode = "stack", xaxis = list(title = "Nº de ações"), yaxis = list(title = ""),
                     legend = list(orientation = "h"))
  })
  
  output$plano_prazos <- renderDT({
    p <- plano(); shiny::validate(shiny::need(!is.null(p), ""))
    tb <- p %>% dplyr::filter(situacao != "Concluída") %>% dplyr::arrange(prazo_data) %>%
      dplyr::transmute(`Ação` = acao, `Responsável` = quem, Prazo = format(prazo_data, "%d/%m/%Y"),
                       Status = status, `Situação` = situacao)
    datatable(tb, rownames = FALSE, options = list(dom = "t", pageLength = 50, scrollY = "300px")) %>%
      formatStyle("Situação", color = styleEqual(c("Atrasada", "Vence em até 15 dias", "No prazo"), c("#BF0413", "#B45309", "#1B7F3B")),
                  fontWeight = "bold")
  })
  
  output$plano_tab <- renderDT({
    p <- plano(); shiny::validate(shiny::need(!is.null(p), ""))
    tb <- p %>% dplyr::transmute(Eixo = eixo, `O quê` = acao, `Por quê` = porque, `Como` = como, `Quem` = quem,
                                 `Quem mais` = quem_mais, `Onde` = onde, `Quando` = format(prazo_data, "%d/%m/%Y"),
                                 Status = status, `Situação` = situacao, `Quanto custa` = custo, `Observações` = obs)
    datatable(tb, rownames = FALSE, filter = "top", extensions = "Buttons",
              options = list(dom = "Bfrtip", buttons = c("copy", "excel"), pageLength = 20, scrollX = TRUE,
                             autoWidth = TRUE)) %>%
      formatStyle("Situação", color = styleEqual(c("Atrasada", "Vence em até 15 dias", "No prazo", "Concluída"),
                                                 c("#BF0413", "#B45309", "#1B7F3B", "#1B7F3B")), fontWeight = "bold")
  })
  
  ### ---------------------------------------------------------------
  ### 14.15 — ANÁLISE EPIDEMIOLÓGICA: filtros e bases
  ### ---------------------------------------------------------------
  sem_base <- function(base, nome) {
    shiny::need(!is.null(base) && nrow(base) > 0,
                paste0("Base ", nome, " não carregada. Verifique se os arquivos ", nome,
                       "*.dbf estão no Z: (ou no caminho informado no PASSO 2)."))
  }
  
  ep_ano_sel <- reactive({
    a <- suppressWarnings(as.integer(input$ep_ano))
    if (is.na(a)) a <- suppressWarnings(max(c(BASE_SG$ano, BASE_SC$ano), na.rm = TRUE))
    if (!is.finite(a)) a <- as.integer(format(Sys.Date(), "%Y"))
    a
  })
  
  filtra_ra <- function(b) {
    if (is.null(b)) return(b)
    if (!is.null(input$ep_ra) && input$ep_ra != "Todas") b <- b[b$ra == input$ep_ra, , drop = FALSE]
    b
  }
  sg_todos <- reactive(filtra_ra(BASE_SG))            # todos os anos (série, diagrama)
  sc_todos <- reactive(filtra_ra(BASE_SC))
  sg_ano   <- reactive({ b <- sg_todos(); if (is.null(b)) b else b[b$ano == ep_ano_sel(), , drop = FALSE] })
  sc_ano   <- reactive({ b <- sc_todos(); if (is.null(b)) b else b[b$ano == ep_ano_sel(), , drop = FALSE] })
  
  nv_ano <- reactive({
    if (is.null(BASE_NV)) return(NA_real_)
    nv <- BASE_NV[BASE_NV$ano == ep_ano_sel(), , drop = FALSE]
    if (!is.null(input$ep_ra) && input$ep_ra != "Todas") nv <- nv[toupper(nv$ra) == toupper(input$ep_ra), , drop = FALSE]
    if (!nrow(nv)) NA_real_ else sum(nv$nv)
  })
  
  vazio_sg <- function() BASE_SG[0, , drop = FALSE]
  vazio_sc <- function() BASE_SC[0, , drop = FALSE]
  
  indicadores_ep <- reactive({
    sg <- sg_ano(); sc <- sc_ano()
    if (is.null(sg) && is.null(sc)) return(NULL)
    if (is.null(sg)) sg <- tibble::tibble(trimestre = character(), esquema = character(), parceiro = character(),
                                          oport_dias = numeric(), nome = character())
    if (is.null(sc)) sc <- tibble::tibble(prenatal = character(), momento_diag_mae = character(), trat_mae = character(),
                                          parceiro = character(), evolucao = character(), diag_final = character(),
                                          mae = character())
    calc_indicadores(sg, sc, nv_ano(), sg_link = if (is.null(BASE_SG)) sg else BASE_SG)
  })
  
  # barras plotly no padrão
  barra_ply <- function(tb, x, titulo_x = "", cor = "#0D1F3C", horizontal = TRUE) {
    if (is.null(tb) || !nrow(tb)) return(plotly::plot_ly() %>% plotly::layout(title = "Sem dados"))
    tb <- tb[order(tb$n), , drop = FALSE]
    tb[[x]] <- factor(tb[[x]], levels = tb[[x]])
    tb$pct <- round(100 * tb$n / sum(tb$n), 1)
    tb$rot <- paste0(tb$n, " (", tb$pct, "%)")
    if (horizontal) {
      plotly::plot_ly(tb, x = ~n, y = tb[[x]], type = "bar", orientation = "h", marker = list(color = cor),
                      text = ~rot, textposition = "outside", hoverinfo = "y+text") %>%
        plotly::layout(xaxis = list(title = "Casos"), yaxis = list(title = titulo_x), margin = list(l = 10))
    } else {
      plotly::plot_ly(tb, x = tb[[x]], y = ~n, type = "bar", marker = list(color = cor),
                      text = ~rot, textposition = "outside") %>%
        plotly::layout(xaxis = list(title = titulo_x), yaxis = list(title = "Casos"))
    }
  }
  conta <- function(b, v) if (is.null(b) || !nrow(b)) NULL else dplyr::count(b, dplyr::across(dplyr::all_of(v)), name = "n")
  
  ### ---------------------------------------------------------------
  ### 14.16 — Indicadores e metas
  ### ---------------------------------------------------------------
  output$ep_cards <- renderUI({
    ind <- indicadores_ep()
    shiny::validate(shiny::need(!is.null(ind), "Bases do SINAN não carregadas."))
    pega <- function(nm) ind$valor[ind$indicador == nm]
    fmt <- function(v, suf = "") if (length(v) == 0 || is.na(v)) "—" else paste0(format(v, decimal.mark = ","), suf)
    card <- function(titulo, valor, cor = "#0D1F3C", nota = NULL) {
      column(2, tags$div(class = "small-box", style = "padding:10px 6px;",
                         tags$p(titulo, style = "margin:0 0 4px 0; font-size:13px;"),
                         tags$h3(valor, style = paste0("margin:0; font-size:26px; color:", cor, ";")),
                         if (!is.null(nota)) tags$div(nota, style = "font-size:11px; color:#4B5563;")))
    }
    inc <- pega("Incidência de sífilis congênita")
    fluidRow(
      card("Sífilis em gestante", fmt(pega("Casos de sífilis em gestante"))),
      card("Sífilis congênita", fmt(pega("Casos de sífilis congênita")), "#BF0413"),
      card("Taxa de detecção SG", fmt(pega("Taxa de detecção de sífilis em gestante")), nota = "por 1.000 NV"),
      card("Incidência de SC", fmt(inc), if (!is.na(inc[1]) && inc[1] <= META_INC_SC) "#1B7F3B" else "#BF0413",
           nota = paste0("por 1.000 NV — meta ≤ ", format(META_INC_SC, decimal.mark = ","))),
      card("Razão SC / SG", fmt(pega("Razão SC / SG"))),
      card("Óbitos por SC", fmt(pega("Óbitos por sífilis congênita")), "#73030D")
    )
  })
  
  output$ep_nv_aviso <- renderUI({
    if (!is.na(nv_ano())) return(NULL)
    tags$div(class = "aviso aviso-amarelo", icon("circle-info"),
             " Taxas por 1.000 nascidos vivos aparecem quando a planilha ", tags$b(ARQ_NV),
             " (colunas ano | ra | nascidos_vivos, dados do SINASC) estiver na pasta do painel.")
  })
  
  output$ep_tab_indicadores <- renderDT({
    ind <- indicadores_ep()
    shiny::validate(shiny::need(!is.null(ind), "Bases do SINAN não carregadas."))
    tb <- ind %>% dplyr::transmute(Grupo = grupo, Indicador = indicador,
                                   Valor = ifelse(is.na(valor), "—", format(valor, decimal.mark = ",")),
                                   Unidade = unidade,
                                   Meta = ifelse(is.na(meta), "", paste0(ifelse(sentido == "maior", "≥ ", "≤ "),
                                                                         format(meta, decimal.mark = ","))),
                                   `Situação` = situacao)
    datatable(tb, rownames = FALSE, options = list(dom = "t", pageLength = 50, ordering = FALSE)) %>%
      formatStyle("Situação", color = styleEqual(c("Meta atingida", "Abaixo da meta"), c("#1B7F3B", "#BF0413")),
                  fontWeight = "bold")
  })
  
  output$ep_graf_ra <- renderPlotly({
    shiny::validate(sem_base(BASE_SG, "SIFGENET"))
    sg <- dplyr::count(sg_ano(), ra, name = "SG")
    sc <- if (is.null(sc_ano())) tibble::tibble(ra = character(), SC = integer()) else dplyr::count(sc_ano(), ra, name = "SC")
    tb <- dplyr::full_join(sg, sc, by = "ra") %>% dplyr::mutate(dplyr::across(c(SG, SC), ~ dplyr::coalesce(.x, 0L)))
    if (!is.null(BASE_NV)) {
      nv <- BASE_NV[BASE_NV$ano == ep_ano_sel(), , drop = FALSE]
      tb$nv <- nv$nv[match(toupper(tb$ra), toupper(nv$ra))]
      tb$taxa_sc <- ifelse(!is.na(tb$nv) & tb$nv > 0, round(1000 * tb$SC / tb$nv, 1), NA)
    } else tb$taxa_sc <- NA
    plotly::plot_ly(tb, x = ~ra, y = ~SG, type = "bar", name = "Sífilis em gestante", marker = list(color = "#0D1F3C")) %>%
      plotly::add_trace(y = ~SC, name = "Sífilis congênita", marker = list(color = "#C9A84C"),
                        text = ~ifelse(is.na(taxa_sc), "", paste0("Incidência SC: ", taxa_sc, "/1.000 NV")),
                        hoverinfo = "y+text") %>%
      plotly::layout(barmode = "group", xaxis = list(title = ""), yaxis = list(title = "Casos"),
                     legend = list(orientation = "h"))
  })
  
  ### ---------------------------------------------------------------
  ### 14.17 — Perfil epidemiológico: gestantes
  ### ---------------------------------------------------------------
  output$ep_sg_faixa  <- renderPlotly({ shiny::validate(sem_base(BASE_SG, "SIFGENET")); barra_ply(conta(sg_ano(), "faixa"), "faixa", horizontal = FALSE) })
  output$ep_sg_raca   <- renderPlotly({ shiny::validate(sem_base(BASE_SG, "SIFGENET")); barra_ply(conta(sg_ano(), "raca"), "raca") })
  output$ep_sg_escol  <- renderPlotly({ shiny::validate(sem_base(BASE_SG, "SIFGENET")); barra_ply(conta(sg_ano(), "escolaridade"), "escolaridade") })
  output$ep_sg_tri    <- renderPlotly({ shiny::validate(sem_base(BASE_SG, "SIFGENET")); barra_ply(conta(sg_ano(), "trimestre"), "trimestre", cor = "#C9A84C") })
  output$ep_sg_classe <- renderPlotly({ shiny::validate(sem_base(BASE_SG, "SIFGENET")); barra_ply(conta(sg_ano(), "classificacao"), "classificacao") })
  output$ep_sg_esq    <- renderPlotly({ shiny::validate(sem_base(BASE_SG, "SIFGENET")); barra_ply(conta(sg_ano(), "esquema"), "esquema", cor = "#C9A84C") })
  output$ep_sg_parc   <- renderPlotly({ shiny::validate(sem_base(BASE_SG, "SIFGENET")); barra_ply(conta(sg_ano(), "parceiro"), "parceiro") })
  output$ep_sg_tri_ano <- renderPlotly({
    shiny::validate(sem_base(BASE_SG, "SIFGENET"))
    tb <- sg_todos() %>% dplyr::count(ano, trimestre) %>% dplyr::group_by(ano) %>%
      dplyr::mutate(pct = round(100 * n / sum(n), 1)) %>% dplyr::ungroup()
    cores <- c("1º trimestre" = "#1B7F3B", "2º trimestre" = "#C9A84C", "3º trimestre" = "#BF0413", "IG ignorada" = "#95A5A6")
    plotly::plot_ly(tb, x = ~ano, y = ~pct, color = ~trimestre, colors = cores, type = "bar",
                    text = ~paste0(n, " casos"), hoverinfo = "x+y+text+name") %>%
      plotly::layout(barmode = "stack", yaxis = list(title = "% das gestantes", range = c(0, 100)),
                     xaxis = list(title = "", dtick = 1), legend = list(orientation = "h"))
  })
  
  ### ---------------------------------------------------------------
  ### 14.18 — Perfil epidemiológico: sífilis congênita
  ### ---------------------------------------------------------------
  output$ep_sc_prenatal <- renderPlotly({ shiny::validate(sem_base(BASE_SC, "SIFICNET")); barra_ply(conta(sc_ano(), "prenatal"), "prenatal") })
  output$ep_sc_momento  <- renderPlotly({ shiny::validate(sem_base(BASE_SC, "SIFICNET")); barra_ply(conta(sc_ano(), "momento_diag_mae"), "momento_diag_mae", cor = "#C9A84C") })
  output$ep_sc_tratm    <- renderPlotly({ shiny::validate(sem_base(BASE_SC, "SIFICNET")); barra_ply(conta(sc_ano(), "trat_mae"), "trat_mae") })
  output$ep_sc_parc     <- renderPlotly({ shiny::validate(sem_base(BASE_SC, "SIFICNET")); barra_ply(conta(sc_ano(), "parceiro"), "parceiro", cor = "#C9A84C") })
  output$ep_sc_evol     <- renderPlotly({ shiny::validate(sem_base(BASE_SC, "SIFICNET")); barra_ply(conta(sc_ano(), "evolucao"), "evolucao") })
  output$ep_sc_dfin     <- renderPlotly({ shiny::validate(sem_base(BASE_SC, "SIFICNET")); barra_ply(conta(sc_ano(), "diag_final"), "diag_final", cor = "#BF0413") })
  output$ep_sc_faixa    <- renderPlotly({ shiny::validate(sem_base(BASE_SC, "SIFICNET")); barra_ply(conta(sc_ano(), "faixa_mae"), "faixa_mae", horizontal = FALSE) })
  output$ep_sc_raca     <- renderPlotly({ shiny::validate(sem_base(BASE_SC, "SIFICNET")); barra_ply(conta(sc_ano(), "raca_mae"), "raca_mae") })
  
  ### ---------------------------------------------------------------
  ### 14.19 — Série histórica
  ### ---------------------------------------------------------------
  serie_anual <- reactive({
    sg <- if (is.null(sg_todos())) NULL else dplyr::count(sg_todos(), ano, name = "SG")
    sc <- if (is.null(sc_todos())) NULL else dplyr::count(sc_todos(), ano, name = "SC")
    if (is.null(sg) && is.null(sc)) return(NULL)
    tb <- if (is.null(sg)) sc else if (is.null(sc)) sg else dplyr::full_join(sg, sc, by = "ano")
    for (cc in c("SG", "SC")) if (!cc %in% names(tb)) tb[[cc]] <- 0L
    tb <- tb %>% dplyr::mutate(SG = dplyr::coalesce(SG, 0L), SC = dplyr::coalesce(SC, 0L)) %>% dplyr::arrange(ano)
    if (!is.null(BASE_NV)) {
      nv <- BASE_NV
      if (!is.null(input$ep_ra) && input$ep_ra != "Todas") nv <- nv[toupper(nv$ra) == toupper(input$ep_ra), , drop = FALSE]
      nv <- nv %>% dplyr::group_by(ano) %>% dplyr::summarise(nv = sum(nv), .groups = "drop")
      tb <- dplyr::left_join(tb, nv, by = "ano") %>%
        dplyr::mutate(taxa_sg = round(1000 * SG / nv, 1), inc_sc = round(1000 * SC / nv, 1))
    }
    tb %>% dplyr::mutate(razao  = ifelse(SG > 0, round(SC / SG, 2), NA),
                         evitab = ifelse(SG > 0, round(100 * (1 - SC / SG), 1), NA))
  })
  
  output$ep_serie_graf <- renderPlotly({
    tb <- serie_anual()
    shiny::validate(shiny::need(!is.null(tb), "Bases do SINAN não carregadas."))
    p <- plotly::plot_ly(tb, x = ~ano, y = ~SG, type = "bar", name = "Sífilis em gestante", marker = list(color = "#0D1F3C")) %>%
      plotly::add_trace(y = ~SC, name = "Sífilis congênita", marker = list(color = "#C9A84C"))
    if ("inc_sc" %in% names(tb) && any(!is.na(tb$inc_sc))) {
      p <- p %>% plotly::add_trace(y = ~inc_sc, name = "Incidência SC (/1.000 NV)", type = "scatter", mode = "lines+markers",
                                   yaxis = "y2", line = list(color = "#BF0413"), marker = list(color = "#BF0413"))
    }
    p %>% plotly::layout(barmode = "group", xaxis = list(title = "", dtick = 1), yaxis = list(title = "Casos"),
                         yaxis2 = list(title = "por 1.000 NV", overlaying = "y", side = "right", showgrid = FALSE),
                         legend = list(orientation = "h"))
  })
  
  output$ep_serie_tab <- renderDT({
    tb <- serie_anual()
    shiny::validate(shiny::need(!is.null(tb), "Bases do SINAN não carregadas."))
    tb <- tb %>% dplyr::rename(Ano = ano, `Sífilis em gestante` = SG, `Sífilis congênita` = SC, `Razão SC/SG` = razao, `% evitabilidade` = evitab)
    if ("nv" %in% names(tb)) tb <- tb %>% dplyr::rename(`Nascidos vivos` = nv, `Taxa detecção SG` = taxa_sg, `Incidência SC` = inc_sc)
    datatable(tb, rownames = FALSE, extensions = "Buttons",
              options = list(dom = "Bt", buttons = c("copy", "excel"), pageLength = 50))
  })
  
  output$ep_serie_ra <- renderPlotly({
    shiny::validate(sem_base(BASE_SG, "SIFGENET"))
    agr <- if (identical(input$ep_serie_agravo, "Sífilis congênita")) sc_todos() else sg_todos()
    shiny::validate(shiny::need(!is.null(agr) && nrow(agr) > 0, "Sem dados."))
    tb <- dplyr::count(agr, ano, ra)
    plotly::plot_ly(tb, x = ~ano, y = ~n, color = ~ra, type = "scatter", mode = "lines+markers") %>%
      plotly::layout(xaxis = list(title = "", dtick = 1), yaxis = list(title = "Casos"), legend = list(orientation = "h"))
  })
  
  ### ---------------------------------------------------------------
  ### 14.20 — Diagrama de controle (mensal)
  ### ---------------------------------------------------------------
  base_diagrama <- reactive({
    if (identical(input$ep_diag_agravo, "Sífilis congênita")) sc_todos() else sg_todos()
  })
  
  observe({
    b <- base_diagrama(); a <- ep_ano_sel()
    anos <- if (is.null(b)) integer(0) else sort(unique(b$ano[b$ano < a]), decreasing = TRUE)
    padrao <- head(setdiff(anos, c(2020L, 2021L)), 5)      # 5 anos anteriores, sem os anos da pandemia
    updateSelectizeInput(session, "ep_diag_ref", choices = anos, selected = padrao)
  })
  
  diagrama <- reactive({
    calc_diagrama(base_diagrama(), ep_ano_sel(), suppressWarnings(as.integer(input$ep_diag_ref)))
  })
  
  output$ep_diag_graf <- renderPlotly({
    d <- diagrama()
    shiny::validate(shiny::need(!is.null(d), "Escolha ao menos um ano de referência (e verifique se a base foi carregada)."))
    d$mes_n <- factor(MESES_ABR[d$mes], levels = MESES_ABR)
    plotly::plot_ly(d, x = ~mes_n) %>%
      plotly::add_ribbons(ymin = ~q1, ymax = ~q3, name = "Faixa esperada (Q1–Q3)",
                          fillcolor = "rgba(107,174,214,0.35)", line = list(color = "transparent")) %>%
      plotly::add_lines(y = ~mediana, name = "Mediana", line = list(color = "#1f78b4")) %>%
      plotly::add_lines(y = ~lsc, name = "Limite superior (média + 1,96 DP)", line = list(color = "#33a02c", dash = "dash")) %>%
      plotly::add_trace(y = ~atual, name = paste("Ano", ep_ano_sel()), type = "scatter", mode = "lines+markers",
                        line = list(color = "#d62728"), marker = list(color = "#d62728", size = 8)) %>%
      plotly::layout(xaxis = list(title = ""), yaxis = list(title = "Casos no mês"), legend = list(orientation = "h"))
  })
  
  output$ep_diag_tab <- renderDT({
    d <- diagrama()
    shiny::validate(shiny::need(!is.null(d), ""))
    tb <- d %>% dplyr::transmute(`Mês` = MESES_ABR[mes], Mediana = mediana, Q1 = q1, Q3 = q3,
                                 `Limite superior` = round(lsc, 1), `Ano selecionado` = atual, `Situação` = situacao)
    datatable(tb, rownames = FALSE, options = list(dom = "t", pageLength = 12, ordering = FALSE)) %>%
      formatStyle("Situação", color = styleEqual(c("Acima do limite superior", "Zona de alerta (acima do Q3)", "Esperado"),
                                                 c("#BF0413", "#B45309", "#1B7F3B")), fontWeight = "bold")
  })
  
  ### ---------------------------------------------------------------
  ### 14.21 — Mapas de calor (geográfico e RA x mês)
  ### ---------------------------------------------------------------
  base_mapa <- reactive({
    ag <- input$ep_mapa_agravo %||% "Sífilis em gestante"
    b <- if (ag == "Sífilis congênita") sc_ano() else sg_ano()
    if (isTRUE(input$ep_mapa_todos_anos)) b <- if (ag == "Sífilis congênita") sc_todos() else sg_todos()
    b
  })
  
  # casos acompanhados no painel, contados por UBS de referência
  base_mapa_ubs <- reactive({
    df <- dados()
    if (!nrow(df) || is.null(UBS_COORD) || !nrow(UBS_COORD)) return(NULL)
    ano_ref <- dplyr::coalesce(as.numeric(format(as_date_or_na(df$data_diagnostico), "%Y")), as.numeric(df$ano))
    if (!isTRUE(input$ep_mapa_todos_anos)) df <- df[ano_ref %in% ep_ano_sel(), , drop = FALSE]
    if (identical(input$ep_mapa_agravo, "Sífilis congênita")) df <- df[df$desfecho_rn %in% "Sífilis Congênita", , drop = FALSE]
    if (!nrow(df)) return(NULL)
    tb <- df %>% dplyr::mutate(chave = chave_ubs(ubs)) %>% dplyr::count(chave, name = "casos")
    UBS_COORD %>% dplyr::inner_join(tb, by = "chave")
  })
  
  output$ep_mapa_info <- renderUI({
    u <- base_mapa_ubs()
    n <- if (is.null(u)) 0 else sum(u$casos)
    tags$div(class = "aviso aviso-azul", icon("location-dot"),
             sprintf(" %d caso(s) no mapa, pela UBS de referência (as fichas do SINAN não têm coordenada da residência).", n))
  })
  
  output$ep_mapa <- leaflet::renderLeaflet({
    u <- base_mapa_ubs()
    m <- leaflet::leaflet() %>% leaflet::addTiles() %>%
      leaflet::setView(lng = -47.72, lat = -15.62, zoom = 11)
    if (!is.null(UBS_COORD) && nrow(UBS_COORD)) {
      m <- m %>% leaflet::addCircleMarkers(data = UBS_COORD, lng = ~long, lat = ~lat, radius = 4,
                                           color = "#0D1F3C", fillOpacity = 0.9, stroke = FALSE,
                                           label = ~paste0(UBS, " (", GSAP, ")"), group = "UBS")
    }
    if (is.null(u) || !nrow(u)) return(m)
    m %>%
      leaflet.extras::addHeatmap(data = u, lng = ~long, lat = ~lat, intensity = ~casos,
                                 blur = 25, radius = 30, max = max(u$casos), group = "Mapa de calor") %>%
      leaflet::addCircleMarkers(data = u, lng = ~long, lat = ~lat, radius = ~pmin(6 + 2 * sqrt(casos), 30),
                                color = "#BF0413", fillOpacity = 0.45, stroke = FALSE,
                                label = ~paste0(UBS, ": ", casos, " caso(s)"), group = "Casos por UBS") %>%
      leaflet::addLayersControl(overlayGroups = c("Mapa de calor", "Casos por UBS", "UBS"),
                                options = leaflet::layersControlOptions(collapsed = FALSE))
  })
  
  
  
  output$ep_calor_ra_mes <- renderPlotly({
    ag <- input$ep_mapa_agravo %||% "Sífilis em gestante"
    b <- if (ag == "Sífilis congênita") sc_todos() else sg_todos()
    shiny::validate(shiny::need(!is.null(b) && nrow(b) > 0, "Sem dados."))
    b <- b[b$ano == ep_ano_sel(), , drop = FALSE]
    shiny::validate(shiny::need(nrow(b) > 0, "Sem casos no ano selecionado."))
    tb <- tidyr::complete(dplyr::count(b, ra, mes), ra, mes = 1:12, fill = list(n = 0))
    z <- tidyr::pivot_wider(tb, names_from = mes, values_from = n)
    mat <- as.matrix(z[, as.character(1:12)])
    plotly::plot_ly(x = MESES_ABR, y = z$ra, z = mat, type = "heatmap",
                    colorscale = list(c(0, "#FFFFFF"), c(0.4, "#E2C06D"), c(1, "#BF0413")),
                    text = mat, texttemplate = "%{text}", hovertemplate = "%{y} — %{x}: %{z} casos<extra></extra>") %>%
      plotly::layout(xaxis = list(title = ""), yaxis = list(title = ""))
  })
  
  output$ep_calor_ano_mes <- renderPlotly({
    ag <- input$ep_mapa_agravo %||% "Sífilis em gestante"
    b <- if (ag == "Sífilis congênita") sc_todos() else sg_todos()
    shiny::validate(shiny::need(!is.null(b) && nrow(b) > 0, "Sem dados."))
    tb <- tidyr::complete(dplyr::count(b, ano, mes), ano, mes = 1:12, fill = list(n = 0))
    z <- tidyr::pivot_wider(tb, names_from = mes, values_from = n) %>% dplyr::arrange(ano)
    mat <- as.matrix(z[, as.character(1:12)])
    plotly::plot_ly(x = MESES_ABR, y = as.character(z$ano), z = mat, type = "heatmap",
                    colorscale = list(c(0, "#FFFFFF"), c(0.4, "#E2C06D"), c(1, "#0D1F3C")),
                    text = mat, texttemplate = "%{text}", hovertemplate = "%{y} — %{x}: %{z} casos<extra></extra>") %>%
      plotly::layout(xaxis = list(title = ""), yaxis = list(title = "", type = "category"))
  })
  
  ### ---------------------------------------------------------------
  ### 14.22 — Qualidade do dado (completude, oportunidade, duplicidades)
  ### ---------------------------------------------------------------
  completude <- function(df_bruto, campos, base_nome) {
    if (is.null(df_bruto) || !nrow(df_bruto)) return(NULL)
    df <- filtrar_norte(df_bruto)
    ano_ref <- format(dplyr::coalesce(para_data(pega_col(df, c("DT_DIAG", "DT_DIAGN"))),
                                      para_data(pega_col(df, "DT_NOTIFIC"))), "%Y")
    df <- df[ano_ref %in% as.character(ep_ano_sel()), , drop = FALSE]
    if (!nrow(df)) return(NULL)
    dplyr::bind_rows(lapply(names(campos), function(rot) {
      nm <- intersect(campos[[rot]], names(df))
      if (!length(nm)) return(tibble::tibble(Base = base_nome, Campo = rot, Coluna = "não encontrada",
                                             `% preenchido` = NA_real_, `% preenchido e não ignorado` = NA_real_))
      x <- trimws(as.character(df[[nm[1]]]))
      pre <- !is.na(x) & x != ""
      tibble::tibble(Base = base_nome, Campo = rot, Coluna = nm[1],
                     `% preenchido` = round(100 * mean(pre), 1),
                     `% preenchido e não ignorado` = round(100 * mean(pre & !x %in% c("9", "99", "4999")), 1))
    }))
  }
  
  bruto_sg <- reactive(BRUTO_SG)
  bruto_sc <- reactive(BRUTO_SC)
  
  output$ep_completude <- renderDT({
    campos_sg <- list("Data do diagnóstico" = CAMPOS_SG$diag, "Idade" = CAMPOS_SG$idade, "Raça/cor" = CAMPOS_SG$raca,
                      "Escolaridade" = CAMPOS_SG$escol, "Idade gestacional" = CAMPOS_SG$tri,
                      "Classificação clínica" = CAMPOS_SG$classe, "Esquema de tratamento" = CAMPOS_SG$esquema,
                      "Parceiro tratado" = CAMPOS_SG$parceiro, "Bairro" = "NM_BAIRRO",
                      "Coordenada (ID_GEO1)" = CAMPOS_SG$geo1)
    campos_sc <- list("Data do diagnóstico" = CAMPOS_SC$diag, "Pré-natal" = CAMPOS_SC$prenatal,
                      "Momento do diagnóstico materno" = CAMPOS_SC$momento, "Esquema de tratamento materno" = CAMPOS_SC$trat_mae,
                      "Parceiro tratado" = CAMPOS_SC$parceiro, "Evolução" = CAMPOS_SC$evolucao,
                      "Diagnóstico final" = CAMPOS_SC$dfin, "Nome da mãe" = CAMPOS_SC$mae)
    tb <- dplyr::bind_rows(completude(bruto_sg(), campos_sg, "Gestante (SIFGENET)"),
                           completude(bruto_sc(), campos_sc, "Congênita (SIFICNET)"))
    shiny::validate(shiny::need(nrow(tb) > 0, "Sem dados para o ano selecionado."))
    datatable(tb, rownames = FALSE, options = list(dom = "t", pageLength = 50)) %>%
      formatStyle("% preenchido e não ignorado",
                  background = styleInterval(c(70, 90), c("#FDECEC", "#FFF7E0", "#E8F5EC")))
  })
  
  output$ep_oportunidade <- renderPlotly({
    shiny::validate(sem_base(BASE_SG, "SIFGENET"))
    b <- sg_todos(); b <- b[!is.na(b$oport_dias) & b$oport_dias >= 0, , drop = FALSE]
    shiny::validate(shiny::need(nrow(b) > 0, "Sem datas de diagnóstico e notificação."))
    tb <- b %>% dplyr::group_by(ano) %>%
      dplyr::summarise(`% em até 7 dias` = round(100 * mean(oport_dias <= 7), 1),
                       `Mediana (dias)` = stats::median(oport_dias), .groups = "drop")
    plotly::plot_ly(tb, x = ~ano, y = ~`% em até 7 dias`, type = "bar", marker = list(color = "#0D1F3C"),
                    text = ~paste0(`% em até 7 dias`, "% | mediana ", `Mediana (dias)`, " dias"), textposition = "outside") %>%
      plotly::layout(xaxis = list(title = "", dtick = 1), yaxis = list(title = "% notificadas em até 7 dias", range = c(0, 110)))
  })
  
  output$ep_duplicidades <- renderDT({
    shiny::validate(sem_base(BASE_SG, "SIFGENET"))
    b <- sg_ano()
    dup <- b %>% dplyr::filter(nzchar(nome)) %>% dplyr::group_by(nome, dt_nasc) %>%
      dplyr::filter(dplyr::n() > 1) %>%
      dplyr::summarise(`Notificações` = paste(NU_NOTIFIC, collapse = ", "),
                       `Datas de diagnóstico` = paste(format(dt_diag, "%d/%m/%Y"), collapse = ", "),
                       n = dplyr::n(), .groups = "drop") %>%
      dplyr::transmute(`Nascimento` = format(dt_nasc, "%d/%m/%Y"), `Nº de fichas` = n, `Notificações`, `Datas de diagnóstico`)
    shiny::validate(shiny::need(nrow(dup) > 0, "Nenhuma possível duplicidade (mesmo nome e data de nascimento) no ano."))
    datatable(dup, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$ep_sc_sem_sg <- renderDT({
    shiny::validate(sem_base(BASE_SC, "SIFICNET"))
    sc <- sc_ano()
    nomes_sg <- if (is.null(BASE_SG)) character(0) else BASE_SG$nome[nzchar(BASE_SG$nome)]
    tb <- sc[!nzchar(sc$mae) | !sc$mae %in% nomes_sg, , drop = FALSE] %>%
      dplyr::transmute(`Notificação SC` = NU_NOTIFIC, `Diagnóstico` = format(dt_diag, "%d/%m/%Y"), RA = ra,
                       `Pré-natal` = prenatal, `Momento do diagnóstico materno` = momento_diag_mae,
                       `Nome da mãe preenchido` = ifelse(nzchar(mae), "Sim", "Não"))
    shiny::validate(shiny::need(nrow(tb) > 0, "Todos os casos de SC do ano têm a mãe notificada como SG."))
    datatable(tb, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  output$ep_colunas <- renderUI({
    tags$div(style = "font-size:12px;",
             tags$p(tags$b("SIFGENET: "), if (length(COLUNAS_SG)) paste(COLUNAS_SG, collapse = ", ") else "não carregado"),
             tags$p(tags$b("SIFICNET: "), if (length(COLUNAS_SC)) paste(COLUNAS_SC, collapse = ", ") else "não carregado"))
  })
  
  ### ---------------------------------------------------------------
  ### 14.23 — Boletim epidemiológico automático (HTML)
  ### ---------------------------------------------------------------
  boletim_html <- reactive({
    a      <- ep_ano_sel()
    ra_sel <- input$ep_ra %||% "Todas"
    local  <- if (ra_sel == "Todas") "Região de Saúde Norte" else paste("RA", ra_sel)
    hoje   <- Sys.Date()
    parcial <- a == as.integer(format(hoje, "%Y"))
    sg  <- sg_ano();   sc  <- sc_ano()
    sgT <- sg_todos(); scT <- sc_todos()
    sg0 <- if (is.null(sg)) data.frame(ra = character()) else sg
    sc0 <- if (is.null(sc)) data.frame(ra = character()) else sc
    n_sg <- nrow(sg0); n_sc <- nrow(sc0)
    ind  <- indicadores_ep()
    pega <- function(nm) { v <- if (is.null(ind)) NULL else ind$valor[ind$indicador == nm]; if (!length(v)) NA_real_ else v[1] }
    arqs <- c(achar_bases(NOME_SIFGENET), achar_bases(NOME_SIFICNET))
    data_extr <- if (length(arqs)) format(max(file.mtime(arqs)), "%d/%m/%Y") else "—"
    
    # ---- numeração automática de gráficos e tabelas
    ng <- 0; nt <- 0
    prox <- function() paste0("(Gráfico ", ng + 1, ")")
    graf <- function(p, titulo, w = 7.5, h = 3.4) {
      ng <<- ng + 1
      paste0("<figure><figcaption><b>Gráfico ", ng, ".</b> ", titulo, "</figcaption>",
             "<img src='", img_base64(p, w, h), "'>",
             "<p class='fonte'>Fonte: Sinan/NVEPI Norte. Dados provisórios, sujeitos a alteração, extraídos em ", data_extr, ".</p></figure>")
    }
    tab <- function(df, titulo) {
      nt <<- nt + 1
      paste0("<p class='legenda'><b>Tabela ", nt, ".</b> ", titulo, "</p>", tabela_html(df),
             "<p class='fonte'>Fonte: Sinan e SINASC. Dados provisórios, sujeitos a alteração, extraídos em ", data_extr, ".</p>")
    }
    bloco <- function(b, v, rotulo, titulo_graf, cor = COR_AZUL) {
      tb <- distrib(b, v)
      ref <- prox(); g <- graf(g_dist(tb, cor), titulo_graf, 7, 2.6)
      paste0("<p>", frase_distrib(tb, rotulo), " ", ref, ".</p>", g)
    }
    
    # ---- nascidos vivos
    nv_ano <- function(ano) {
      if (is.null(BASE_NV)) return(NA_real_)
      x <- BASE_NV[BASE_NV$ano == ano, , drop = FALSE]
      if (ra_sel != "Todas") x <- x[toupper(x$ra) == toupper(ra_sel), , drop = FALSE]
      if (!nrow(x)) NA_real_ else sum(x$nv)
    }
    taxa <- function(n, nv) if (is.na(nv) || nv == 0) NA_real_ else 1000 * n / nv
    nv_a <- nv_ano(a)
    n_sg_ant <- if (is.null(sgT)) NA else sum(sgT$ano == a - 1)
    n_sc_ant <- if (is.null(scT)) NA else sum(scT$ano == a - 1)
    evit <- if (n_sg > 0) 100 * (1 - n_sc / n_sg) else NA_real_
    
    # ================= 1. Destaques
    destaques <- c(
      paste0("<b>", n_sg, "</b> casos de sífilis em gestante notificados em ", a,
             if (!is.na(nv_a)) paste0(" — coeficiente de detecção de <b>", num_br(taxa(n_sg, nv_a)), " por 1.000 nascidos vivos</b>") else "",
             frase_var(n_sg, n_sg_ant, a - 1), "."),
      paste0("<b>", n_sc, "</b> casos de sífilis congênita",
             if (!is.na(nv_a)) paste0(" — incidência de <b>", num_br(taxa(n_sc, nv_a)), " por 1.000 nascidos vivos</b> (meta de eliminação: ≤ 0,5)") else "",
             frase_var(n_sc, n_sc_ant, a - 1), "."),
      if (!is.na(evit)) paste0("Taxa de evitabilidade da sífilis congênita de <b>", num_br(evit), "%</b>: ",
                               num_br(100 - evit), "% dos casos potenciais não foram evitados."),
      paste0("<b>", num_br(pega("Diagnóstico no 3º trimestre")), "%</b> das gestantes foram diagnosticadas no 3º trimestre e <b>",
             num_br(pega("Parceria tratada")), "%</b> tiveram a parceria tratada.")
    )
    
    # ================= 3. Sífilis em gestante
    ras <- sort(unique(c(RA_NORTE, sg0$ra, sc0$ra)))
    if (ra_sel != "Todas") ras <- ra_sel
    nv_r <- function(r) {
      if (is.null(BASE_NV)) return(NA_real_)
      x <- BASE_NV$nv[BASE_NV$ano == a & toupper(BASE_NV$ra) == toupper(r)]
      if (!length(x)) NA_real_ else sum(x)
    }
    tb_ra <- data.frame(ra = ras, sg = vapply(ras, function(r) sum(sg0$ra == r), numeric(1)),
                        sc = vapply(ras, function(r) sum(sc0$ra == r), numeric(1)),
                        nv = vapply(ras, nv_r, numeric(1)), stringsAsFactors = FALSE)
    tb_ra <- rbind(tb_ra, data.frame(ra = local, sg = sum(tb_ra$sg), sc = sum(tb_ra$sc),
                                     nv = if (all(is.na(tb_ra$nv))) NA else sum(tb_ra$nv, na.rm = TRUE)))
    tb_ra$coef <- mapply(taxa, tb_ra$sg, tb_ra$nv)
    tb_ra$inc  <- mapply(taxa, tb_ra$sc, tb_ra$nv)
    tb_ra$evit <- ifelse(tb_ra$sg > 0, 100 * (1 - tb_ra$sc / tb_ra$sg), NA)
    tab_ra <- data.frame(
      `RA de residência` = tb_ra$ra, `Sífilis em gestante (n)` = tb_ra$sg,
      `Coef. detecção (/1.000 NV)` = num_br(tb_ra$coef), `Sífilis congênita (n)` = tb_ra$sc,
      `Incidência SC (/1.000 NV)` = num_br(tb_ra$inc), `% evitabilidade` = num_br(tb_ra$evit),
      `Nascidos vivos` = ifelse(is.na(tb_ra$nv), "—", format(tb_ra$nv, big.mark = ".")),
      check.names = FALSE)
    maior_ra <- tb_ra[tb_ra$ra != local & !is.na(tb_ra$coef), , drop = FALSE]
    maior_ra <- if (nrow(maior_ra)) maior_ra[which.max(maior_ra$coef), ] else NULL
    
    st <- serie_anual()
    g_serie <- ""
    if (!is.null(st) && nrow(st)) {
      ref_s <- prox()
      if ("inc_sc" %in% names(st) && any(!is.na(st$inc_sc))) {
        longo <- rbind(data.frame(ano = st$ano, v = st$taxa_sg, ind = "Detecção de sífilis em gestante"),
                       data.frame(ano = st$ano, v = st$inc_sc, ind = "Incidência de sífilis congênita"))
        p <- ggplot2::ggplot(longo, ggplot2::aes(factor(ano), v, color = ind, group = ind)) +
          ggplot2::geom_line(linewidth = 1) + ggplot2::geom_point(size = 2) +
          ggplot2::geom_text(ggplot2::aes(label = num_br(v)), vjust = -0.8, size = 3, show.legend = FALSE) +
          ggplot2::scale_color_manual(values = c(COR_AZUL, COR_VERMELHO)) +
          ggplot2::labs(x = NULL, y = "por 1.000 nascidos vivos", color = NULL) + tema_sds()
        g_serie <- paste0("<p>A série histórica mostra a evolução do coeficiente de detecção de sífilis em gestante e da incidência ",
                          "de sífilis congênita por 1.000 nascidos vivos ", ref_s, ".</p>",
                          graf(p, paste0("Coeficiente de detecção de sífilis em gestante e incidência de sífilis congênita (por 1.000 nascidos vivos), ", local, ", ", min(st$ano), " a ", max(st$ano), ".")))
      } else {
        longo <- rbind(data.frame(ano = st$ano, v = st$SG, ind = "Sífilis em gestante"),
                       data.frame(ano = st$ano, v = st$SC, ind = "Sífilis congênita"))
        p <- ggplot2::ggplot(longo, ggplot2::aes(factor(ano), v, fill = ind)) +
          ggplot2::geom_col(position = "dodge") +
          ggplot2::geom_text(ggplot2::aes(label = v), position = ggplot2::position_dodge(0.9), vjust = -0.3, size = 3) +
          ggplot2::scale_fill_manual(values = c(COR_DOURADO, COR_AZUL)) +
          ggplot2::labs(x = NULL, y = "Casos", fill = NULL) + tema_sds()
        g_serie <- paste0("<p>A série histórica de casos notificados está apresentada a seguir ", ref_s, ".</p>",
                          graf(p, paste0("Casos notificados de sífilis em gestante e sífilis congênita, ", local, ", ", min(st$ano), " a ", max(st$ano), ".")))
      }
    }
    
    d <- tryCatch(calc_diagrama(sgT, a, head(setdiff(sort(unique(sgT$ano[sgT$ano < a]), decreasing = TRUE), c(2020L, 2021L)), 5)),
                  error = function(e) NULL)
    g_diag <- ""
    if (!is.null(d)) {
      d$m <- factor(MESES_ABR[d$mes], levels = MESES_ABR)
      acima <- d$m[d$situacao == "Acima do limite superior"]
      ref_d <- prox()
      p <- ggplot2::ggplot(d, ggplot2::aes(m, group = 1)) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = q1, ymax = q3), fill = "#6baed6", alpha = .35) +
        ggplot2::geom_line(ggplot2::aes(y = mediana), color = "#1f78b4") +
        ggplot2::geom_line(ggplot2::aes(y = lsc), color = "#33a02c", linetype = "dashed") +
        ggplot2::geom_line(ggplot2::aes(y = atual), color = "#d62728", na.rm = TRUE) +
        ggplot2::geom_point(ggplot2::aes(y = atual), color = "#d62728", na.rm = TRUE) +
        ggplot2::labs(x = NULL, y = "Casos no mês",
                      subtitle = "Faixa azul: Q1–Q3 | azul: mediana | verde tracejado: limite superior | vermelho: ano analisado") + tema_sds()
      g_diag <- paste0("<p>No diagrama de controle, os casos mensais de ", a, " são comparados com o padrão esperado dos anos anteriores ",
                       "(excluídos 2020 e 2021) ", ref_d, ". ",
                       if (length(acima)) paste0("Os meses de <b>", paste(acima, collapse = ", "), "</b> ficaram acima do limite superior. ")
                       else "Nenhum mês ficou acima do limite superior. ",
                       "Na sífilis, aumentos podem refletir também maior testagem e notificação, e não apenas mais transmissão.</p>",
                       graf(p, paste0("Diagrama de controle da sífilis em gestante, ", local, ", ", a, ".")))
    }
    
    sec_sg <- paste0(
      "<h2>3. Cenário epidemiológico da sífilis em gestante</h2>",
      "<p>Em ", a, if (parcial) paste0(" (até ", format(hoje, "%d/%m/%Y"), ")") else "", ", foram notificados <b>", n_sg,
      "</b> casos de sífilis em gestante residentes na ", local,
      if (!is.na(nv_a)) paste0(", com coeficiente de detecção de <b>", num_br(taxa(n_sg, nv_a)), " casos por 1.000 nascidos vivos</b>") else "",
      frase_var(n_sg, n_sg_ant, a - 1), ".",
      if (!is.null(maior_ra) && ra_sel == "Todas") paste0(" A RA com maior coeficiente de detecção foi <b>", maior_ra$ra, "</b> (",
                                                          num_br(maior_ra$coef), " por 1.000 NV)") else "",
      " (Tabela ", nt + 1, ").</p>",
      tab(tab_ra, paste0("Casos e coeficientes de sífilis em gestante e sífilis congênita, segundo RA de residência, ", local, ", ", a, ".")),
      g_serie, g_diag,
      "<h3>Perfil das gestantes</h3>",
      bloco(sg, "faixa", "faixa etária", paste0("Proporção de casos de sífilis em gestante, segundo faixa etária, ", local, ", ", a, ".")),
      bloco(sg, "raca", "raça/cor", paste0("Proporção de casos de sífilis em gestante, segundo raça/cor, ", local, ", ", a, "."), COR_DOURADO),
      bloco(sg, "escolaridade", "escolaridade", paste0("Proporção de casos de sífilis em gestante, segundo escolaridade, ", local, ", ", a, ".")),
      "<h3>Diagnóstico e tratamento</h3>",
      bloco(sg, "trimestre", "idade gestacional no diagnóstico", paste0("Proporção de casos de sífilis em gestante, segundo trimestre do diagnóstico, ", local, ", ", a, "."), COR_DOURADO),
      "<p class='nota'>O diagnóstico no 1º trimestre permite iniciar o tratamento a tempo. O diagnóstico no 3º trimestre aumenta o risco de o tratamento começar a menos de 30 dias do parto.</p>",
      bloco(sg, "classificacao", "classificação clínica", paste0("Proporção de casos de sífilis em gestante, segundo classificação clínica, ", local, ", ", a, ".")),
      bloco(sg, "esquema", "esquema de tratamento prescrito", paste0("Proporção de casos de sífilis em gestante, segundo esquema de tratamento, ", local, ", ", a, "."), COR_DOURADO),
      bloco(sg, "parceiro", "tratamento da parceria", paste0("Proporção de casos de sífilis em gestante, segundo tratamento da parceria, ", local, ", ", a, "."))
    )
    
    # ================= 4. Transmissão vertical e evitabilidade
    tb_ev <- tb_ra[tb_ra$ra != local & !is.na(tb_ra$evit), , drop = FALSE]
    g_ev <- ""
    if (nrow(tb_ev) && ra_sel == "Todas") {
      ref_e <- prox()
      p <- ggplot2::ggplot(tb_ev, ggplot2::aes(reorder(ra, evit), evit)) +
        ggplot2::geom_col(fill = COR_AZUL) +
        ggplot2::geom_hline(yintercept = evit, linetype = "dashed", color = COR_VERMELHO) +
        ggplot2::geom_text(ggplot2::aes(label = num_br(evit)), hjust = -0.1, size = 3.2) +
        ggplot2::coord_flip() + ggplot2::expand_limits(y = 110) +
        ggplot2::labs(x = NULL, y = "% de evitabilidade", subtitle = "Linha vermelha: Região Norte") + tema_sds()
      g_ev <- paste0("<p>A distribuição por RA está a seguir ", ref_e, ".</p>",
                     graf(p, paste0("Taxa de evitabilidade da sífilis congênita, segundo RA de residência, ", local, ", ", a, "."), 7, 2.8))
    }
    sec_tv <- paste0(
      "<h2>4. Transmissão vertical da sífilis</h2>",
      "<p>A sífilis congênita é prevenível quando a gestante é diagnosticada e recebe tratamento adequado em tempo oportuno. ",
      "Para o monitoramento, usa-se o Indicador 11 do PQA-VS (percentual de casos de sífilis congênita em relação ao total de casos de ",
      "sífilis em gestante) e a taxa de evitabilidade: <i>% de evitabilidade = 1 − (casos de sífilis congênita ÷ casos de sífilis em gestante)</i>.</p>",
      "<p>Em ", a, ", a razão foi de <b>", num_br(if (n_sg > 0) 100 * n_sc / n_sg else NA), "%</b> e a taxa de evitabilidade foi de <b>",
      num_br(evit), "%</b>", if (!is.na(evit)) paste0(": ", num_br(100 - evit), "% dos casos de sífilis congênita poderiam ter sido evitados com a ",
                                                      "melhoria do pré-natal e da atenção à gestante e ao binômio") else "",
      ". Como referência, a Região Norte teve 76,7% em 2024 e o DF, 74,8% (Boletim Epidemiológico SES-DF, out/2025).</p>",
      g_ev
    )
    
    # ================= 5. Sífilis congênita
    obitos <- if (n_sc) sum(sc0$evolucao == "Óbito por sífilis congênita") else 0
    abort  <- if (n_sc) sum(sc0$diag_final == "Aborto por sífilis") else 0
    natim  <- if (n_sc) sum(sc0$diag_final == "Natimorto por sífilis") else 0
    sec_sc <- paste0(
      "<h2>5. Cenário epidemiológico da sífilis congênita</h2>",
      "<p>Em ", a, ", foram notificados <b>", n_sc, "</b> casos de sífilis congênita",
      if (!is.na(nv_a)) paste0(", com incidência de <b>", num_br(taxa(n_sc, nv_a)), " por 1.000 nascidos vivos</b> (meta de eliminação ≤ 0,5)") else "",
      frase_var(n_sc, n_sc_ant, a - 1), ". Foram registrados <b>", abort, "</b> aborto(s) e <b>", natim,
      "</b> natimorto(s) por sífilis e <b>", obitos, "</b> óbito(s) por sífilis congênita.</p>",
      if (n_sc) paste0(
        bloco(sc, "prenatal", "realização de pré-natal pela mãe", paste0("Proporção de casos de sífilis congênita, segundo realização de pré-natal, ", local, ", ", a, ".")),
        bloco(sc, "momento_diag_mae", "momento do diagnóstico materno", paste0("Proporção de casos de sífilis congênita, segundo momento do diagnóstico materno, ", local, ", ", a, "."), COR_DOURADO),
        bloco(sc, "trat_mae", "esquema de tratamento materno", paste0("Proporção de casos de sífilis congênita, segundo tratamento materno, ", local, ", ", a, ".")),
        bloco(sc, "parceiro", "tratamento da parceria da mãe", paste0("Proporção de casos de sífilis congênita, segundo tratamento da parceria, ", local, ", ", a, "."), COR_DOURADO),
        bloco(sc, "diag_final", "classificação final", paste0("Proporção de casos de sífilis congênita, segundo classificação final, ", local, ", ", a, "."), COR_VERMELHO)
      ) else "<p class='nota'>Sem casos de sífilis congênita no período.</p>"
    )
    
    # ================= 6. Indicadores e metas
    ind_tab <- if (is.null(ind)) NULL else data.frame(
      Grupo = ind$grupo, Indicador = ind$indicador,
      Valor = ifelse(is.na(ind$valor), "—", paste(num_br(ind$valor), ind$unidade)),
      Meta = ifelse(is.na(ind$meta), "", paste0(ifelse(ind$sentido == "maior", "≥ ", "≤ "), num_br(ind$meta))),
      `Situação` = ind$situacao, check.names = FALSE)
    sec_ind <- paste0("<h2>6. Indicadores e metas</h2>",
                      "<p>Metas do Plano Distrital de Resposta Intensificada à Sífilis Congênita (eliminação da transmissão vertical).</p>",
                      tab(ind_tab, paste0("Indicadores de sífilis em gestante e sífilis congênita, ", local, ", ", a, ".")))
    
    # ================= 7. Acompanhamento no painel (desfechos e fatores de risco por GSAP)
    sec_ac <- ""
    fb <- tryCatch(falhas_base(), error = function(e) NULL)
    if (!is.null(fb) && nrow(fb)) {
      fb <- fb[!eh_fora_area(fb$ra) & fb$ano %in% a, , drop = FALSE]
      if (nrow(fb)) {
        fb$gsap <- ifelse(is.na(fb$gsap) | trimws(fb$gsap) == "", "Sem GSAP", fb$gsap)
        r <- fb %>% dplyr::group_by(GSAP = gsap) %>%
          dplyr::summarise(`Casos` = dplyr::n(),
                           `Desfechos (SC, aborto, natimorto)` = sum(n_falhas > 0),
                           `Com fator de risco` = sum(n_fatores > 0),
                           `Trat. inadequado` = sum(`Tratamento inadequado`),
                           `Parceria não tratada` = sum(`Parceria não tratada`),
                           `PN abaixo do mínimo` = sum(`Pré-natal abaixo do mínimo`),
                           `Diag. 3º tri` = sum(`Diagnóstico no 3º trimestre/parto`), .groups = "drop")
        sec_ac <- paste0("<h2>7. Acompanhamento das gestantes por GSAP</h2>",
                         "<p>Casos acompanhados no painel da Sala de Situação. <b>Desfecho</b> (falha): sífilis congênita, aborto ou natimorto. ",
                         "<b>Fatores de risco</b>: situações do cuidado que aumentam a chance de um desfecho.</p>",
                         tab(as.data.frame(r), paste0("Desfechos e fatores de risco das gestantes acompanhadas, segundo GSAP, ", a, ".")))
      }
    }
    n_rec <- if (nzchar(sec_ac)) 8 else 7
    
    css <- paste0(
      "body{font-family:Inter,Segoe UI,Arial,sans-serif;color:#111;max-width:900px;margin:0 auto;padding:0 18px 40px;background:#fff;line-height:1.55;font-size:14px;}",
      ".capa{background:linear-gradient(135deg,#0D1F3C,#0F2550);color:#fff;padding:34px 26px;border-bottom:6px solid #C9A84C;}",
      ".capa .tag{letter-spacing:3px;font-size:13px;color:#E2C06D;margin:0;} .capa h1{margin:6px 0 10px;font-size:30px;line-height:1.2;}",
      ".capa p{margin:2px 0;color:#E8EDF5;} h2{color:#0D1F3C;border-bottom:3px solid #C9A84C;padding-bottom:4px;margin-top:34px;font-size:20px;}",
      "h3{color:#1A3A6B;margin-top:22px;font-size:16px;} p{text-align:justify;}",
      ".destaques{background:#F7F8FA;border-left:5px solid #C9A84C;padding:10px 18px;} .destaques li{margin:6px 0;}",
      "table{border-collapse:collapse;width:100%;font-size:12.5px;margin:6px 0;} th{background:#0D1F3C;color:#fff;text-align:left;padding:6px;}",
      "td{border-bottom:1px solid #E7EBF1;padding:5px 6px;}",
      "figure{margin:14px 0;page-break-inside:avoid;} figcaption,.legenda{font-size:13px;color:#0D1F3C;margin:4px 0;} img{width:100%;}",
      ".fonte{font-size:11px;color:#4B5563;margin:2px 0 0;} .nota{font-size:12px;color:#4B5563;}",
      "@media print{.capa{-webkit-print-color-adjust:exact;print-color-adjust:exact;} h2{page-break-after:avoid;}}")
    
    paste0('<!doctype html><html lang="pt-BR"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">',
           '<title>Boletim Epidemiológico — Sífilis — ', local, ' — ', a, '</title><style>', css, '</style></head><body>',
           '<div class="capa"><p class="tag">BOLETIM EPIDEMIOLÓGICO</p><h1>Sífilis em gestante e sífilis congênita</h1>',
           '<p>', local, ' | ', a, if (parcial) ' (dados parciais)' else '', '</p>',
           '<p>NVEPI — DIRAPS | Sala de Situação de Saúde da Região Norte | Emitido em ', format(hoje, "%d/%m/%Y"), '</p></div>',
           '<h2>Destaques</h2><div class="destaques"><ul>', paste0("<li>", destaques[!is.na(destaques) & nzchar(destaques)], "</li>", collapse = ""), '</ul></div>',
           '<h2>1. Apresentação</h2>',
           '<p>A sífilis é uma infecção sexualmente transmissível curável, causada pela bactéria <i>Treponema pallidum</i>. ',
           'Durante a gestação, pode ser transmitida ao feto (transmissão vertical) em qualquer fase da gravidez, e o risco é maior nas fases ',
           'primária e secundária. A sífilis congênita pode causar aborto, natimorto, prematuridade, malformações e morte neonatal. ',
           'É uma condição evitável: o diagnóstico precoce no pré-natal e o tratamento adequado e oportuno da gestante e da parceria ',
           'interrompem a transmissão.</p>',
           '<p>Este boletim apresenta o cenário da sífilis em gestante e da sífilis congênita na ', local,
           ', para apoiar o planejamento das ações da atenção primária e da vigilância e o Plano Regional de Resposta à Sífilis Congênita.</p>',
           '<h2>2. Levantamento de dados</h2>',
           '<p>Foram analisados os casos de sífilis em gestante (SIFGENET) e de sífilis congênita (SIFICNET) do Sinan, de residentes na ', local,
           ', segundo o ano de diagnóstico (ou de notificação, quando o diagnóstico estava em branco). Os casos de sífilis congênita descartados foram excluídos. ',
           'O denominador das taxas é o número de nascidos vivos de mães residentes (SINASC)',
           if (is.null(BASE_NV)) ' — não disponível neste boletim; as taxas não foram calculadas' else '',
           '. Para 2016 a 2022, os nascidos vivos de Arapoanga foram estimados a partir de Planaltina. ',
           'Os dados são provisórios e sujeitos a alteração', if (parcial) ', e o ano corrente é parcial' else '', '.</p>',
           sec_sg, sec_tv, sec_sc, sec_ind, sec_ac,
           '<h2>', n_rec, '. Recomendações</h2><h3>Às equipes de saúde</h3><ul>',
           '<li>Testar toda gestante para sífilis na 1ª consulta (até 12 semanas), no 3º trimestre (2º teste rápido entre 28 e 32 semanas) e no parto ou aborto.</li>',
           '<li>Iniciar penicilina benzatina na própria UBS logo após o teste reagente, sem esperar o VDRL.</li>',
           '<li>Respeitar o intervalo de 7 a 9 dias entre as doses (NT 14/2023-MS); acima de 9 dias, reiniciar o esquema. Fazer busca ativa a partir do 8º dia.</li>',
           '<li>O tratamento deve começar até 30 dias antes do parto para ser considerado adequado.</li>',
           '<li>Fazer VDRL mensal até o parto, com o mesmo método do diagnóstico, para controle de cura e detecção de reinfecção.</li>',
           '<li>Testar e tratar a parceria sexual (pré-natal do parceiro) e registrar a conduta no e-SUS PEC.</li>',
           '<li>Não presumir cicatriz sorológica sem comprovação documental de tratamento adequado anterior.</li>',
           '<li>Alergia à penicilina: aplicar o checklist de anamnese e, se confirmada, encaminhar para dessensibilização no HRAN.</li>',
           '<li>Notificar a gestante em até 7 dias e acompanhar a criança exposta com VDRL aos 1, 3, 6, 12 e 18 meses.</li></ul>',
           '<h3>À população</h3><ul><li>Procurar a unidade básica de saúde para fazer testes rápidos de sífilis, HIV e hepatites.</li>',
           '<li>Usar preservativo em todas as relações sexuais.</li><li>Gestantes: iniciar o pré-natal o mais cedo possível e levar a parceria às consultas.</li></ul>',
           '<h2>Referências</h2><ul class="nota">',
           '<li>Brasil. Ministério da Saúde. Nota Técnica nº 14/2023 — intervalo entre doses de benzilpenicilina benzatina em gestantes.</li>',
           '<li>Brasil. Ministério da Saúde. Nota Informativa nº 2/2017 — critérios de definição de casos de sífilis.</li>',
           '<li>Distrito Federal. SES-DF. Plano Distrital de Resposta Intensificada à Sífilis Congênita.</li>',
           '<li>Distrito Federal. SES-DF. Boletim Epidemiológico Sífilis, outubro/2025.</li></ul>',
           '<p class="nota">Elaboração: Kamilla Araújo Leite — Sanitarista | NVEPI — DIRAPS Norte. Fonte: Sinan e SINASC, extração de ', data_extr, '.</p>',
           '</body></html>')
  })
  
  observeEvent(input$ep_boletim_previa, {
    output$ep_boletim_frame <- renderUI({
      html <- tryCatch(boletim_html(), error = function(e) paste0("<p>Erro ao montar o boletim: ", conditionMessage(e), "</p>"))
      tags$iframe(srcdoc = html, style = "width:100%; height:1200px; border:1px solid #E7EBF1; border-radius:12px; background:#fff;")
    })
  })
  
  output$ep_boletim_baixar <- downloadHandler(
    filename = function() paste0("boletim_sifilis_", ep_ano_sel(), "_", format(Sys.Date(), "%Y%m%d"), ".html"),
    content = function(file) {
      con <- file(file, open = "w", encoding = "UTF-8"); on.exit(close(con))
      writeLines(boletim_html(), con)
    }
  )
  
  ### ---------------------------------------------------------------
  ### 14.24 — Download dos relatórios
  ### ---------------------------------------------------------------
  # --------- Relatórios
  output$gerar_relatorio <- downloadHandler(
    filename = function() {
      base <- switch(input$relatorio_tipo,
                     "Casos por Período"            = "casos_periodo",
                     "Evolução de Tratamento"       = "evolucao_tratamento",
                     "Resultados de Acompanhamento" = "resultados_acompanhamento",
                     "Informe Sífilis Gestacional e Congênita- NVEPI-Norte" = "informe_gsaps",
                     "Relatório de desfecho por GSAP" = "desfecho_por_gsap",
                     "relatorio_sifilis")
      
      
      ext <- if (identical(input$relatorio_formato, "PDF")) "pdf" else "csv"
      paste0(base, "_", format(Sys.Date(), "%Y%m%d"), ".", ext)
    },
    content = function(file) {
      tipo <- input$relatorio_tipo %||% "Casos por Período"
      
      # Informe GSAPs: apenas a prévia em tela
      if (identical(tipo, "Informe Sífilis Gestacional e Congênita- NVEPI-Norte")) {
        stop("Para o Informe GSAPs, use a 'Visualização Prévia' na tela.")
      }
      
      if (identical(tipo, "Relatório de desfecho por GSAP")) {
        df <- falhas_base()
        df <- df[!eh_fora_area(df$ra) & !is.na(df$data_registro) &
                   df$data_registro >= as.Date(input$relatorio_periodo[1]) &
                   df$data_registro <= as.Date(input$relatorio_periodo[2]), , drop = FALSE]
        df$gsap <- ifelse(is.na(df$gsap) | trimws(df$gsap) == "", "Sem GSAP", df$gsap)
        utils::write.csv(resumo_falhas(df, "gsap"), file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
        return(invisible(NULL))
      }
      
      # Dados para os demais relatórios
      df <- dados() %>%
        dplyr::filter(
          data_registro >= as.Date(input$relatorio_periodo[1]),
          data_registro <= as.Date(input$relatorio_periodo[2])
        )
      
      if (identical(input$relatorio_formato, "PDF")) {
        # Fallback simples: exporta CSV e entrega com extensão .pdf
        tmp <- sub("\\.pdf$", ".csv", file)
        utils::write.csv(df, tmp, row.names = FALSE, na = "")
        file.copy(tmp, file, overwrite = TRUE)
      } else {
        # "Excel" -> CSV
        utils::write.csv(df, file, row.names = FALSE, na = "")
      }
    }
  )
}  


######################################################################
### PASSO 15 — RODAR O PAINEL
######################################################################

shinyApp(ui = ui, server = server)
