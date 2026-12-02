aplicar_correcoes_copa <- function(dados, chaves, ajustes, arquivo) {
  if (anyDuplicated(ajustes[c("chave", "campo")])) {
    stop(arquivo, ": o registro da auditoria contém alterações duplicadas.", call. = FALSE)
  }
  linhas <- match(ajustes$chave, chaves)
  chaves_duplicadas <- unique(chaves[duplicated(chaves)])
  problema <- which(is.na(linhas) | ajustes$chave %in% chaves_duplicadas)
  if (length(problema)) {
    stop(sprintf("%s: chave ausente ou duplicada na auditoria (%s).",
                 arquivo, ajustes$chave[problema[1L]]), call. = FALSE)
  }

  # Valida a base recebida antes de aplicar qualquer mudança.
  campos <- unique(ajustes$campo)
  if (!all(campos %in% names(dados))) {
    stop(sprintf("%s: coluna esperada ausente na base (%s).", arquivo,
                 paste(setdiff(campos, names(dados)), collapse = ", ")), call. = FALSE)
  }
  for (campo in campos) {
    idx <- which(ajustes$campo == campo)
    atual <- as.character(dados[[campo]][linhas[idx]])
    atual[is.na(atual)] <- ""
    divergencia <- which(atual != ajustes$valor_original[idx])
    if (length(divergencia)) {
      i <- divergencia[1L]
      j <- idx[i]
      stop(sprintf("%s: valor inesperado para %s no campo %s. Esperado %s, encontrado %s.",
                   arquivo, ajustes$chave[j], campo,
                   encodeString(ajustes$valor_original[j], quote = '"'),
                   encodeString(atual[i], quote = '"')), call. = FALSE)
    }
  }

  for (campo in campos) {
    idx <- which(ajustes$campo == campo)
    novo <- ajustes$valor_corrigido[idx]
    if (campo == "attendance") {
      novo <- as.integer(novo)
    }
    dados[[campo]][linhas[idx]] <- novo
  }
  dados
}

preparar_dados_copas <- function(raiz = ".", baixar_se_ausente = TRUE) {
  pasta_raw <- file.path(raiz, "data", "raw")
  if (baixar_se_ausente) baixar_dados_copas(pasta_raw)
  dados <- load_world_cup_data(pasta_raw)
  registro <- utils::read.csv(
    file.path(raiz, "data", "conferencia", "registro_correcoes_copas.csv"),
    colClasses = "character", na.strings = NULL, strip.white = FALSE,
    fileEncoding = "UTF-8"
  )
  if (!setequal(unique(registro$arquivo), fontes_copas)) {
    stop("As bases do registro de correções não correspondem às bases esperadas.", call. = FALSE)
  }
  edicoes <- registro[registro$arquivo == "worldcups.csv", ]
  edicoes$chave <- edicoes$ano
  partidas <- registro[registro$arquivo == "wcmatches.csv", ]
  partidas$chave <- with(partidas, paste(ano, data, sub(" x ", "|", registro, fixed = TRUE), sep = "|"))

  dados$worldcups <- aplicar_correcoes_copa(
    dados$worldcups, as.character(dados$worldcups$year), edicoes, "worldcups.csv"
  )
  chaves <- with(dados$wcmatches, paste(year, date, home_team, away_team, sep = "|"))
  dados$wcmatches <- aplicar_correcoes_copa(dados$wcmatches, chaves, partidas, "wcmatches.csv")
  dados$wcmatches$stage <- trimws(as.character(dados$wcmatches$stage))
  dados
}
