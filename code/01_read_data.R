# Originais do TidyTuesday na revisão utilizada pela auditoria.
fontes_copas <- c("worldcups.csv", "wcmatches.csv")
origem_copas <- paste0(
  "https://raw.githubusercontent.com/rfordatascience/tidytuesday/",
  "f422450f6519830f6ce0312e5294e3cf110c72ed/data/2022/2022-11-29"
)

baixar_dados_copas <- function(pasta = file.path("data", "raw")) {
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  for (arquivo in fontes_copas) {
    destino <- file.path(pasta, arquivo)
    if (file.exists(destino)) next

    temporario <- tempfile(tmpdir = pasta)
    tryCatch({
      status <- utils::download.file(paste0(origem_copas, "/", arquivo),
                                     temporario, mode = "wb", quiet = TRUE)
      if (status != 0L || !file.exists(temporario) || file.info(temporario)$size == 0) {
        stop("Falha ao baixar ", arquivo, call. = FALSE)
      }
      # Finaliza o download antes de publicar o CSV no mesmo diretório.
      if (!file.exists(destino) && !file.rename(temporario, destino) && !file.exists(destino)) {
        stop("Não foi possível salvar ", destino, call. = FALSE)
      }
    }, finally = unlink(temporario))
  }
  invisible(pasta)
}

load_world_cup_data <- function(path_raw = file.path("data", "raw")) {
  caminhos <- file.path(path_raw, fontes_copas)
  faltantes <- caminhos[!file.exists(caminhos)]
  if (length(faltantes)) {
    stop("CSV original ausente: ", paste(faltantes, collapse = ", "), call. = FALSE)
  }
  setNames(lapply(caminhos, utils::read.csv, stringsAsFactors = FALSE,
                 fileEncoding = "UTF-8"), tools::file_path_sans_ext(fontes_copas))
}
