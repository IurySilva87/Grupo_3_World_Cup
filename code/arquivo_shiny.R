# Compatibilidade com o atalho anterior do RStudio.
raiz <- if (file.exists("code/01_read_data.R")) "." else ".."
source(file.path(raiz, "app.R"), local = TRUE, chdir = TRUE, encoding = "UTF-8")$value
