traduzir_selecao <- function(x) {
  mapa <- c(
    "Algeria" = "Argélia",
    "USA" = "Estados Unidos",
    "Angola" = "Angola",
    "Argentina" = "Argentina",
    "Australia" = "Austrália",
    "Austria" = "Áustria",
    "Belgium" = "Bélgica",
    "Bolivia" = "Bolívia",
    "Bosnia and Herzegovina" = "Bósnia e Herzegovina",
    "Brazil" = "Brasil",
    "Bulgaria" = "Bulgária",
    "Cameroon" = "Camarões",
    "Canada" = "Canadá",
    "Chile" = "Chile",
    "China PR" = "China",
    "Colombia" = "Colômbia",
    "Costa Rica" = "Costa Rica",
    "Croatia" = "Croácia",
    "Cuba" = "Cuba",
    "Czech Republic" = "República Tcheca",
    "Czechoslovakia" = "Tchecoslováquia",
    "Denmark" = "Dinamarca",
    "Dutch East Indies" = "Índias Orientais Holandesas",
    "Ecuador" = "Equador",
    "Egypt" = "Egito",
    "El Salvador" = "El Salvador",
    "England" = "Inglaterra",
    "France" = "França",
    "Germany" = "Alemanha",
    "East Germany" = "Alemanha Oriental",
    "Germany DR" = "Alemanha Oriental",
    "Ghana" = "Gana",
    "Greece" = "Grécia",
    "Haiti" = "Haiti",
    "Honduras" = "Honduras",
    "Hungary" = "Hungria",
    "Iceland" = "Islândia",
    "Iran" = "Irã",
    "Iraq" = "Iraque",
    "Israel" = "Israel",
    "Italy" = "Itália",
    "Ivory Coast" = "Costa do Marfim",
    "Jamaica" = "Jamaica",
    "Japan" = "Japão",
    "Kuwait" = "Kuwait",
    "Mexico" = "México",
    "Morocco" = "Marrocos",
    "Netherlands" = "Países Baixos",
    "New Zealand" = "Nova Zelândia",
    "Nigeria" = "Nigéria",
    "North Korea" = "Coreia do Norte",
    "Northern Ireland" = "Irlanda do Norte",
    "Norway" = "Noruega",
    "Panama" = "Panamá",
    "Paraguay" = "Paraguai",
    "Peru" = "Peru",
    "Poland" = "Polônia",
    "Portugal" = "Portugal",
    "Republic of Ireland" = "Irlanda",
    "FR Yugoslavia" = "RF da Iugoslávia",
    "Romania" = "Romênia",
    "Russia" = "Rússia",
    "Saudi Arabia" = "Arábia Saudita",
    "Scotland" = "Escócia",
    "Senegal" = "Senegal",
    "Serbia" = "Sérvia",
    "Serbia and Montenegro" = "Sérvia e Montenegro",
    "Slovakia" = "Eslováquia",
    "Slovenia" = "Eslovênia",
    "South Africa" = "África do Sul",
    "South Korea" = "Coreia do Sul",
    "Soviet Union" = "União Soviética",
    "Spain" = "Espanha",
    "Sweden" = "Suécia",
    "Switzerland" = "Suíça",
    "Togo" = "Togo",
    "Trinidad and Tobago" = "Trinidad e Tobago",
    "Tunisia" = "Tunísia",
    "Turkey" = "Turquia",
    "Ukraine" = "Ucrânia",
    "United Arab Emirates" = "Emirados Árabes Unidos",
    "United States" = "Estados Unidos",
    "Uruguay" = "Uruguai",
    "Wales" = "País de Gales",
    "West Germany" = "Alemanha Ocidental",
    "Yugoslavia" = "Iugoslávia",
    "Zaire" = "Zaire"
  )
  out <- unname(mapa[x])
  out[is.na(out)] <- x[is.na(out)]
  out
}

url_bandeira_selecao <- function(selecao) {
  valores <- c(
    "Algeria" = "dz",
    "Angola" = "ao",
    "Argentina" = "ar",
    "Australia" = "au",
    "Austria" = "at",
    "Belgium" = "be",
    "Bolivia" = "bo",
    "Bosnia and Herzegovina" = "ba",
    "Brazil" = "br",
    "Bulgaria" = "bg",
    "Cameroon" = "cm",
    "Canada" = "ca",
    "Chile" = "cl",
    "China PR" = "cn",
    "Colombia" = "co",
    "Costa Rica" = "cr",
    "Croatia" = "hr",
    "Cuba" = "cu",
    "Czech Republic" = "cz",
    "Denmark" = "dk",
    "Ecuador" = "ec",
    "Egypt" = "eg",
    "El Salvador" = "sv",
    "England" = "gb-eng",
    "France" = "fr",
    "Germany" = "de",
    "Ghana" = "gh",
    "Greece" = "gr",
    "Haiti" = "ht",
    "Honduras" = "hn",
    "Hungary" = "hu",
    "Iceland" = "is",
    "Iran" = "ir",
    "Iraq" = "iq",
    "Israel" = "il",
    "Italy" = "it",
    "Ivory Coast" = "ci",
    "Jamaica" = "jm",
    "Japan" = "jp",
    "Kuwait" = "kw",
    "Mexico" = "mx",
    "Morocco" = "ma",
    "Netherlands" = "nl",
    "New Zealand" = "nz",
    "Nigeria" = "ng",
    "North Korea" = "kp",
    "Northern Ireland" = "gb-nir",
    "Norway" = "no",
    "Panama" = "pa",
    "Paraguay" = "py",
    "Peru" = "pe",
    "Poland" = "pl",
    "Portugal" = "pt",
    "Republic of Ireland" = "ie",
    "Romania" = "ro",
    "Russia" = "ru",
    "Saudi Arabia" = "sa",
    "Scotland" = "gb-sct",
    "Senegal" = "sn",
    "Serbia" = "rs",
    "Slovakia" = "sk",
    "Slovenia" = "si",
    "South Africa" = "za",
    "South Korea" = "kr",
    "Spain" = "es",
    "Sweden" = "se",
    "Switzerland" = "ch",
    "Togo" = "tg",
    "Trinidad and Tobago" = "tt",
    "Tunisia" = "tn",
    "Turkey" = "tr",
    "Ukraine" = "ua",
    "United Arab Emirates" = "ae",
    "United States" = "us",
    "USA" = "us",
    "Uruguay" = "uy",
    "Wales" = "gb-wls",
    "West Germany" = "de",
    "Soviet Union" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_the_Soviet_Union.svg",
    "Czechoslovakia" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_Czechoslovakia.svg",
    "Yugoslavia" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_SFR_Yugoslavia.svg",
    "FR Yugoslavia" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_Serbia_and_Montenegro_(1992%E2%80%932006).svg",
    "Serbia and Montenegro" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_Serbia_and_Montenegro_(1992%E2%80%932006).svg",
    "Dutch East Indies" = "https://flagcdn.com/w160/id.png",
    "East Germany" = "https://upload.wikimedia.org/wikipedia/commons/a/a1/Flag_of_East_Germany.svg",
    "Zaire" = "https://commons.wikimedia.org/wiki/Special:FilePath/Flag_of_Zaire.svg"
  )

  val <- unname(valores[selecao])
  if (is.na(val) || !nzchar(val)) {
    return(NULL)
  }
  if (grepl("^https?://", val)) {
    return(val)
  }
  paste0("https://flagcdn.com/w160/", val, ".png")
}

arquivo_bandeira_local <- function(selecao) {
  origem <- url_bandeira_selecao(selecao)
  if (is.null(origem)) return(NULL)

  nome <- tools::file_path_sans_ext(utils::URLdecode(basename(origem)))
  nome <- gsub("[^a-z0-9-]+", "-", tolower(nome))
  paste0(gsub("^-|-$", "", nome), ".png")
}

partes_pais_sede <- function(host) {
  partes <- trimws(strsplit(host, ",", fixed = TRUE)[[1]])
  if (setequal(partes, c("South Korea", "Japan"))) c("South Korea", "Japan") else partes
}

traduzir_pais_sede <- function(hosts, separador = ", ") {
  vapply(hosts, function(host) {
    if (is.na(host) || !nzchar(host)) return(host)
    paste(traduzir_selecao(partes_pais_sede(host)), collapse = separador)
  }, character(1), USE.NAMES = FALSE)
}

bandeiras_pais_sede <- function(host) {
  paises <- partes_pais_sede(host)
  div(
    div(class = "small text-muted mb-2",
        if (length(paises) == 1L) "Bandeira do país-sede" else "Bandeiras dos países-sede"),
    div(
      class = "d-flex flex-column align-items-center gap-3",
      lapply(paises, function(pais) {
        nome <- traduzir_selecao(pais)
        arquivo <- arquivo_bandeira_local(pais)
        div(
          tags$img(
            src = paste0("copas-bandeiras/retangulares/", arquivo),
            alt = paste("Bandeira", nome, sep = " — "),
            style = paste(
              "display: block; margin: 0 auto; width: 120px; max-width: 100%; height: auto;",
              "border-radius: 4px; border: 1px solid #dee2e6;",
              "box-shadow: 0 2px 6px rgba(0,0,0,0.08);"
            )
          ),
          div(class = "fw-semibold mt-2", nome)
        )
      })
    )
  )
}

traduzir_fase <- function(fase_vec) {
  mapa_fases <- c(
    "Group stage" = "Fase de Grupos",
    "Group A" = "Grupo A",
    "Group B" = "Grupo B",
    "Group C" = "Grupo C",
    "Group D" = "Grupo D",
    "Group E" = "Grupo E",
    "Group F" = "Grupo F",
    "Group G" = "Grupo G",
    "Group H" = "Grupo H",
    "Round of 16" = "Oitavas de Final",
    "Quarterfinals" = "Quartas de Final",
    "Quarter-finals" = "Quartas de Final",
    "Semifinals" = "Semifinal",
    "Semi-finals" = "Semifinal",
    "Third place match" = "Disputa do 3º Lugar",
    "Third-place match" = "Disputa do 3º Lugar",
    "Match for third place" = "Disputa do 3º Lugar",
    "Final" = "Final"
  )

  vapply(fase_vec, function(f) {
    if (is.na(f) || trimws(f) == "") return(f)
    f_clean <- trimws(f)
    if (f_clean %in% names(mapa_fases)) unname(mapa_fases[f_clean]) else f_clean
  }, character(1))
}

traduzir_condicao_vitoria <- function(cond_vec) {
  vapply(cond_vec, function(txt) {
    if (is.na(txt) || trimws(txt) == "") return("")
    res <- trimws(txt)
    if (res == "Draw after extra time (replay required)") {
      return("Empate após prorrogação, com jogo de desempate")
    }
    if (res == "Draw after extra time") {
      return("Empate após prorrogação")
    }

    res <- sub(
      "^(.+?)\\s+won\\s+(?:in|on)\\s+penalties\\s*\\(([^)]+)\\)$",
      "\\1 venceu nos pênaltis (\\2)",
      res,
      ignore.case = TRUE
    )

    res <- sub(
      "^(.+?)\\s+won\\s+(?:in|on)\\s+penalties$",
      "\\1 venceu nos pênaltis",
      res,
      ignore.case = TRUE
    )

    res <- sub(
      "^(.+?)\\s+won\\s+(?:in\\s+AET|after\\s+extra\\s+time)$",
      "\\1 venceu na prorrogação",
      res,
      ignore.case = TRUE
    )

    m <- regexec("^(.+?)\\s+venceu\\s+(.*)$", res)
    partes <- regmatches(res, m)[[1]]
    if (length(partes) == 3) {
      time_pt <- traduzir_selecao(partes[2])
      res <- paste0(time_pt, " venceu ", partes[3])
    }

    res
  }, character(1))
}
