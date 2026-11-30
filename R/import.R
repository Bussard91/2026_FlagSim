# Einlesen und Aufbereiten anonymisierter Labordateien ------------------------

# Zahl aus Text: akzeptiert Dezimalkomma und Tausenderpunkte ("1.234,5").
to_number <- function(x) {
  x <- gsub("[[:space:]]", "", as.character(x))
  both <- !is.na(x) & grepl(",", x, fixed = TRUE) & grepl(".", x, fixed = TRUE)
  x[both] <- gsub(".", "", x[both], fixed = TRUE)
  x <- sub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

read_lines_robust <- function(path) {
  txt <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (length(txt) && any(!validUTF8(txt))) {
    txt <- iconv(readLines(path, warn = FALSE), from = "latin1", to = "UTF-8")
  }
  if (length(txt)) txt[1] <- sub("^﻿", "", txt[1])
  txt[nzchar(trimws(txt))]
}

# Trennzeichen erkennen: bevorzugt eines, das in allen Probezeilen gleich oft vorkommt.
detect_sep <- function(lines) {
  cands <- c(";", "\t", ",", "|")
  probe <- head(lines, 50)
  score <- vapply(cands, function(s) {
    k <- lengths(regmatches(probe, gregexpr(s, probe, fixed = TRUE)))
    if (k[1] == 0) return(0)
    if (all(k == k[1])) 1000 + k[1] else mean(k == k[1])
  }, numeric(1))
  if (max(score) == 0) return(";")
  cands[which.max(score)]
}

read_lab_file <- function(path, sep = "auto") {
  lines <- read_lines_robust(path)
  if (length(lines) < 2) stop("Die Datei enthält keine Datenzeilen.")
  if (identical(sep, "auto")) sep <- detect_sep(lines)
  df <- utils::read.table(
    text = lines, sep = sep, header = TRUE, colClasses = "character",
    quote = "\"", check.names = FALSE, na.strings = c("", "NA"),
    strip.white = TRUE, comment.char = "", fill = TRUE
  )
  nm <- names(df)
  nm[is.na(nm) | !nzchar(nm)] <- paste0("Spalte_", which(is.na(nm) | !nzchar(nm)))
  names(df) <- make.unique(nm)
  attr(df, "sep") <- sep
  df
}

guess_column <- function(nms, patterns, exclude = character()) {
  cand <- setdiff(nms, exclude)
  for (p in patterns) {
    hit <- cand[grepl(p, cand, ignore.case = TRUE)]
    if (length(hit)) return(hit[1])
  }
  NULL
}

# Spalte mit dem höchsten Anteil numerisch lesbarer Werte (für den Messwert).
guess_value_column <- function(df, exclude = character()) {
  cand <- setdiff(names(df), exclude)
  if (!length(cand)) return(names(df)[ncol(df)])
  share <- vapply(cand, function(cn) {
    v <- head(df[[cn]], 2000)
    mean(!is.na(to_number(sub("^(<=|>=|<|>)", "", v))))
  }, numeric(1))
  cand[max(which(share == max(share)))]  # bei Gleichstand die letzte Spalte
}

split_codes <- function(s) {
  codes <- tolower(trimws(strsplit(s %||% "", ",", fixed = TRUE)[[1]]))
  codes[nzchar(codes)]
}

map_sex <- function(x, male, female) {
  v <- tolower(trimws(as.character(x)))
  out <- rep("U", length(v))
  out[!is.na(v) & v %in% split_codes(male)] <- "M"
  out[!is.na(v) & v %in% split_codes(female)] <- "W"
  out
}

# Messwerte parsen. Zensierte Werte ("<5", ">2000") werden entweder knapp
# unter/über die Grenze gesetzt (so werden sie korrekt eingestuft) oder ausgeschlossen.
parse_values <- function(x, censored = c("limit", "exclude")) {
  censored <- match.arg(censored)
  s <- gsub("[[:space:]]", "", as.character(x))
  dir <- ifelse(!is.na(s) & grepl("^(<|≤)", s), "<",
         ifelse(!is.na(s) & grepl("^(>|≥)", s), ">", ""))
  num <- to_number(sub("^(<=|>=|<|>|≤|≥)", "", s))
  status <- ifelse(is.na(s) | !nzchar(s), "fehlend",
            ifelse(is.na(num), "nicht numerisch",
            ifelse(dir != "", "zensiert", "ok")))
  eps <- 1e-9 * pmax(1, abs(num))
  value <- num
  value[dir == "<"] <- num[dir == "<"] - eps[dir == "<"]
  value[dir == ">"] <- num[dir == ">"] + eps[dir == ">"]
  if (censored == "exclude") value[status == "zensiert"] <- NA
  data.frame(value = value, status = status, stringsAsFactors = FALSE)
}

NO_COL <- "(keine)"

prepare_data <- function(raw, sex_col, age_col, value_col,
                         male = "M", female = "W", censored = "limit") {
  n <- nrow(raw)
  sex <- if (is.null(sex_col) || sex_col == NO_COL) rep("U", n)
         else map_sex(raw[[sex_col]], male, female)
  age <- if (is.null(age_col) || age_col == NO_COL) rep(NA_real_, n)
         else to_number(raw[[age_col]])
  age[!is.na(age) & age < 0] <- NA
  pv <- parse_values(raw[[value_col]], censored)
  keep <- !is.na(pv$value)
  data <- data.frame(sex = sex[keep], age = age[keep], value = pv$value[keep],
                     stringsAsFactors = FALSE)
  stats <- list(
    n_total = n,
    n_valid = sum(keep),
    n_missing = sum(pv$status == "fehlend"),
    n_nonnum = sum(pv$status == "nicht numerisch"),
    n_cens = sum(pv$status == "zensiert"),
    n_cens_excluded = if (censored == "exclude") sum(pv$status == "zensiert") else 0L,
    n_age_missing = sum(is.na(data$age)),
    sex_codes = if (is.null(sex_col) || sex_col == NO_COL) NULL
                else table(Code = raw[[sex_col]], Zuordnung = sex, useNA = "ifany")
  )
  list(data = data, stats = stats)
}
