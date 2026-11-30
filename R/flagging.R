# Regeln (Flag-Grenzen) und Einstufung -----------------------------------------
#
# Ein Szenario ist eine geordnete Regeltabelle mit den Spalten
#   Geschlecht (alle/M/W/U), Alter_von (>=), Alter_bis (<), Untere_Grenze, Obere_Grenze.
# Leere Felder bedeuten "offen". Die Regeln werden von oben nach unten geprüft,
# für jeden Befund gilt die erste passende Regel.

FLAG_LEVELS <- c("erniedrigt", "normal", "erhöht", "keine Regel")
RULE_COLS <- c("Geschlecht", "Alter_von", "Alter_bis", "Untere_Grenze", "Obere_Grenze")

default_rules <- function(lower = NA_real_, upper = NA_real_) {
  data.frame(Geschlecht = "alle", Alter_von = NA_real_, Alter_bis = NA_real_,
             Untere_Grenze = as.numeric(lower), Obere_Grenze = as.numeric(upper),
             stringsAsFactors = FALSE)
}

empty_rules <- function() default_rules()[0, ]

normalize_sex_rule <- function(x) {
  v <- tolower(trimws(as.character(x)))
  out <- rep(NA_character_, length(v))
  out[is.na(v) | v %in% c("", "alle", "all", "*", "beide", "gesamt")] <- "alle"
  out[v %in% c("m", "männlich", "maennlich", "male", "mann")] <- "M"
  out[v %in% c("w", "f", "weiblich", "female", "frau")] <- "W"
  out[v %in% c("u", "unbekannt", "unknown", "x", "d", "divers")] <- "U"
  out
}

# Beliebige Tabelle (z. B. aus einer CSV) in das Regelformat bringen.
normalize_rules <- function(df) {
  if (is.null(df) || !nrow(df)) return(empty_rules())
  key <- tolower(names(df))
  pick <- function(pattern, used) {
    i <- which(grepl(pattern, key) & !seq_along(key) %in% used)
    if (length(i)) i[1] else NA_integer_
  }
  used <- integer()
  i_sex <- pick("geschlecht|sex|gender", used); used <- c(used, i_sex)
  i_von <- pick("von|from|min", used); used <- c(used, i_von)
  i_bis <- pick("bis|to|max", used); used <- c(used, i_bis)
  i_lo <- pick("unter|lower|low", used); used <- c(used, i_lo)
  i_hi <- pick("ober|upper|high", used)
  col <- function(i, default) if (is.na(i)) rep(default, nrow(df)) else df[[i]]
  data.frame(
    Geschlecht = normalize_sex_rule(col(i_sex, "alle")),
    Alter_von = to_number(col(i_von, NA)),
    Alter_bis = to_number(col(i_bis, NA)),
    Untere_Grenze = to_number(col(i_lo, NA)),
    Obere_Grenze = to_number(col(i_hi, NA)),
    stringsAsFactors = FALSE
  )
}

# Index der ersten passenden Regel je Befund (NA = keine Regel passt).
match_rules <- function(sex, age, rules) {
  idx <- rep(NA_integer_, length(sex))
  for (i in seq_len(nrow(rules))) {
    g <- rules$Geschlecht[i]
    if (is.na(g)) next
    m <- is.na(idx)
    if (g != "alle") m <- m & sex == g
    if (!is.na(rules$Alter_von[i])) m <- m & !is.na(age) & age >= rules$Alter_von[i]
    if (!is.na(rules$Alter_bis[i])) m <- m & !is.na(age) & age < rules$Alter_bis[i]
    idx[m] <- i
  }
  idx
}

classify <- function(sex, age, value, rules, inclusive = FALSE) {
  idx <- match_rules(sex, age, rules)
  lo <- rules$Untere_Grenze[idx]
  hi <- rules$Obere_Grenze[idx]
  low <- !is.na(lo) & (if (inclusive) value <= lo else value < lo)
  high <- !is.na(hi) & (if (inclusive) value >= hi else value > hi)
  f <- rep("normal", length(value))
  f[high] <- "erhöht"
  f[low] <- "erniedrigt"
  f[is.na(idx)] <- "keine Regel"
  factor(f, levels = FLAG_LEVELS)
}

validate_rules <- function(rules) {
  msg <- character()
  if (!nrow(rules)) return("Das Szenario enthält keine Regeln – alle Befunde sind 'keine Regel'.")
  for (i in seq_len(nrow(rules))) {
    r <- rules[i, ]
    if (is.na(r$Geschlecht)) msg <- c(msg, sprintf("Zeile %d: ungültiges Geschlecht (erlaubt: alle, M, W, U).", i))
    if (!is.na(r$Alter_von) && !is.na(r$Alter_bis) && r$Alter_von >= r$Alter_bis)
      msg <- c(msg, sprintf("Zeile %d: 'Alter von' muss kleiner als 'Alter bis' sein.", i))
    if (!is.na(r$Untere_Grenze) && !is.na(r$Obere_Grenze) && r$Untere_Grenze > r$Obere_Grenze)
      msg <- c(msg, sprintf("Zeile %d: untere Grenze liegt über der oberen Grenze.", i))
    if (is.na(r$Untere_Grenze) && is.na(r$Obere_Grenze))
      msg <- c(msg, sprintf("Zeile %d: keine Grenze gesetzt – passende Befunde sind immer 'normal'.", i))
    # Wird die Regel durch eine frühere komplett verdeckt?
    for (j in seq_len(i - 1)) {
      p <- rules[j, ]
      if (is.na(p$Geschlecht) || is.na(r$Geschlecht)) next
      sex_cov <- p$Geschlecht == "alle" || p$Geschlecht == r$Geschlecht
      von_cov <- is.na(p$Alter_von) || (!is.na(r$Alter_von) && p$Alter_von <= r$Alter_von)
      bis_cov <- is.na(p$Alter_bis) || (!is.na(r$Alter_bis) && p$Alter_bis >= r$Alter_bis)
      if (sex_cov && von_cov && bis_cov) {
        msg <- c(msg, sprintf("Zeile %d wird nie angewendet, weil Zeile %d alle ihre Befunde schon abdeckt (Reihenfolge prüfen).", i, j))
        break
      }
    }
  }
  msg
}

# Ergebnis-Tabellen ------------------------------------------------------------

fmt_n <- function(n) formatC(n, format = "d", big.mark = ".", decimal.mark = ",")
fmt_pct <- function(p) paste0(formatC(100 * p, format = "f", digits = 1, decimal.mark = ","), " %")
fmt_np <- function(n, total) paste0(fmt_n(n), " (", fmt_pct(if (total > 0) n / total else 0), ")")
fmt_num <- function(x) ifelse(is.na(x), "", formatC(x, format = "fg", digits = 6, decimal.mark = ","))

summarize_flags <- function(flags, ref) {
  rows <- lapply(names(flags), function(nm) {
    f <- flags[[nm]]
    n <- length(f)
    changed <- if (!is.null(flags[[ref]])) sum(f != flags[[ref]]) else NA
    data.frame(
      Szenario = if (nm == ref) paste0(nm, " (Referenz)") else nm,
      erniedrigt = fmt_np(sum(f == "erniedrigt"), n),
      erhöht = fmt_np(sum(f == "erhöht"), n),
      `geflaggt gesamt` = fmt_np(sum(f %in% c("erniedrigt", "erhöht")), n),
      `ohne Regel` = fmt_np(sum(f == "keine Regel"), n),
      `anderes Flag als Referenz` = if (nm == ref) "–" else fmt_np(changed, n),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

flag_shares <- function(flags) {
  t(vapply(flags, function(f) c(erniedrigt = mean(f == "erniedrigt"),
                                erhöht = mean(f == "erhöht")), numeric(2)))
}

transition_table <- function(ref_flag, sc_flag) {
  tab <- table(ref_flag, sc_flag)
  keep <- rowSums(tab) > 0 | colSums(tab) > 0 | rownames(tab) != "keine Regel"
  tab <- tab[keep, keep, drop = FALSE]
  tab <- addmargins(tab)
  dimnames(tab) <- lapply(dimnames(tab), function(x) sub("^Sum$", "Summe", x))
  out <- as.data.frame.matrix(tab)
  out[] <- lapply(out, fmt_n)
  cbind(`Referenz ↓ / Szenario →` = rownames(out), out, stringsAsFactors = FALSE)
}

parse_breaks <- function(s) {
  b <- to_number(trimws(strsplit(s %||% "", "[;, ]+")[[1]]))
  sort(unique(b[is.finite(b)]))
}

age_group <- function(age, breaks) {
  b <- sort(unique(breaks[is.finite(breaks)]))
  if (!length(b)) {
    g <- ifelse(is.na(age), "Alter fehlt", "alle Alter")
    return(factor(g, levels = c("alle Alter", "Alter fehlt")))
  }
  lab <- fmt_num(b)
  labs <- c(paste0("<", lab[1]),
            if (length(b) > 1) paste0(lab[-length(b)], "–<", lab[-1]),
            paste0("≥", lab[length(b)]))
  g <- as.character(cut(age, c(-Inf, b, Inf), right = FALSE, labels = labs))
  g[is.na(age)] <- "Alter fehlt"
  factor(g, levels = c(labs, "Alter fehlt"))
}

stratified_table <- function(d, flags, breaks) {
  ag <- age_group(d$age, breaks)
  sex <- factor(d$sex, levels = c("M", "W", "U"))
  groups <- split(seq_len(nrow(d)), list(sex, ag), drop = TRUE, lex.order = TRUE)
  groups <- c(groups, list(Gesamt = seq_len(nrow(d))))
  rows <- lapply(names(groups), function(g) {
    ix <- groups[[g]]
    lab <- if (g == "Gesamt") c("Gesamt", "") else
      c(as.character(sex[ix[1]]), as.character(ag[ix[1]]))
    row <- data.frame(Geschlecht = lab[1], Altersgruppe = lab[2], n = fmt_n(length(ix)),
                      stringsAsFactors = FALSE)
    for (nm in names(flags)) {
      f <- flags[[nm]][ix]
      row[[paste0(nm, ": erniedrigt")]] <- fmt_np(sum(f == "erniedrigt"), length(f))
      row[[paste0(nm, ": erhöht")]] <- fmt_np(sum(f == "erhöht"), length(f))
    }
    row
  })
  do.call(rbind, rows)
}

# Sensitivität: Anzahl geflaggter Befunde in Abhängigkeit vom Grenzwert.
flag_curve <- function(v, grid, direction = c("upper", "lower"), inclusive = FALSE) {
  direction <- match.arg(direction)
  s <- sort(v)
  n <- length(s)
  cnt <- if (direction == "upper") {
    if (inclusive) n - findInterval(grid, s, left.open = TRUE) else n - findInterval(grid, s)
  } else {
    if (inclusive) findInterval(grid, s) else findInterval(grid, s, left.open = TRUE)
  }
  data.frame(limit = grid, n = cnt, pct = if (n) cnt / n else 0)
}

same_or_both_na <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)

# Grenzwert aus der Sensitivitätsanalyse ins Szenario schreiben.
# Gibt es eine Regel für genau dieses Kollektiv, wird sie geändert, sonst wird
# oben eine neue Regel eingefügt (die andere Grenze wird von der bisher
# gültigen Regel übernommen).
apply_limit <- function(rules, sex, von, bis, direction, value) {
  col <- if (direction == "upper") "Obere_Grenze" else "Untere_Grenze"
  other <- if (direction == "upper") "Untere_Grenze" else "Obere_Grenze"
  hit <- which(rules$Geschlecht == sex & same_or_both_na(rules$Alter_von, von) &
                 same_or_both_na(rules$Alter_bis, bis))
  if (length(hit)) {
    rules[hit[1], col] <- value
    return(list(rules = rules, action = sprintf("Regel in Zeile %d geändert.", hit[1])))
  }
  probe_sex <- if (sex == "alle") "M" else sex
  probe_age <- if (!is.na(von)) von else if (!is.na(bis)) bis - 1e-6 else NA
  prev <- match_rules(probe_sex, probe_age, rules)
  new <- default_rules()
  new$Geschlecht <- sex
  new$Alter_von <- von
  new$Alter_bis <- bis
  new[[col]] <- value
  new[[other]] <- if (!is.na(prev)) rules[[other]][prev] else NA_real_
  list(rules = rbind(new, rules),
       action = "Neue Regel oben eingefügt. Die andere Grenze wurde von der bisher gültigen Regel übernommen; bitte prüfen.")
}
