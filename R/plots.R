# Grafiken (Base R, damit keine Zusatzpakete nötig sind) ------------------------

FLAG_COLORS <- c("erniedrigt" = "#2E6DB4", "normal" = "#B5B5B5",
                 "erhöht" = "#C0392B", "keine Regel" = "#E69F00")
SEX_LINES <- list(M = list(col = "#1A1A1A", lty = 1), W = list(col = "#7B3294", lty = 2))

empty_plot <- function(msg = "Keine Daten") {
  plot.new()
  text(0.5, 0.5, msg, col = "grey40")
}

log_ticks <- function(lo, hi) {
  e <- floor(log10(lo)):ceiling(log10(hi))
  t <- as.vector(outer(c(1, 2, 5), 10^e))
  t <- t[t >= lo & t <= hi]
  if (length(t) > 9) t <- (10^e)[10^e >= lo & 10^e <= hi]
  if (length(t) < 2) t <- unique(signif(10^pretty(log10(c(lo, hi))), 2))
  t
}

tick_labels <- function(t) formatC(t, format = "fg", big.mark = ".", decimal.mark = ",")

# Achse für eine Grafik mit log = "x" bzw. "y" (usr ist dann in log10-Einheiten).
log_axis <- function(side) {
  usr <- if (side %in% c(1, 3)) par("usr")[1:2] else par("usr")[3:4]
  at <- log_ticks(10^usr[1], 10^usr[2])
  axis(side, at = at, labels = tick_labels(at), las = 1)
}

# Messwert gegen Alter, eingefärbt nach Flag, mit den Grenzen des Szenarios.
plot_scatter <- function(d, flags, rules, log_y = TRUE, title = "") {
  ok <- !is.na(d$age) & (!log_y | d$value > 0)
  if (!any(ok)) return(empty_plot("Keine Befunde mit Altersangabe"))
  x <- d$age[ok]; y <- d$value[ok]; f <- flags[ok]
  ord <- order(f == "normal", decreasing = TRUE)  # auffällige Punkte oben zeichnen
  old <- par(mar = c(4.5, 5.5, 3, 1)); on.exit(par(old))
  plot(x[ord] + runif(length(ord), -0.35, 0.35), y[ord],
       col = adjustcolor(FLAG_COLORS[as.character(f[ord])], 0.45), pch = 16, cex = 0.45,
       log = if (log_y) "y" else "", yaxt = "n",
       xlab = "Alter (Jahre)", ylab = "", main = title)
  if (log_y) log_axis(2) else axis(2, las = 1)
  mtext("Messwert", side = 2, line = 4.2)
  grid_age <- seq(min(x), max(x), length.out = 600)
  for (s in names(SEX_LINES)) {
    idx <- match_rules(rep(s, length(grid_age)), grid_age, rules)
    for (col in c("Untere_Grenze", "Obere_Grenze")) {
      lim <- rules[[col]][idx]
      if (log_y) lim[!is.na(lim) & lim <= 0] <- NA
      lines(grid_age, lim, type = "s", lwd = 2,
            col = SEX_LINES[[s]]$col, lty = SEX_LINES[[s]]$lty)
    }
  }
  n_out <- sum(!ok)
  legend("topright", bg = "white", cex = 0.8,
         legend = c(names(FLAG_COLORS), "Grenzen M", "Grenzen W"),
         col = c(FLAG_COLORS, SEX_LINES$M$col, SEX_LINES$W$col),
         pch = c(16, 16, 16, 16, NA, NA), lty = c(NA, NA, NA, NA, 1, 2), lwd = 2)
  if (n_out) mtext(sprintf("%s Befunde ohne Alter (bzw. ≤ 0 bei log. Skala) nicht dargestellt",
                           fmt_n(n_out)), side = 3, line = 0.2, cex = 0.75, col = "grey40")
}

plot_flag_bars <- function(flags, ref) {
  if (!length(flags)) return(empty_plot())
  m <- t(flag_shares(flags)) * 100
  old <- par(mar = c(6, 4.5, 3, 1)); on.exit(par(old))
  ymax <- max(m, 1) * 1.15
  bp <- barplot(m, beside = TRUE, col = FLAG_COLORS[c("erniedrigt", "erhöht")], border = NA,
                ylim = c(0, ymax), las = 2, ylab = "% der Befunde",
                names.arg = ifelse(colnames(m) == ref, paste0(colnames(m), "\n(Referenz)"), colnames(m)))
  text(bp, m, formatC(m, format = "f", digits = 1, decimal.mark = ","), pos = 3, cex = 0.8)
  par(xpd = TRUE)
  legend("bottom", inset = c(0, 1.01), horiz = TRUE, c("erniedrigt", "erhöht"),
         fill = FLAG_COLORS[c("erniedrigt", "erhöht")], border = NA, bty = "n")
}

plot_sensitivity <- function(curve, limit, ref_pct = NA, log_x = TRUE, direction = "upper") {
  if (!nrow(curve)) return(empty_plot())
  if (log_x) curve <- curve[curve$limit > 0, ]
  old <- par(mar = c(4.5, 4.5, 3, 1)); on.exit(par(old))
  col <- if (direction == "upper") FLAG_COLORS[["erhöht"]] else FLAG_COLORS[["erniedrigt"]]
  plot(curve$limit, curve$pct * 100, type = "l", lwd = 2, col = col,
       log = if (log_x) "x" else "", xaxt = "n", las = 1,
       xlab = "Grenzwert", ylab = "% geflaggt",
       main = if (direction == "upper") "Anteil 'erhöht' je oberer Grenze" else "Anteil 'erniedrigt' je unterer Grenze")
  if (log_x) log_axis(1) else axis(1)
  abline(v = limit, col = "grey20", lwd = 1.5)
  if (!is.na(ref_pct)) {
    abline(h = ref_pct * 100, lty = 2, col = "grey40")
    text(par("usr")[1], ref_pct * 100, " Referenz-Szenario", adj = c(0, -0.4), cex = 0.8, col = "grey30")
  }
}

plot_histogram <- function(v, limit, log_x = TRUE, direction = "upper") {
  if (log_x) v <- v[v > 0]
  if (length(v) < 2) return(empty_plot())
  x <- if (log_x) log10(v) else v
  h <- hist(x, breaks = 80, plot = FALSE)
  flagged <- if (direction == "upper") h$mids > (if (log_x) log10(limit) else limit)
             else h$mids < (if (log_x) log10(limit) else limit)
  col <- ifelse(flagged, FLAG_COLORS[[if (direction == "upper") "erhöht" else "erniedrigt"]],
                FLAG_COLORS[["normal"]])
  old <- par(mar = c(4.5, 4.5, 3, 1)); on.exit(par(old))
  plot(h, col = col, border = "white", xaxt = "n", las = 1,
       main = "Verteilung im gewählten Kollektiv", xlab = "Messwert", ylab = "Anzahl")
  if (log_x) {
    lab <- log_ticks(10^par("usr")[1], 10^par("usr")[2])
    axis(1, at = log10(lab), labels = tick_labels(lab))
    abline(v = log10(limit), lwd = 1.5)
  } else {
    axis(1)
    abline(v = limit, lwd = 1.5)
  }
}
