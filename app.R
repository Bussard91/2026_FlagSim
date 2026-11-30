# FlagSim – Auswirkungen von Flag-Grenzen auf Laborbefunde simulieren
# Hilfsfunktionen liegen in R/ und werden von Shiny automatisch geladen.

library(shiny)
library(bslib)
library(DT)

options(shiny.maxRequestSize = 200 * 1024^2)

demo_file <- Sys.getenv("FLAGSIM_DEMO_FILE", "")

png_button <- function(id) downloadButton(id, "PNG", class = "btn-sm btn-outline-secondary")

ui <- page_navbar(
  title = "FlagSim",
  fillable = FALSE,
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  sidebar = sidebar(
    width = 310,
    fileInput("file", "Labordatei hochladen (CSV/TXT)",
              accept = c(".csv", ".txt", ".tsv"), buttonLabel = "Durchsuchen…",
              placeholder = "keine Datei"),
    if (nzchar(demo_file)) actionButton("demo", "Demo-Datei laden", class = "btn-sm mb-2"),
    selectInput("sep", "Trennzeichen",
                c("automatisch" = "auto", "Semikolon ;" = ";", "Komma ," = ",",
                  "Tabulator" = "\t", "Senkrechter Strich |" = "|")),
    uiOutput("data_status"),
    hr(),
    selectInput("ref", "Referenz-Szenario (Ist)", choices = "Ist"),
    checkboxInput("inclusive", "Grenzwert selbst gilt als auffällig (≤ bzw. ≥)", FALSE),
    checkboxInput("log", "Logarithmische Skala in Grafiken", TRUE)
  ),

  nav_panel(
    "1 Daten",
    layout_columns(
      col_widths = c(5, 7),
      card(
        card_header("Spaltenzuordnung"),
        uiOutput("mapping_ui"),
        textInput("male", "Codes für männlich (kommagetrennt)", "M, m, männlich, male"),
        textInput("female", "Codes für weiblich (kommagetrennt)", "W, w, F, f, weiblich, female"),
        helpText("Alle anderen Codes werden als 'U' (unbekannt) geführt."),
        radioButtons("censored", "Werte mit < oder > (z. B. '<5', '>2000')",
                     c("übernehmen ('<5' zählt als knapp unter 5)" = "limit",
                       "ausschließen" = "exclude"))
      ),
      card(
        card_header("Übersicht"),
        uiOutput("data_summary"),
        DTOutput("quantile_tbl")
      )
    ),
    card(card_header("Vorschau der aufbereiteten Daten"), DTOutput("preview"))
  ),

  nav_panel(
    "2 Szenarien",
    layout_columns(
      col_widths = c(4, 8),
      card(
        card_header("Szenarien verwalten"),
        selectInput("active", "Szenario bearbeiten", choices = "Ist"),
        textInput("new_name", "Name für neues / umbenanntes Szenario", ""),
        div(class = "d-flex flex-wrap gap-2",
            actionButton("scen_new", "Neu (leer)", class = "btn-sm"),
            actionButton("scen_copy", "Kopie des aktiven", class = "btn-sm"),
            actionButton("scen_rename", "Umbenennen", class = "btn-sm"),
            actionButton("scen_delete", "Löschen", class = "btn-sm btn-outline-danger")),
        hr(),
        downloadButton("scen_save", "Alle Szenarien speichern (CSV)", class = "btn-sm"),
        fileInput("scen_load", "Szenarien laden (CSV)", accept = c(".csv", ".txt"),
                  buttonLabel = "Durchsuchen…", placeholder = "keine Datei")
      ),
      card(
        card_header("Regeln des aktiven Szenarios"),
        helpText(HTML(paste0(
          "Doppelklick auf eine Zeile zum Bearbeiten (Tab = nächstes Feld, <b>Strg+Enter</b> = speichern, Esc = abbrechen), leeres Feld = offen. ",
          "<b>Geschlecht</b>: alle, M, W oder U. <b>Alter</b>: von ≤ Alter &lt; bis (Jahre). ",
          "Unter der <b>unteren Grenze</b> wird 'erniedrigt', über der <b>oberen Grenze</b> 'erhöht' geflaggt. ",
          "Die Regeln werden <b>von oben nach unten</b> geprüft; es gilt die erste passende Regel. ",
          "Spezielle Regeln (z. B. Kinder) gehören deshalb über allgemeine."))),
        div(class = "d-flex flex-wrap gap-2 mb-2",
            actionButton("row_add", "Zeile hinzufügen", class = "btn-sm"),
            actionButton("row_del", "Markierte löschen", class = "btn-sm"),
            actionButton("row_up", "▲ nach oben", class = "btn-sm"),
            actionButton("row_down", "▼ nach unten", class = "btn-sm")),
        DTOutput("rules_tbl"),
        uiOutput("rule_checks")
      )
    )
  ),

  nav_panel(
    "3 Ergebnisse",
    card(
      card_header("Flags je Szenario"),
      DTOutput("summary_tbl"),
      plotOutput("bar_plot", height = "320px"),
      div(png_button("dl_bar"))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Wechsel gegenüber der Referenz"),
        selectInput("cmp", "Szenario", choices = NULL),
        DTOutput("transition_tbl"),
        uiOutput("transition_text")
      ),
      card(
        card_header("Messwert gegen Alter"),
        selectInput("plot_scen", "Szenario", choices = NULL),
        plotOutput("scatter_plot", height = "430px"),
        div(png_button("dl_scatter"))
      )
    ),
    card(
      card_header("Nach Geschlecht und Altersgruppe"),
      textInput("age_breaks", "Grenzen der Altersgruppen (Jahre, kommagetrennt)", "18, 40, 60, 80"),
      DTOutput("strat_tbl")
    )
  ),

  nav_panel(
    "4 Sensitivität",
    layout_columns(
      col_widths = c(4, 8),
      card(
        card_header("Kollektiv und Grenzwert"),
        radioButtons("sens_dir", "Grenze", c("obere Grenze (erhöht)" = "upper",
                                             "untere Grenze (erniedrigt)" = "lower"), inline = TRUE),
        selectInput("sens_sex", "Geschlecht", c("alle", "M", "W", "U")),
        layout_columns(
          numericInput("sens_von", "Alter von (≥)", NA, min = 0),
          numericInput("sens_bis", "Alter bis (<)", NA, min = 0)
        ),
        uiOutput("sens_slider"),
        layout_columns(
          numericInput("sens_min", "Regler von", NA),
          numericInput("sens_max", "Regler bis", NA)
        ),
        helpText("Mit 'Regler von/bis' lässt sich der Schieberegler auf einen engeren Bereich zoomen."),
        uiOutput("sens_result"),
        actionButton("sens_apply", "Grenzwert ins aktive Szenario übernehmen", class = "btn-primary btn-sm")
      ),
      card(
        card_header("Anteil geflaggter Befunde je Grenzwert"),
        plotOutput("sens_plot", height = "330px"),
        div(png_button("dl_sens")),
        plotOutput("hist_plot", height = "300px"),
        div(png_button("dl_hist"))
      )
    )
  )
)

server <- function(input, output, session) {

  # Daten ---------------------------------------------------------------------
  src <- reactiveVal(NULL)
  observeEvent(input$file, src(list(path = input$file$datapath, name = input$file$name)))
  observeEvent(input$demo, src(list(path = demo_file, name = basename(demo_file))))

  raw <- reactive({
    req(src())
    tryCatch(read_lab_file(src()$path, input$sep), error = function(e) {
      showNotification(paste("Datei konnte nicht gelesen werden:", conditionMessage(e)),
                       type = "error", duration = 10)
      NULL
    })
  })

  output$mapping_ui <- renderUI({
    r <- raw()
    if (is.null(r)) return(helpText("Bitte links eine Datei hochladen."))
    nms <- names(r)
    g_sex <- guess_column(nms, c("^geschl", "^sex", "gender", "geschlecht"))
    g_age <- guess_column(nms, c("^alter", "^age", "alter", "age"), exclude = g_sex)
    g_val <- guess_value_column(r, exclude = c(g_sex, g_age))
    tagList(
      selectInput("sex_col", "Spalte Geschlecht", c(NO_COL, nms), selected = g_sex %||% NO_COL),
      selectInput("age_col", "Spalte Alter (Jahre)", c(NO_COL, nms), selected = g_age %||% NO_COL),
      selectInput("value_col", "Spalte Messwert", nms, selected = g_val)
    )
  })

  dat <- reactive({
    r <- raw()
    req(r, input$value_col, input$value_col %in% names(r),
        input$sex_col %in% c(NO_COL, names(r)), input$age_col %in% c(NO_COL, names(r)))
    prepare_data(r, input$sex_col, input$age_col, input$value_col,
                 input$male, input$female, input$censored)
  })

  d <- reactive(dat()$data)

  output$data_status <- renderUI({
    if (is.null(src())) return(helpText("Noch keine Daten geladen."))
    x <- tryCatch(dat(), error = function(e) NULL)
    if (is.null(x)) return(helpText("Daten werden geprüft…"))
    div(class = "small",
        strong(src()$name), br(),
        sprintf("%s gültige Werte (Analyt: %s)", fmt_n(x$stats$n_valid), input$value_col))
  })

  output$data_summary <- renderUI({
    x <- dat(); s <- x$stats
    codes <- if (!is.null(s$sex_codes)) {
      tc <- as.data.frame(s$sex_codes, stringsAsFactors = FALSE)
      tc <- tc[tc$Freq > 0, ]
      paste(sprintf("'%s' → %s (%s)", ifelse(is.na(tc$Code), "leer", tc$Code), tc$Zuordnung,
                    fmt_n(tc$Freq)), collapse = ", ")
    } else "keine Geschlechtsspalte – alle als U"
    tags$ul(
      tags$li(sprintf("Datensätze: %s, davon gültig: %s", fmt_n(s$n_total), fmt_n(s$n_valid))),
      tags$li(sprintf("Ausgeschlossen: %s fehlend, %s nicht numerisch, %s zensiert",
                      fmt_n(s$n_missing), fmt_n(s$n_nonnum), fmt_n(s$n_cens_excluded))),
      if (s$n_cens > 0 && s$n_cens_excluded == 0)
        tags$li(sprintf("Zensierte Werte (< / >) übernommen: %s", fmt_n(s$n_cens))),
      tags$li(sprintf("Ohne Altersangabe: %s (passen nur auf Regeln ohne Altersgrenze)",
                      fmt_n(s$n_age_missing))),
      tags$li(paste("Geschlechtscodes:", codes))
    )
  })

  output$quantile_tbl <- renderDT({
    x <- d()
    grp <- c(list(Gesamt = seq_len(nrow(x))), split(seq_len(nrow(x)), x$sex))
    rows <- lapply(names(grp), function(g) {
      v <- x$value[grp[[g]]]
      q <- quantile(v, c(0, .025, .5, .975, 1), names = FALSE)
      data.frame(Geschlecht = g, n = fmt_n(length(v)), Min = fmt_num(q[1]),
                 P2.5 = fmt_num(signif(q[2], 4)), Median = fmt_num(signif(q[3], 4)),
                 P97.5 = fmt_num(signif(q[4], 4)), Max = fmt_num(q[5]),
                 `Alter (Median)` = fmt_num(median(x$age[grp[[g]]], na.rm = TRUE)),
                 check.names = FALSE)
    })
    datatable(do.call(rbind, rows), rownames = FALSE,
              options = list(dom = "t", ordering = FALSE))
  })

  output$preview <- renderDT({
    datatable(head(d(), 500), rownames = FALSE,
              colnames = c("Geschlecht", "Alter", "Messwert"),
              options = list(pageLength = 10, dom = "tip"))
  })

  # Szenarien -----------------------------------------------------------------
  rv <- reactiveValues(scen = list(Ist = default_rules()), active = "Ist",
                       pristine = TRUE, sel = NULL, redraw = 0)

  # Solange nichts bearbeitet wurde, Ist-Szenario mit P2,5/P97,5 vorbelegen.
  observeEvent(d(), {
    if (!rv$pristine || !nrow(d())) return()
    q <- quantile(d()$value, c(.025, .975), names = FALSE)
    rv$scen$Ist <- default_rules(signif(q[1], 3), signif(q[2], 3))
    rv$redraw <- rv$redraw + 1
    showNotification("Szenario 'Ist' wurde mit P2,5 / P97,5 der Daten vorbelegt. Bitte durch die aktuell gültigen Grenzen ersetzen.",
                     duration = 8)
  })

  scen_names <- reactive(names(rv$scen))

  observe({
    nm <- scen_names()
    keep <- function(x, default) if (!is.null(x) && x %in% nm) x else default
    updateSelectInput(session, "active", choices = nm, selected = keep(rv$active, nm[1]))
    updateSelectInput(session, "ref", choices = nm, selected = keep(isolate(input$ref), nm[1]))
    others <- setdiff(nm, keep(isolate(input$ref), nm[1]))
    cmp <- isolate(input$cmp)
    if (is.null(cmp) || !cmp %in% others) cmp <- if (length(others)) others[1] else nm[1]
    updateSelectInput(session, "cmp", choices = nm, selected = cmp)
    updateSelectInput(session, "plot_scen", choices = nm,
                      selected = keep(isolate(input$plot_scen), nm[1]))
  })

  observeEvent(input$active, {
    if (input$active %in% names(rv$scen)) { rv$active <- input$active; rv$sel <- NULL }
  })

  ref_name <- reactive(if (isTRUE(input$ref %in% scen_names())) input$ref else scen_names()[1])

  unique_name <- function(base) {
    base <- trimws(base)
    if (!nzchar(base)) base <- "Szenario"
    nm <- base; i <- 2
    while (nm %in% names(rv$scen)) { nm <- paste(base, i); i <- i + 1 }
    nm
  }

  set_rules <- function(r, redraw = TRUE) {
    rv$scen[[rv$active]] <- r
    rv$pristine <- FALSE
    if (redraw) rv$redraw <- rv$redraw + 1
  }

  add_scenario <- function(rules, base) {
    nm <- unique_name(base)
    rv$scen[[nm]] <- rules
    rv$active <- nm
    rv$pristine <- FALSE
    updateTextInput(session, "new_name", value = "")
  }

  observeEvent(input$scen_new, add_scenario(default_rules(), input$new_name %||% "Neu"))
  observeEvent(input$scen_copy, {
    base <- if (nzchar(trimws(input$new_name))) input$new_name else paste(rv$active, "Kopie")
    add_scenario(rv$scen[[rv$active]], base)
  })
  observeEvent(input$scen_rename, {
    new <- trimws(input$new_name)
    if (!nzchar(new)) return(showNotification("Bitte zuerst einen neuen Namen eingeben.", type = "warning"))
    if (new %in% names(rv$scen)) return(showNotification("Der Name ist bereits vergeben.", type = "warning"))
    old <- rv$active
    s <- rv$scen
    names(s)[names(s) == old] <- new
    rv$scen <- s
    rv$active <- new
    if (identical(input$ref, old)) updateSelectInput(session, "ref", selected = new)
    updateTextInput(session, "new_name", value = "")
  })
  observeEvent(input$scen_delete, {
    if (length(rv$scen) <= 1) return(showNotification("Das letzte Szenario kann nicht gelöscht werden.", type = "warning"))
    rv$scen[[rv$active]] <- NULL
    rv$active <- names(rv$scen)[1]
  })

  output$scen_save <- downloadHandler(
    filename = function() paste0("FlagSim_Szenarien_", format(Sys.Date()), ".csv"),
    content = function(file) {
      all <- do.call(rbind, lapply(names(rv$scen), function(n)
        cbind(Szenario = n, rv$scen[[n]], stringsAsFactors = FALSE)))
      txt <- capture.output(write.table(all, "", sep = ";", dec = ",", na = "",
                                        row.names = FALSE, quote = TRUE))
      txt[1] <- paste0("﻿", txt[1])  # BOM, damit Excel Umlaute korrekt zeigt
      writeLines(enc2utf8(txt), file, useBytes = TRUE)
    }
  )

  observeEvent(input$scen_load, {
    tryCatch({
      df <- read_lab_file(input$scen_load$datapath)
      sc <- grep("^szenario|^scenario|^name$", names(df), ignore.case = TRUE, value = TRUE)
      parts <- if (length(sc)) split(df[setdiff(names(df), sc[1])], factor(df[[sc[1]]], unique(df[[sc[1]]])))
               else setNames(list(df), tools::file_path_sans_ext(input$scen_load$name))
      for (nm in names(parts)) rv$scen[[nm]] <- normalize_rules(parts[[nm]])
      rv$active <- names(parts)[1]
      rv$pristine <- FALSE
      rv$redraw <- rv$redraw + 1
      showNotification(sprintf("%d Szenario(s) geladen: %s", length(parts),
                               paste(names(parts), collapse = ", ")), type = "message")
    }, error = function(e) showNotification(paste("Laden fehlgeschlagen:", conditionMessage(e)),
                                            type = "error", duration = 10))
  })

  # Regeltabelle
  # Nur bei strukturellen Änderungen neu zeichnen. Zelländerungen zeigt die
  # Tabelle selbst an, so bleibt das Weiterspringen mit Tab möglich.
  output$rules_tbl <- renderDT({
    rv$redraw
    nm <- rv$active
    r <- isolate(rv$scen[[nm]])
    req(!is.null(r))
    show <- data.frame(Nr = seq_len(nrow(r)), Geschlecht = r$Geschlecht,
                       Alter_von = fmt_num(r$Alter_von), Alter_bis = fmt_num(r$Alter_bis),
                       Untere_Grenze = fmt_num(r$Untere_Grenze), Obere_Grenze = fmt_num(r$Obere_Grenze))
    show$Geschlecht[is.na(show$Geschlecht)] <- "?"
    datatable(show, rownames = FALSE,
              colnames = c("Nr", "Geschlecht", "Alter von (≥)", "Alter bis (<)",
                           "Untere Grenze", "Obere Grenze"),
              editable = list(target = "row", disable = list(columns = 0)),
              selection = list(mode = "multiple", selected = isolate(rv$sel)),
              options = list(dom = "t", paging = FALSE, ordering = FALSE))
  }, server = FALSE)

  observeEvent(input$rules_tbl_cell_edit, {
    info <- as.data.frame(input$rules_tbl_cell_edit)  # eine Zeile je geänderter Zelle
    r <- rv$scen[[rv$active]]
    bad <- character()
    for (k in seq_len(nrow(info))) {
      if (info$col[k] < 1) next  # Spalte 0 ist "Nr"
      col <- RULE_COLS[info$col[k]]
      val <- trimws(as.character(info$value[k]))
      if (col == "Geschlecht") {
        g <- normalize_sex_rule(val)
        if (is.na(g)) { bad <- c(bad, sprintf("'%s' ist kein gültiges Geschlecht (alle, M, W, U)", val)); next }
        r[info$row[k], col] <- g
      } else {
        num <- to_number(val)
        if (nzchar(val) && is.na(num)) { bad <- c(bad, sprintf("'%s' ist keine Zahl", val)); next }
        r[info$row[k], col] <- num
      }
    }
    if (length(bad)) showNotification(paste0(paste(bad, collapse = "; "), " – Eingabe verworfen."),
                                      type = "warning", duration = 8)
    # Neu zeichnen nur, wenn die Anzeige von der gespeicherten Regel abweicht
    set_rules(r, redraw = length(bad) > 0)
  })

  observeEvent(input$row_add, {
    set_rules(rbind(rv$scen[[rv$active]], default_rules()))
  })
  observeEvent(input$row_del, {
    sel <- input$rules_tbl_rows_selected
    if (!length(sel)) return(showNotification("Bitte zuerst Zeilen markieren (anklicken).", type = "warning"))
    rv$sel <- NULL
    set_rules(rv$scen[[rv$active]][-sel, , drop = FALSE])
  })
  move_row <- function(delta) {
    sel <- input$rules_tbl_rows_selected
    r <- rv$scen[[rv$active]]
    if (length(sel) != 1) return(showNotification("Bitte genau eine Zeile markieren.", type = "warning"))
    to <- sel + delta
    if (to < 1 || to > nrow(r)) return()
    r[c(sel, to), ] <- r[c(to, sel), ]
    rv$sel <- to
    set_rules(r)
  }
  observeEvent(input$row_up, move_row(-1))
  observeEvent(input$row_down, move_row(1))

  output$rule_checks <- renderUI({
    r <- rv$scen[[rv$active]]
    msg <- validate_rules(r)
    x <- tryCatch(d(), error = function(e) NULL)
    if (!is.null(x) && nrow(x)) {
      no_rule <- sum(is.na(match_rules(x$sex, x$age, r)))
      if (no_rule) msg <- c(msg, sprintf("%s Befunde (%s) passen auf keine Regel. Tipp: unten eine Regel 'alle' ohne Altersgrenze als Auffangregel anlegen.",
                                         fmt_n(no_rule), fmt_pct(no_rule / nrow(x))))
    }
    if (!length(msg)) return(div(class = "text-success small mt-2", "✓ Regeln sind vollständig und widerspruchsfrei."))
    div(class = "alert alert-warning small mt-2", tags$ul(lapply(msg, tags$li)))
  })

  # Ergebnisse ----------------------------------------------------------------
  flags <- reactive({
    x <- d()
    lapply(rv$scen, function(r) classify(x$sex, x$age, x$value, r, input$inclusive))
  })

  output$summary_tbl <- renderDT({
    datatable(summarize_flags(flags(), ref_name()), rownames = FALSE,
              options = list(dom = "t", paging = FALSE, ordering = FALSE))
  })

  bar_plot <- function() plot_flag_bars(flags(), ref_name())
  output$bar_plot <- renderPlot(bar_plot())

  output$transition_tbl <- renderDT({
    req(input$cmp %in% names(flags()))
    datatable(transition_table(flags()[[ref_name()]], flags()[[input$cmp]]), rownames = FALSE,
              options = list(dom = "t", paging = FALSE, ordering = FALSE))
  })
  output$transition_text <- renderUI({
    req(input$cmp %in% names(flags()))
    a <- flags()[[ref_name()]]; b <- flags()[[input$cmp]]
    n <- length(a)
    helpText(sprintf(
      "Zeilen: Flag im Referenz-Szenario '%s', Spalten: Flag in '%s'. %s Befunde (%s) bekommen ein anderes Flag: %s neu auffällig, %s nicht mehr auffällig, %s wechseln zwischen erniedrigt und erhöht bzw. 'keine Regel'.",
      ref_name(), input$cmp, fmt_n(sum(a != b)), fmt_pct(mean(a != b)),
      fmt_n(sum(a == "normal" & b %in% c("erniedrigt", "erhöht"))),
      fmt_n(sum(a %in% c("erniedrigt", "erhöht") & b == "normal")),
      fmt_n(sum(a != b) - sum(a == "normal" & b %in% c("erniedrigt", "erhöht")) -
              sum(a %in% c("erniedrigt", "erhöht") & b == "normal"))))
  })

  scatter_plot <- function() {
    req(input$plot_scen %in% names(rv$scen))
    plot_scatter(d(), flags()[[input$plot_scen]], rv$scen[[input$plot_scen]], input$log,
                 title = paste("Szenario:", input$plot_scen))
  }
  output$scatter_plot <- renderPlot(scatter_plot())

  output$strat_tbl <- renderDT({
    datatable(stratified_table(d(), flags(), parse_breaks(input$age_breaks)), rownames = FALSE,
              options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))
  })

  # Sensitivität --------------------------------------------------------------
  sens_von <- reactive(if (is.na(input$sens_von %||% NA)) NA_real_ else input$sens_von)
  sens_bis <- reactive(if (is.na(input$sens_bis %||% NA)) NA_real_ else input$sens_bis)

  sens_idx <- reactive({
    x <- d(); req(input$sens_sex, input$sens_dir)
    m <- rep(TRUE, nrow(x))
    if (input$sens_sex != "alle") m <- m & x$sex == input$sens_sex
    if (!is.na(sens_von())) m <- m & !is.na(x$age) & x$age >= sens_von()
    if (!is.na(sens_bis())) m <- m & !is.na(x$age) & x$age < sens_bis()
    which(m)
  })
  sens_v <- reactive(d()$value[sens_idx()])

  # Standard-Reglerbereich je Kollektiv und Richtung
  observe({
    v <- sens_v()
    req(length(v) > 1)
    q <- if (input$sens_dir == "upper") quantile(v, c(.5, .999), names = FALSE)
         else quantile(v, c(.001, .5), names = FALSE)
    updateNumericInput(session, "sens_min", value = signif(q[1], 3))
    updateNumericInput(session, "sens_max", value = signif(q[2], 3))
  })

  output$sens_slider <- renderUI({
    v <- isolate(sens_v())
    lo <- input$sens_min; hi <- input$sens_max
    req(is.numeric(lo), is.numeric(hi), !is.na(lo), !is.na(hi), hi > lo)
    start <- quantile(v, if (input$sens_dir == "upper") .975 else .025, names = FALSE)
    start <- min(max(signif(start, 3), lo), hi)
    step <- signif((hi - lo) / 500, 1)
    sliderInput("sens_val", "Grenzwert", min = lo, max = hi, value = start, step = step,
                width = "100%", ticks = FALSE)
  })

  sens_curve <- reactive({
    v <- sens_v()
    req(length(v) > 0)
    rng <- range(v)
    grid <- if (input$log && rng[1] > 0) exp(seq(log(rng[1]), log(rng[2]), length.out = 600))
            else seq(rng[1], rng[2], length.out = 600)
    flag_curve(v, grid, input$sens_dir, input$inclusive)
  })

  sens_ref_pct <- reactive({
    f <- flags()[[ref_name()]][sens_idx()]
    if (!length(f)) return(NA)
    mean(f == if (input$sens_dir == "upper") "erhöht" else "erniedrigt")
  })

  output$sens_result <- renderUI({
    req(input$sens_val)
    v <- sens_v()
    k <- flag_curve(v, input$sens_val, input$sens_dir, input$inclusive)
    lab <- if (input$sens_dir == "upper") "erhöht" else "erniedrigt"
    op <- if (input$sens_dir == "upper") (if (input$inclusive) "≥" else ">") else (if (input$inclusive) "≤" else "<")
    div(class = "my-3 p-3 bg-light rounded",
        div(class = "fs-4 fw-bold", sprintf("%s von %s Befunden", fmt_n(k$n), fmt_n(length(v)))),
        div(sprintf("= %s %s bei Messwert %s %s", fmt_pct(k$pct), lab, op, fmt_num(input$sens_val))),
        if (!is.na(sens_ref_pct()))
          div(class = "text-muted small", sprintf("Referenz-Szenario '%s' im selben Kollektiv: %s (%s)",
                                                  ref_name(), fmt_n(round(sens_ref_pct() * length(v))),
                                                  fmt_pct(sens_ref_pct()))))
  })

  sens_plot <- function() {
    req(input$sens_val)
    plot_sensitivity(sens_curve(), input$sens_val, sens_ref_pct(), input$log, input$sens_dir)
  }
  output$sens_plot <- renderPlot(sens_plot())

  hist_plot <- function() {
    req(input$sens_val)
    plot_histogram(sens_v(), input$sens_val, input$log, input$sens_dir)
  }
  output$hist_plot <- renderPlot(hist_plot())

  observeEvent(input$sens_apply, {
    req(input$sens_val)
    res <- apply_limit(rv$scen[[rv$active]], input$sens_sex, sens_von(), sens_bis(),
                       input$sens_dir, signif(input$sens_val, 4))
    set_rules(res$rules)
    showNotification(sprintf("Szenario '%s': %s", rv$active, res$action), duration = 8)
  })

  # PNG-Downloads -------------------------------------------------------------
  png_download <- function(name, fun, w = 1800, h = 1000) downloadHandler(
    filename = function() paste0("FlagSim_", name, "_", format(Sys.Date()), ".png"),
    content = function(file) {
      png(file, width = w, height = h, res = 150)
      on.exit(dev.off())
      fun()
    }
  )
  output$dl_bar <- png_download("Flags_je_Szenario", bar_plot)
  output$dl_scatter <- png_download("Wert_vs_Alter", scatter_plot, h = 1200)
  output$dl_sens <- png_download("Sensitivitaet", sens_plot)
  output$dl_hist <- png_download("Verteilung", hist_plot)
}

shinyApp(ui, server)
