# Rubriktexter: radbrytning (tal eller "auto") och marquee-formatering (text_format = "marquee").
#
# R gör om texten till rader. En rad är en vanlig sträng eller, med formatering, list(t = synlig text,
# r = bitar), där varje bit har texten (t) och det som avviker från standard: f = färg, w = vikt,
# i = kursiv, s = storlek relativt rubriken, b = höjning i em, u/d = under-/genomstruken, m = kodtypsnitt.
# Med "auto" skickas texten obruten, och vgrD3.autoWrap() i vgr_core.js bryter den efter diagrammets
# bredd i webbläsaren. Samma argument och samma tolkning av texten som func_graf_* i funcVGR.

func_d3_ar_auto <- function(bredd) identical(bredd, "auto")

# Kontrollerar argumenten. val() ger ett arguments värde (angivet eller standard), NULL om det saknas
func_d3_kontrollera_rubriker <- function(val) {
  for (n in c("title_width", "subtitle_width", "facet_title_wrap")) {
    if (is.character(val(n)) && !func_d3_ar_auto(val(n))) stop("vgr_D3: ", n, " ska vara ett tal eller \"auto\".", call. = FALSE)
  }
  f <- val("text_format")
  if (!is.character(f) || length(f) != 1 || !f %in% c("plain", "marquee"))
    stop("vgr_D3: text_format ska vara \"plain\" eller \"marquee\".", call. = FALSE)
  if (f == "marquee" && !requireNamespace("marquee", quietly = TRUE))
    stop("vgr_D3: text_format = \"marquee\" kräver paketet marquee: install.packages(\"marquee\").", call. = FALSE)
  invisible(TRUE)
}

# Vilka texter webbläsaren ska radbryta. NULL med standardargumenten, så att specifikationen är oförändrad.
# title_width gäller rubrik, källa och axelrubriker, och underrubriken i diagram utan subtitle_width (kartorna)
func_d3_rubrikauto <- function(val, har_subtitle_width) {
  t <- func_d3_ar_auto(val("title_width"))
  u <- if (har_subtitle_width) func_d3_ar_auto(val("subtitle_width")) else t
  if (t || u) list(title = t, subtitle = u, caption = t, axis = t)
}

# Gör texten till markdown för marquee. Bara formatering inne i raden tolkas: punktlistor, numrerade
# listor, rubriker (#), citat och kodblock visas som vanlig text ("2025. Befolkning", "- Minskning").
# "\n" ger alltid en ny rad. Samma regler som rubrik_markdown() i funcVGR; ändra i båda paketen
func_d3_markdown <- function(text) {
  rader <- strsplit(paste(text, collapse = "\n"), "\n", fixed = TRUE)[[1]]
  rader <- trimws(rader)
  rader <- sub("^([-+*]|#{1,6}|>)(\\s|$)", "\\\\\\1\\2", rader, perl = TRUE)      # lista, rubrik, citat
  rader <- sub("^(\\d{1,9})([.)])(\\s|$)", "\\1\\\\\\2\\3", rader, perl = TRUE)   # numrerad lista
  rader <- sub("^(-{2,}|={1,}|_{3,}|\\*{3,})$", "\\\\\\1", rader, perl = TRUE)    # linje, understruken rubrik
  rader <- sub("^(`{3}|~{3}|:{3})", "\\\\\\1", rader, perl = TRUE)                # kodblock, div
  rader[!nzchar(rader)] <- "\u00a0"   # en tom rad ska inte dela upp texten i stycken
  paste(rader, collapse = "  \n")
}

func_d3_tom_text <- function(text) {
  is.null(text) || length(text) == 0 || all(is.na(text)) || identical(as.character(text), "")
}

# Delar upp texten i rader för SVG. bredd = antal (synliga) tecken, "auto" eller NULL = bara vid "\n".
# Utan formatering radbryts texten som i func_graf_* (str_wrap)
func_d3_rader <- function(text, bredd = NULL, format = "plain") {
  if (func_d3_tom_text(text)) return(list())
  if (func_d3_ar_auto(bredd)) bredd <- NULL
  if (format == "marquee") return(func_d3_rika_rader(text, bredd))
  text <- paste(text, collapse = "\n")
  rader <- if (!is.null(bredd)) stringr::str_wrap(text, width = bredd) else text
  as.list(strsplit(rader, "\n", fixed = TRUE)[[1]])
}

func_d3_rika_rader <- function(text, bredd = NULL) {
  o <- as.data.frame(marquee::marquee_parse(func_d3_markdown(text), marquee::classic_style(base_size = 10)))
  o <- o[nzchar(o$text), , drop = FALSE]
  if (nrow(o) == 0) return(list())
  tecken <- strsplit(o$text, "")
  bit    <- rep(seq_len(nrow(o)), lengths(tecken))   # vilken bit varje tecken hör till
  tecken <- unlist(tecken)
  rader  <- strsplit(paste(tecken, collapse = ""), "\n", fixed = TRUE)[[1]]
  # Raderna bryts på den synliga texten, och varje tecken får sedan tillbaka sitt format
  if (!is.null(bredd))
    rader <- unlist(lapply(rader, function(r) if (nzchar(trimws(r))) strsplit(stringr::str_wrap(r, width = bredd), "\n", fixed = TRUE)[[1]] else r))
  pos <- 0L
  lapply(rader, function(r) {
    if (!nzchar(r)) return(list(t = "", r = list()))
    ch <- strsplit(r, "")[[1]]
    id <- integer(length(ch))
    for (k in seq_along(ch)) {
      pos <<- pos + 1L
      while (pos < length(tecken) && tecken[pos] != ch[k]) pos <<- pos + 1L   # mellanslag som radbrytningen tog bort
      id[k] <- bit[pos]
    }
    k <- rle(id)
    slut <- cumsum(k$lengths)
    list(t = r, r = lapply(seq_along(slut), function(i)
      c(list(t = substr(r, slut[i] - k$lengths[i] + 1L, slut[i])), func_d3_bitformat(o[k$values[i], ]))))
  })
}

# Det som skiljer en bit från rubrikens vanliga text
func_d3_bitformat <- function(q) {
  farg <- tryCatch(grDevices::col2rgb(q$color)[, 1], error = function(e) c(0, 0, 0))
  Filter(Negate(is.null), list(
    f = if (any(farg != 0)) grDevices::rgb(farg[1], farg[2], farg[3], maxColorValue = 255),
    w = if (q$weight != 400) q$weight,
    i = if (isTRUE(q$italic)) TRUE,
    s = if (q$size != 10) round(q$size / 10, 3),
    b = if (isTRUE(as.numeric(q$baseline) != 0)) round(as.numeric(q$baseline) / 10, 3),
    u = if (isTRUE(q$underline)) TRUE,
    d = if (isTRUE(q$strikethrough)) TRUE,
    m = if (identical(q$family, "mono")) TRUE
  ))
}

# Text som ritas på ett ställe (axelrubriker, fritt placerad källa): en sträng, eller en rad med
# formatering där "\n" står kvar i texten
func_d3_enkeltext <- function(text, format = "plain") {
  if (format != "marquee" || func_d3_tom_text(text)) return(text)
  rader <- func_d3_rika_rader(text)
  bitar <- list()
  for (i in seq_along(rader)) bitar <- c(bitar, if (i > 1) list(list(t = "\n")), rader[[i]]$r)
  list(t = paste(vapply(rader, `[[`, "", "t"), collapse = "\n"), r = bitar)
}

# Texten utan formateringskoder, t.ex. till tooltipen
func_d3_ren_text <- function(text, format = "plain") {
  if (format != "marquee" || func_d3_tom_text(text)) return(text)
  paste(vapply(func_d3_rika_rader(text), `[[`, "", "t"), collapse = " ")
}

# Panelrubriker brutna efter antal tecken, med avstavning av längre ord. Faktorer behåller sin ordning.
# Samma regler som panel_bryt_tecken() i funcVGR
func_d3_bryt_panelrubriker <- function(x, bredd) {
  bryt <- function(text) vapply(text, function(t) {
    if (is.na(t)) return(NA_character_)
    b <- stringr::str_wrap(t, width = bredd)
    if (all(nchar(strsplit(b, "\n")[[1]]) <= bredd)) return(b)
    start <- seq(1, nchar(t), bredd - 1)
    delar <- substring(t, start, start + bredd - 2)
    paste0(delar, c(rep("-", length(delar) - 1), ""), collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
  if (is.factor(x)) { levels(x) <- bryt(levels(x)); x } else bryt(as.character(x))
}
