# Regressionstest för automatisk radbrytning (title_width/subtitle_width = "auto") och marquee-formatering
# (text_format = "marquee") i func_d3_*.
# Användning: Rscript tests/regression/test_rubriker.R [paketkatalog]
# Kräver marquee. Mätningarna i webbläsaren kräver chromote och Chrome eller Edge, och hoppas annars över.
# Skriver bara till en tillfällig katalog.
args <- commandArgs(trailingOnly = TRUE)
pkg <- normalizePath(if (length(args)) args[1] else ".", winslash = "/")
suppressMessages(pkgload::load_all(pkg, quiet = TRUE, export_all = TRUE))
ns <- asNamespace("funcVGRD3")
rader <- ns$func_d3_rader; spec <- ns$func_d3_spec
synlig <- function(x) vapply(x, function(r) if (is.list(r)) r$t else r, "")

fel <- 0
kontroll <- function(namn, villkor) {
  ok <- isTRUE(tryCatch(villkor, error = function(e) { message("  ", conditionMessage(e)); FALSE }))
  cat(if (ok) "OK  " else "FEL ", namn, "\n", sep = "")
  if (!ok) fel <<- fel + 1
}
avbryter <- function(uttryck, text) {
  grepl(text, tryCatch({ force(uttryck); "" }, error = conditionMessage), fixed = TRUE)
}

rubrik <- "Skillnaden i sysselsättning mellan {.#AF4278 **kvinnor med utländsk bakgrund**} och {.#006298 **män med svensk bakgrund**} består i hela Västra Götaland"
under  <- "Andel sysselsatta 20-64 år efter kön och bakgrund i *Västra Götaland*, Skaraborg, Fyrbodal, Sjuhärad och Göteborgsregionen. CO{.sub 2}"
kalla  <- "Källa: **SCB**, befolkningens arbetsmarknadsstatus (BAS), bearbetat av Samhällsanalys, Västra Götalandsregionen. Preliminära uppgifter."

# ---- Text i R ---------------------------------------------------------------------------------
kontroll("standard: str_wrap till vanliga strängar som förut",
         identical(rader("ett två tre fyra", 8), as.list(strsplit(stringr::str_wrap("ett två tre fyra", 8), "\n")[[1]])))
kontroll("\"auto\" utan formatering: bara egna radbrytningar", identical(rader("ett två tre\nfyra", "auto"), list("ett två tre", "fyra")))
for (t in c("2025. Befolkning", "- Minskning", "+ 5 procent", "# Antal", "> 65 år", "Andel * preliminär", "2025*",
            "kod_2020_region", "<15 år", "Inkomst $100 till $200"))
  kontroll(paste0("text_format = \"marquee\" ändrar inte: ", t), identical(synlig(rader(t, NULL, "marquee")), t))
for (w in c(15, 25, 60, 100)) for (t in c(rubrik, under, kalla)) {
  hel <- synlig(rader(t, NULL, "marquee"))
  r <- rader(t, w, "marquee")
  kontroll(paste("tal + marquee, bredd", w, ":", substr(t, 1, 12), "- samma rader som str_wrap av den synliga texten"),
           identical(synlig(r), strsplit(stringr::str_wrap(hel, w), "\n")[[1]]) &&
             all(vapply(r, function(x) identical(paste(vapply(x$r, `[[`, "", "t"), collapse = ""), x$t), NA)))
}
r <- rader("a {.#AF4278 **b c**} *d* CO{.sub 2} ~~e~~", NULL, "marquee")[[1]]$r
bit <- function(t) Filter(function(b) b$t == t, r)[[1]]
kontroll("färg, fetstil, kursiv, nedsänkt och genomstruken text",
         bit("b c")$f == "#AF4278" && bit("b c")$w == 700 && isTRUE(bit("d")$i) && bit("2")$b < 0 && bit("2")$s < 1 && isTRUE(bit("e")$d) &&
           identical(names(bit("a ")), "t"))
kontroll("formateringen följer med över en radbrytning",
         { x <- rader("aa {.red bb cc} dd", 6, "marquee"); length(x) > 1 && all(vapply(x, function(l) all(vapply(l$r, function(b) grepl("[bc]", b$t) == !is.null(b$f), NA)), NA)) })
kontroll("tom text ger inga rader", length(rader(NULL, "auto", "marquee")) == 0 && length(rader("", 20, "marquee")) == 0)
kontroll("tooltiptext utan koder", identical(ns$func_d3_ren_text("**Andel** CO{.sub 2}", "marquee"), "Andel CO2"))

# ---- Diagrammen -------------------------------------------------------------------------------
d <- data.frame(ar = rep(2015:2025, 2), kon = rep(c("Kvinnor", "Män"), each = 11), v = c(76:86, 82:92) / 1)
b <- transform(d[d$ar > 2021, ], ar = as.character(ar))
k <- vg_kommuner; k$v <- seq_len(nrow(k)); geo <- attr(k, "sf_column")
k2 <- rbind(transform(k, year = 2015), transform(k, year = 2025, v = rev(v)))
pkt <- suppressWarnings(sf::st_centroid(k))
A  <- list(title = rubrik, subtitle = under, caption = kalla, title_width = "auto", text_format = "marquee", font = "sans", width = 500, height = 450)
Au <- c(A, subtitle_width = "auto")
X  <- c(Au, list(x_axis_title = "År för **mätningen** enligt befolkningens arbetsmarknadsstatus, BAS, hos Statistiska centralbyrån",
                 y_axis_title = "Andel av *befolkningen* 20-64 år efter kön och bakgrund"))
typer <- list(
  linjediagram = do.call(func_d3_linjediagram, c(list(d, x_value = "ar", y_value = "v", group = "kon"), X)),
  forklaring_h = do.call(func_d3_linjediagram, c(list(d, x_value = "ar", y_value = "v", group = "kon", legend_position = "right"), X)),
  facetter     = do.call(func_d3_linjediagram, c(list(d, x_value = "ar", y_value = "v", group = "kon", facet_var = "kon"), X)),
  ytdiagram    = do.call(func_d3_ytdiagram, c(list(d, x_value = "ar", y_value = "v", group = "kon"), X)),
  stapel       = do.call(func_d3_stapeldiagram, c(list(b, x_value = "ar", y_value = "v", group = "kon"), X)),
  liggande     = do.call(func_d3_stapeldiagram, c(list(b, x_value = "ar", y_value = "v", group = "kon", horizontal = TRUE), X)),
  hantel       = do.call(func_d3_dumbbell, c(list(transform(d[d$ar %in% c(2015, 2025), ], ar = as.character(ar)), x_value = "kon", y_value = "v", group = "ar"), X)),
  spridning    = do.call(func_d3_spridningsdiagram, c(list(d, x_value = "ar", y_value = "v"), X)),
  histogram    = do.call(func_d3_histogram, c(list(d, x_value = "v"), X)),
  ladagram     = do.call(func_d3_ladagram, c(list(d, x_value = "kon", y_value = "v"), X)),
  cirkel       = do.call(func_d3_cirkeldiagram, c(list(d[d$ar == 2025, ], x_value = "kon", y_value = "v"), Au)),
  karta        = do.call(func_d3_karta, c(list(k, df_value = "v", basemap = k, geom_col = geo), A)),
  forandring   = do.call(func_d3_karta_change, c(list(k2, df_value = "v", basemap = k, geom_col = geo), A)),
  tathet       = suppressWarnings(do.call(func_d3_karta_heatmap, c(list(pkt, df_value = "v", basemap = k), A))),
  utan_format  = func_d3_linjediagram(d, x_value = "ar", y_value = "v", title = paste("2025. *Inte* tolkad", paste(rep("ord", 40), collapse = " ")),
                                      title_width = "auto", width = 500, height = 450, font = "sans")
)
linje <- function(...) spec(func_d3_linjediagram(d, x_value = "ar", y_value = "v", group = "kon", ...))
kontroll("standard: inget nytt i specifikationen", is.null(linje(title = "x")$text$auto) && identical(linje(title = "x")$text$title, list("x")))
kontroll("fel title_width avbryter", avbryter(linje(title_width = "bred"), "title_width ska vara"))
kontroll("fel subtitle_width avbryter", avbryter(linje(subtitle_width = "bred"), "subtitle_width ska vara"))
kontroll("fel text_format avbryter", avbryter(linje(text_format = "html"), "text_format ska vara"))
kontroll("underrubriken följer subtitle_width", identical(linje(title_width = "auto")$text$auto$subtitle, FALSE) && linje(subtitle_width = "auto")$text$auto$subtitle)
kontroll("kartornas underrubrik följer title_width", spec(typer$karta)$text$auto$subtitle)
kontroll("+ d3_labs(title_width = \"auto\", text_format = \"marquee\")", {
  s <- spec(d3_plot(d) + d3_line(x_value = "ar", y_value = "v") + d3_labs(title = "**x**", title_width = "auto", text_format = "marquee"))
  s$text$auto$title && s$text$title[[1]]$r[[1]]$w == 700
})

# ---- I webbläsaren ------------------------------------------------------------------------------
if (requireNamespace("chromote", quietly = TRUE) && nzchar(tryCatch(chromote::find_chrome() %||% "", error = function(e) ""))) {
  if (identical(Sys.info()[["effective_user"]], "root")) chromote::set_chrome_args(c(chromote::default_chrome_args(), "--no-sandbox"))
  kat <- tempfile("rubriker"); dir.create(kat)
  ses <- chromote::ChromoteSession$new(width = 1100, height = 800)
  js <- function(x) ses$Runtime$evaluate(paste0("JSON.stringify(", x, ")"), returnByValue = TRUE)$result$value
  visa <- function(x) {
    fil <- file.path(kat, "diagram.html"); suppressMessages(func_d3_spara(x, fil))
    ses$Page$navigate(paste0("file://", if (.Platform$OS.type == "windows") "/", normalizePath(fil, winslash = "/")))
    for (i in 1:60) { Sys.sleep(0.15); if (identical(js("!!document.querySelector('.vgr-d3-container[data-ready],.vgr-d3-container[data-error]')"), "true")) break }
    Sys.sleep(0.2)
  }
  # Textrader utanför bilden, och rubrikrader som överlappar varandra
  matt <- "(function(){var s=document.querySelector('svg.vgr-d3-svg'),W=s.getBoundingClientRect(),ut=[];
    s.querySelectorAll('text').forEach(function(t){if(t.closest('.vgr-map-area'))return;var r=t.getBoundingClientRect();
      if(r.width&&(r.left<W.left-1||r.right>W.right+1||r.top<W.top-1||r.bottom>W.bottom+1))ut.push(t.textContent.slice(0,40));});
    var T=[].filter.call(s.querySelectorAll('text'),function(t){return /sysselsättning|sysselsatta|ord ord/.test(t.textContent);});
    return {fel:(document.querySelector('[data-error]')||{getAttribute:function(){return '';}}).getAttribute('data-error'),utanfor:ut,
      rader:T.length?T[0].children.length:0,label:s.getAttribute('aria-label')};})()"
  for (n in names(typer)) {
    r <- tryCatch({ visa(typer[[n]]); jsonlite::fromJSON(js(matt)) }, error = function(e) list(fel = conditionMessage(e)))
    kontroll(sprintf("webbläsaren, %s 500 px: rubriken bruten, all text i bilden%s", n, if (length(r$utanfor)) paste0(" (", paste(r$utanfor, collapse = "; "), ")") else ""),
             identical(r$fel, "") && length(r$utanfor) == 0 && r$rader >= 2 && !grepl("[{}]|\\*\\*", r$label))
  }
  antal <- vapply(c(400, 700, 1300), function(w) {
    visa(func_d3_linjediagram(d, x_value = "ar", y_value = "v", title = rubrik, title_width = "auto", text_format = "marquee", font = "sans", width = w, height = 450))
    jsonlite::fromJSON(js(matt))$rader
  }, numeric(1))
  kontroll(paste("färre rader i ett bredare diagram:", paste(antal, collapse = ", ")), antal[1] > antal[2] && antal[2] > antal[3])
  svg <- file.path(kat, "diagram.svg"); suppressMessages(func_d3_spara(typer$linjediagram, svg))
  x <- paste(readLines(svg, encoding = "UTF-8", warn = FALSE), collapse = "")
  kontroll("SVG-filen har färgerna och bevarar mellanslagen mellan bitarna", grepl("#AF4278", x) && grepl("xml:space=\"preserve\"", x, fixed = TRUE))
  ses$close(); unlink(kat, recursive = TRUE)
} else cat("--  webbläsartesterna hoppades över (chromote eller Chrome/Edge saknas)\n")

cat(if (fel == 0) "\nAlla kontroller gick igenom\n" else paste0("\n", fel, " kontroller misslyckades\n"))
if (fel > 0) quit(status = 1)
