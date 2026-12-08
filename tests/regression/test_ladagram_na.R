# Regressionstest för func_d3_ladagram() (funcVGRD3 0.15.0, beslut 2026-12-08).
# Användning: Rscript tests/regression/test_ladagram_na.R [paketkatalog]
# Ska misslyckas på grenen före rättningen och gå igenom efter. Skriver ingenting till disk.
# Före: med sort_by på namn sorterades kategorin "NA" in bland de andra; texten "NA" i group
# krävde en egen färg i namngivna colors; tomma data gav ett tomt diagram utan varning; rader med
# NA i interactive_filter_column försvann utan meddelande.
args <- commandArgs(trailingOnly = TRUE)
pkg <- normalizePath(if (length(args)) args[1] else ".", winslash = "/")
suppressMessages(pkgload::load_all(pkg, quiet = TRUE))

fel <- 0
kontroll <- function(namn, villkor) {
  ok <- isTRUE(tryCatch(villkor, error = function(e) FALSE))
  cat(if (ok) "OK  " else "FEL ", namn, "\n", sep = "")
  if (!ok) fel <<- fel + 1
}
spec <- function(...) {
  s <- suppressMessages(suppressWarnings(func_d3_spec(func_d3_ladagram(...))))
  s$categories <- unlist(s$categories)   # en lista i specen
  s
}

set.seed(1)
df <- data.frame(kat = rep(c("Z", "NA", NA, "A"), each = 5), grp = rep(c("g1", "NA", NA, "g2"), 5),
                 ar = rep(c(2023, 2024, NA, 2024, 2023), 4), v = round(runif(20, 1, 10), 1),
                 stringsAsFactors = FALSE)

s <- tryCatch(spec(df = df, x_value = "kat", y_value = "v"), error = function(e) e)
kontroll("texten \"NA\" och NA i x_value ger en kategori \"NA\", sist",
         !inherits(s, "error") && sum(s$categories == "NA") == 1 && identical(tail(s$categories, 1), "NA"))
for (srt in c("name_asc", "name_desc", "value_asc", "value_desc")) {
  s <- tryCatch(spec(df = df, x_value = "kat", y_value = "v", sort_by = srt), error = function(e) e)
  kontroll(paste0("sort_by = \"", srt, "\": \"NA\" står sist"),
           !inherits(s, "error") && identical(tail(s$categories, 1), "NA"))
}

# Grupp: namngivna färger behöver ingen färg för "NA" (den är grå)
s <- tryCatch(spec(df = df, x_value = "kat", y_value = "v", group = "grp",
                   colors = c(g1 = "#1f77b4", g2 = "#ff7f0e")), error = function(e) e)
kontroll("texten \"NA\" och NA i group ger inget fel med namngivna färger", !inherits(s, "error"))

# Tomma data: varning och NULL redan vid anropet (som func_graf_ladagram)
w <- NULL
r <- withCallingHandlers(func_d3_ladagram(df = df[0, ], x_value = "kat", y_value = "v"),
                         warning = function(x) { w <<- conditionMessage(x); invokeRestart("muffleWarning") })
kontroll("tomma data ger NULL", is.null(r))
kontroll("tomma data ger en varning", !is.null(w) && grepl("no values", w))
w <- NULL
r <- withCallingHandlers(func_d3_ladagram(df = transform(df, v = NA_real_), x_value = "kat", y_value = "v"),
                         warning = function(x) { w <<- conditionMessage(x); invokeRestart("muffleWarning") })
kontroll("bara NA i y_value ger NULL och en varning", is.null(r) && !is.null(w))

# Felaktiga anrop ska ge sitt vanliga fel när objektet byggs, inte NULL (refuter 2026-12-08)
# Felet kan komma vid anropet (tomma data: objektet byggs direkt) eller när objektet byggs
bygg_fel <- function(...) tryCatch({
  r <- suppressMessages(suppressWarnings(func_d3_ladagram(...)))
  if (is.null(r)) return("NULL")
  suppressMessages(suppressWarnings(func_d3_spec(r))); "inget fel"
}, error = function(e) conditionMessage(e))
kontroll("y_value som text ger felet om numerisk kolumn",
         grepl("numeric", bygg_fel(df = data.frame(v = c("1", "2")), y_value = "v")))
kontroll("y_value med bara NA (logisk) ger felet om numerisk kolumn",
         grepl("numeric", bygg_fel(df = data.frame(v = c(NA, NA)), y_value = "v")))
kontroll("tomma data och en saknad kolumn ger felet om kolumnen",
         grepl("Missing columns", bygg_fel(df = df[0, ], x_value = "finns_inte", y_value = "v")))
kontroll("tomma data och felaktigt sort_by ger sort_by-felet",
         !identical(bygg_fel(df = df[0, ], x_value = "kat", y_value = "v", sort_by = "xx"), "NULL"))
# Alla övriga argumentkontroller gäller också vid tomma data (refuter runda 2, 2026-12-08)
for (fall in list(list(legend_position = "xx"), list(box_whisker_range = -1), list(facet_scales = "xx"),
                  list(show_major_grid = "z"))) {
  r <- do.call(bygg_fel, c(list(df = df[0, ], x_value = "kat", y_value = "v"), fall))
  kontroll(paste0("tomma data och ", names(fall), " = ", deparse(fall[[1]]), " ger ett fel, inte NULL"),
           !r %in% c("NULL", "inget fel"))
}
kontroll("tomma data med debug = TRUE ger inte NULL",
         !is.null(suppressMessages(suppressWarnings(func_d3_ladagram(df = df[0, ], x_value = "kat", y_value = "v", debug = TRUE)))))

# NA i filterkolumnen: varning om att raderna inte kan visas
w <- character(0)
invisible(withCallingHandlers(suppressMessages(func_d3_spec(func_d3_ladagram(df = df, x_value = "kat", y_value = "v",
                                                                              interactive_filter_column = "ar"))),
                              warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") }))
kontroll("NA i interactive_filter_column ger en varning", any(grepl("interactive_filter_column", w)))

cat(if (fel == 0) "\nAlla kontroller gick igenom\n" else sprintf("\n%d kontroller misslyckades\n", fel))
quit(status = if (fel == 0) 0 else 1)
