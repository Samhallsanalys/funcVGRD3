# Regressionstest för klassetiketterna och klassningen i kartorna (funcVGRD3 0.15.0, 2026-12-08).
# Användning: Rscript tests/regression/test_karta_klasser.R [paketkatalog]
# Ska misslyckas på grenen före rättningen och gå igenom efter. Skriver ingenting till disk. Kräver V8.
# Före: gränser med decimaler gav överlappande etiketter ("4,9-5,9", "5,9-6,9"), breaks_round_labels
# flyttade upp den nedre gränsen så att ett värde på gränsen hamnade i fel etikett, och värdena
# klassades oavrundade (4,96 visas "5,0" men färgades som "4,0-4,9"). Samma regel som func_graf_karta.
args <- commandArgs(trailingOnly = TRUE)
pkg <- normalizePath(if (length(args)) args[1] else ".", winslash = "/")
suppressMessages(pkgload::load_all(pkg, quiet = TRUE, export_all = TRUE))
ns <- asNamespace("funcVGRD3")
brp <- ns$func_d3_karta_brytpunkter
klass <- ns$func_d3_karta_klass

fel <- 0
kontroll <- function(namn, villkor) {
  ok <- isTRUE(tryCatch(villkor, error = function(e) FALSE))
  cat(if (ok) "OK  " else "FEL ", namn, "\n", sep = "")
  if (!ok) fel <<- fel + 1
}

v <- c(3.5, 4.0, 4.9, 4.96, 5.0, 5.9, 6.0, 6.95, 7.2)
b <- brp(v, "custom", c(4, 5, 6, 7), decimals = 1)
kontroll("heltalsgränser, decimalvärden: < 4 / 4,0-4,9 / 5,0-5,9 / 6,0-6,9 / 7 +",
         identical(b$labels, c("< 4", "4,0-4,9", "5,0-5,9", "6,0-6,9", "7 +")))
kontroll("4,96 (visas 5,0) klassas som 5,0-5,9", identical(b$labels[klass(4.96, b) + 1], "5,0-5,9"))
kontroll("6,95 (visas 7,0) klassas som 7 +", identical(b$labels[klass(6.95, b) + 1], "7 +"))

b2 <- brp(v, "custom", c(4, 4.9, 5.9, 6.9), decimals = 1)
kontroll("gränser 4,9/5,9/6,9 överlappar inte: 4,0-4,8 / 4,9-5,8 / 5,9-6,8",
         identical(b2$labels, c("< 4,0", "4,0-4,8", "4,9-5,8", "5,9-6,8", "6,9 +")))
kontroll("5,9 står i 5,9-6,8, inte i två etiketter", identical(b2$labels[klass(5.9, b2) + 1], "5,9-6,8"))
b3 <- brp(v, "custom", c(4, 4.9, 5.9, 6.9), decimals = 1, round_labels = TRUE)
kontroll("breaks_round_labels = TRUE ger samma etiketter (används inte längre)", identical(b3$labels, b2$labels))
kontroll("gränser med två decimaler visar två decimaler (4,25 -> 4,25-5,24)",
         identical(brp(c(3, 4.3, 5.5, 6), "custom", c(4.25, 5.25), decimals = 1)$labels,
                   c("< 4,25", "4,25-5,24", "5,25 +")))
kontroll("heltal med heltalsgränser oförändrade (< 4 / 4-7 / 8 +)",
         identical(brp(c(1, 3, 5, 7, 9, 11), "custom", c(4, 8))$labels, c("< 4", "4-7", "8 +")))

# karta.js: båda anropen av classify skickar med etiketternas decimaler (nivå- och förändringsläget)
karta_js <- paste(readLines(file.path(pkg, "inst", "js", "karta.js"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
anrop <- regmatches(karta_js, gregexpr("classify\\([^()]*\\)", karta_js))[[1]]
anrop <- anrop[!grepl("^classify\\(v, br", anrop)]   # själva definitionen
kontroll("karta.js: båda anropen av classify skickar ms.class_decimals",
         length(anrop) == 2 && all(grepl("ms\\.class_decimals\\)$", anrop)))

# karta.js: classify avrundar på samma sätt (vgrD3.roundHalfEven, som R:s round())
if (requireNamespace("V8", quietly = TRUE)) {
  las <- function(f) paste(readLines(file.path(pkg, "inst", "js", f), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  rhe <- regmatches(las("vgr_core.js"), regexpr("vgrD3\\.roundHalfEven = function \\(value, d\\) \\{[\\s\\S]*?\\n  \\};", las("vgr_core.js"), perl = TRUE))
  cls <- regmatches(las("karta.js"), regexpr("function classify\\([^)]*\\) \\{[\\s\\S]*?\\n    \\}", las("karta.js"), perl = TRUE))
  kontroll("hittar roundHalfEven och classify i JS-filerna", length(rhe) == 1 && length(cls) == 1)
  if (length(rhe) == 1 && length(cls) == 1) {
    ctx <- V8::v8()
    ctx$eval(paste("var vgrD3 = {};", rhe, cls, sep = "\n"))
    js_klass <- function(x) ctx$call("classify", x, as.list(b$breaks[is.finite(b$breaks)]), b$decimals)
    kontroll("JS: 4,96 klassas som 5,0-5,9", identical(b$labels[js_klass(4.96) + 1], "5,0-5,9"))
    kontroll("JS: alla testvärden klassas som i R",
             identical(vapply(v, js_klass, integer(1)), klass(v, b)))
  }
} else cat("V8 saknas: JS-delen hoppas över\n")

cat(if (fel == 0) "\nAlla kontroller gick igenom\n" else sprintf("\n%d kontroller misslyckades\n", fel))
quit(status = if (fel == 0) 0 else 1)
