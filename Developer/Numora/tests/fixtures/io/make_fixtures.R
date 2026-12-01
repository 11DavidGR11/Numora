## ---------------------------------------------------------------------------
## make_fixtures.R -- the synthetic example files and test fixtures of the
## reading and unit checks (tests/testthat/test-io.R).
##
##   Rscript Developer/Numora/tests/fixtures/io/make_fixtures.R
##
## Every value is invented, drawn with a fixed seed: no file here comes from a
## real experiment or a real person, and running the script again rewrites the
## same files.
##
## The first six are examples of each kind of reactor BioTracker exports
## to Numora, with the columns BioTracker writes (BioTracker/R/export.R:
## numora_table_botellas(), numora_table() and numora_table_bmp()). They travel
## with the application, in Numora/ejemplos, where its README explains
## them to the user:
##
##   bottles_6x5.csv         batch bottles, one row per bottle AND sampling
##   continuous_reactor.csv  one continuous reactor, one row per sampling
##   bmp.csv                 BMP test, one row per bottle (already units)
##   bmp_codigestion.csv     BMP of a co-digestion, six bottles per mixture
##   bmp_tres_inoculos.csv   the same BMP test repeated with three inocula (blocks)
##   botellas_metanol_dosis.csv  bottles with five doses of methanol (numeric dose)
##   reactores_antes_despues.csv six reactors before and after a change (paired)
##
## The last three isolate one problem of the cells each and stay here, next to
## this script:
##
##   censored.csv            censored values and stray text in numeric columns
##   decimal_comma.csv       numbers written with a decimal comma, ";" separated
##   late_censored.xlsx      a "<0,5" below the first 1000 rows of a sheet
##   excel_es_ansi.csv       Excel in Spanish: Windows-1252, ";", decimal comma
##   excel_es_utf8_bom.csv   the same as "CSV UTF-8": UTF-8 with a BOM
##   short_header.csv        a header with one name fewer than the rows
##
## The files are UTF-8 (the column names hold accents), except
## excel_es_ansi.csv, which is Windows-1252 on purpose. Only base R is needed,
## except for late_censored.xlsx, which needs the openxlsx package; without it
## that file is left as it is.
## ---------------------------------------------------------------------------

args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
fixture_dir <- if (length(script)) dirname(normalizePath(script)) else getwd()
# Developer/Numora/tests/fixtures/io -> the root holding Developer/ and Numora/
repo_root <- normalizePath(file.path(fixture_dir, "..", "..", "..", "..", ".."))
example_dir <- file.path(repo_root, "Numora", "ejemplos")
stopifnot(dir.exists(file.path(repo_root, "Numora", "R")))
dir.create(example_dir, showWarnings = FALSE, recursive = TRUE)

write_fixture <- function(df, name, sep = ",", out_dir = fixture_dir) {
  path <- file.path(out_dir, name)
  con <- file(path, open = "wb", encoding = "UTF-8")
  on.exit(close(con))
  utils::write.table(df, con, sep = sep, row.names = FALSE, quote = TRUE,
                     na = "", fileEncoding = "", eol = "\n")
  message("written: ", path)
}

## ---------------------------------------------------------------------------
## 1. Batch bottles: 6 bottles x 5 samplings = 30 rows, 6 experimental units.
##
## The case that motivated the phase-0 fixes. BioTracker's bottle export writes
## one row per bottle and sampling, so Numora used to see 30 rows, preselect
## the bottle column as the factor or, with "tratamiento" chosen by hand, run
## Welch's t-test with N = 30 and a "moderate" confidence: every bottle counted
## five times. Now the time columns (fecha, hora, tiempo_d) are recognised and
## the analysis is blocked until the unit is named (botella: each bottle is a
## time course, whose endpoint has to be built first). Declaring every row an
## independent unit is refused here: the botella column comes back at every
## sampling, so the data contradict it.
##
## Design: 3 bottles of sludge alone (the negative control) and 3 of sludge
## with FeCl3, sampled at days 0, 3, 7, 14 and 21. All bottles are sampled at
## the same moment, so fecha, hora and tiempo_d are shared by the six rows of a
## sampling, exactly as BioTracker writes them. The cumulative methane follows
## a first-order curve, B(t) = B0 (1 - exp(-k t)), with its own B0 per bottle.
## ---------------------------------------------------------------------------
set.seed(20260924)
days <- c(0, 3, 7, 14, 21)
dates <- as.Date("2026-03-02") + days
clock <- c("10:00", "10:15", "09:50", "10:05", "10:20")
t_d <- round(days + (as.numeric(substr(clock, 1, 2)) * 60 +
                     as.numeric(substr(clock, 4, 5)) - 600) / 1440, 5)
bottles <- data.frame(
  botella = sprintf("B%d", 1:6),
  tratamiento = rep(c("Lodo", "Lodo + FeCl3"), each = 3),
  papel = rep(c("control negativo", "tratamiento"), each = 3),
  B0 = c(rnorm(3, 180, 8), rnorm(3, 210, 8)),
  stringsAsFactors = FALSE)
k <- 0.15
bottles_6x5 <- do.call(rbind, lapply(seq_len(nrow(bottles)), function(j) {
  b <- bottles[j, ]
  data.frame(
    botella = b$botella, experimento = "EXP-SYN-01",
    tratamiento = b$tratamiento, papel = b$papel,
    fecha = format(dates, "%Y-%m-%d"), hora = clock, tiempo_d = t_d,
    `CH4 acumulado (mL)` = round(pmax(0, b$B0 * (1 - exp(-k * t_d)) +
                                        rnorm(5, 0, 3)), 1),
    pH = round(7.2 - 0.1 * (b$tratamiento != "Lodo") + rnorm(5, 0, 0.05), 2),
    check.names = FALSE, stringsAsFactors = FALSE)
}))
write_fixture(bottles_6x5, "bottles_6x5.csv", out_dir = example_dir)

## ---------------------------------------------------------------------------
## 2. One continuous reactor: 3 stages x 8 samplings = 24 rows, ONE unit.
##
## BioTracker's continuous export writes one row per sampling of the steady
## state, with the stage as the factor and a sample code that never repeats.
## Numora sees 24 "units" and three groups, but all of them come from the same
## reactor, measured again and again: the stages cannot be compared with a
## test for independent groups. With sample_id taken for the identifier the
## rows are unique and placed in time, so the analysis is blocked until the
## analyst declares every row an independent unit (which, for one reactor, it
## is not). Two volatile fatty acid values are below the detection limit and
## written "<LD", as a laboratory sheet would: they are censored values.
## ---------------------------------------------------------------------------
stages <- c("Etapa 1", "Etapa 2", "Etapa 3")
n_per <- 8
stage_start <- c(0, 40, 80)                    # day each stage starts
reactor <- do.call(rbind, lapply(seq_along(stages), function(s) {
  d <- stage_start[s] + 20 + 2 * (seq_len(n_per) - 1)   # steady-state days
  data.frame(
    etapa = stages[s],
    dia = d,
    hora = sprintf("09:%02d", sample(0:59, n_per, replace = TRUE)),
    ch4 = round(c(58, 62, 65)[s] + rnorm(n_per, 0, 1.2), 1),
    agv = round(c(420, 250, 90)[s] * exp(rnorm(n_per, 0, 0.15))),
    ph = round(c(7.1, 7.3, 7.4)[s] + rnorm(n_per, 0, 0.04), 2),
    stringsAsFactors = FALSE)
}))
clock_min <- as.numeric(substr(reactor$hora, 1, 2)) * 60 +
  as.numeric(substr(reactor$hora, 4, 5))
agv <- as.character(reactor$agv)
agv[c(20, 23)] <- "<LD"                        # two late samplings of stage 3
continuous_reactor <- data.frame(
  sample_id = sprintf("R1-%03d", seq_len(nrow(reactor))),
  experimento = "R1",
  etapa = reactor$etapa,
  fecha = format(as.Date("2026-01-12") + reactor$dia, "%Y-%m-%d"),
  hora = reactor$hora,
  tiempo_d = round(reactor$dia + clock_min / 1440, 5),
  tiempo_etapa_h = round((reactor$dia - rep(stage_start, each = n_per)) * 24 +
                           clock_min / 60, 4),
  estado_estacionario = TRUE,
  `CH4 (%)` = reactor$ch4,
  `AGV (mg/L)` = agv,
  pH = reactor$ph,
  check.names = FALSE, stringsAsFactors = FALSE)
write_fixture(continuous_reactor, "continuous_reactor.csv",
              out_dir = example_dir)

## ---------------------------------------------------------------------------
## 3. BMP test: 12 bottles, one row per bottle -- already experimental units.
##
## BioTracker's BMP export reduces every bottle to its final results (BMP, net
## and gross methane, VS removal, and the first-order B0 and k), with the
## material as the factor. There is no time column and the bottle code never
## repeats: the analysis runs without any declaration, on 12 units. The
## inoculum blanks are not exported (they were already subtracted).
## Materials: microcrystalline cellulose (the positive control) and three
## substrates, three bottles each.
## ---------------------------------------------------------------------------
materials <- c("Celulosa", "Lodo A", "Lodo B", "Paja")
bmp_mean <- c(350, 280, 240, 260)
bmp <- do.call(rbind, lapply(seq_along(materials), function(m) {
  b <- rnorm(3, bmp_mean[m], 12)
  vs <- 0.5                                          # g VS per bottle
  net <- b * vs
  data.frame(
    material = materials[m],
    tipo = if (m == 1) "control" else "sustrato",
    bmp = round(b, 1), net = round(net, 1),
    gross = round(net + 45 + rnorm(3, 0, 3), 1),
    vs_rem = round(c(92, 55, 48, 41)[m] + rnorm(3, 0, 2), 1),
    B0 = round(b * 1.03 + rnorm(3, 0, 4), 1),
    k = round(c(0.35, 0.22, 0.18, 0.12)[m] + rnorm(3, 0, 0.01), 3),
    stringsAsFactors = FALSE)
}))
bmp_out <- data.frame(
  botella = sprintf("B%02d", seq_len(nrow(bmp))),
  experimento = "BMP-SYN-01",
  material = bmp$material,
  tipo = bmp$tipo,
  `BMP (NmL CH4/g SV)` = bmp$bmp,
  `CH4 neto (NmL)` = bmp$net,
  `CH4 bruto (NmL)` = bmp$gross,
  `eliminacion SV (%)` = bmp$vs_rem,     # written without accent, as BioTracker
  `B0 (NmL/g SV)` = bmp$B0,
  `k (1/d)` = bmp$k,
  `S/I` = 2,
  check.names = FALSE, stringsAsFactors = FALSE)
write_fixture(bmp_out, "bmp.csv", out_dir = example_dir)

## ---------------------------------------------------------------------------
## 4. Censored values and stray text: 2 treatments x 6 replicates = 12 rows.
##
## "CH4 (mL)" is clean. "H2S (ppm)" holds 8 figures and 4 censored values
## written four different ways ("<0,5", "< 0.5", "n.d.", "BDL"): the column is
## offered as a response, marked, and blocked until they are resolved at the
## source or declared missing. "NH4 (mg/L)" holds 10 figures and two cells
## that are not numbers ("error", "-"): they become missing values, and the
## count is reported.
## ---------------------------------------------------------------------------
h2s <- as.character(round(c(rnorm(6, 3, 0.6), rnorm(6, 1.5, 0.4)), 2))
h2s[c(4, 9, 11, 12)] <- c("<0,5", "< 0.5", "n.d.", "BDL")
nh4 <- as.character(round(c(rnorm(6, 850, 40), rnorm(6, 700, 40))))
nh4[c(3, 8)] <- c("error", "-")
censored <- data.frame(
  tratamiento = rep(c("A", "B"), each = 6),
  replica = rep(1:6, 2),
  `CH4 (mL)` = round(c(rnorm(6, 180, 9), rnorm(6, 205, 9)), 1),
  `H2S (ppm)` = h2s,
  `NH4 (mg/L)` = nh4,
  check.names = FALSE, stringsAsFactors = FALSE)
write_fixture(censored, "censored.csv")

## ---------------------------------------------------------------------------
## 5. Decimal comma: the way a Spanish-locale spreadsheet saves a CSV, with
## ";" between fields and "," as decimal mark. Read with dec = "." the
## numbers stay text and the columns are blocked; read with dec = "," they are
## numbers.
## ---------------------------------------------------------------------------
comma <- data.frame(
  tratamiento = rep(c("Control", "Pretratado"), each = 5),
  replica = rep(1:5, 2),
  `ST (%)` = round(c(rnorm(5, 12.4, 0.5), rnorm(5, 11.1, 0.5)), 2),
  `SV (%ST)` = round(c(rnorm(5, 71.5, 1.5), rnorm(5, 68.2, 1.5)), 1),
  check.names = FALSE, stringsAsFactors = FALSE)
for (col in c("ST (%)", "SV (%ST)")) {
  comma[[col]] <- sub(".", ",", format(comma[[col]], trim = TRUE), fixed = TRUE)
}
write_fixture(comma, "decimal_comma.csv", sep = ";")

## ---------------------------------------------------------------------------
## 6. A censored value below the first 1000 rows of an Excel sheet.
##
## readxl guesses the type of a column from its first 1000 rows by default: a
## "<0,5" written in row 1101 of a column of numbers became a silent NA.
## read_dataset() guesses from every row, so the column is read as text and
## the censored cell is found. The numbers are written as numeric cells and
## the censored value as a text cell, as a laboratory sheet holds them.
## ---------------------------------------------------------------------------
if (requireNamespace("openxlsx", quietly = TRUE)) {
  n <- 1200
  late <- data.frame(grupo = rep(c("A", "B"), length.out = n),
                     y = round(rnorm(n, 10, 2), 2),
                     stringsAsFactors = FALSE)
  late$y[1100] <- NA
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "datos")
  openxlsx::writeData(wb, "datos", late)
  openxlsx::writeData(wb, "datos", "<0,5", startCol = 2, startRow = 1100 + 1)
  path <- file.path(fixture_dir, "late_censored.xlsx")
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  message("written: ", path)
} else {
  message("openxlsx is not installed: late_censored.xlsx left as it is.")
}

## ---------------------------------------------------------------------------
## 7. Two CSV files as Excel in Spanish saves them: ";" between fields, a
## decimal comma, accents in the names and the levels, Windows line ends.
##
##   excel_es_ansi.csv      "CSV (delimitado por comas)": Windows-1252
##   excel_es_utf8_bom.csv  "CSV UTF-8 (delimitado por comas)": UTF-8 with BOM
##
## The first one did not load at all ("input string 3 is invalid UTF-8"); the
## second loaded with its numbers as text until the decimal mark was changed.
## Both now load with sep and dec in "auto" (read_dataset()). Written byte by
## byte, with no random value, so the bytes are exactly those of Excel.
## ---------------------------------------------------------------------------
excel_es_lines <- c(
  "Tratamiento;Réplica;Metano (mL);pH;Observación",
  "Control;1;152,3;7,12;sin incidencias",
  "Control;2;148,9;7,08;sin incidencias",
  "Control;3;155,1;7,15;espuma leve",
  "Digestión térmica;1;181,4;7,31;sin incidencias",
  "Digestión térmica;2;176,0;7,27;sin incidencias",
  "Digestión térmica;3;184,7;7,35;presión alta",
  "Ultrasonidos;1;169,8;7,20;sin incidencias",
  "Ultrasonidos;2;172,5;7,22;sin incidencias",
  "Ultrasonidos;3;166,2;7,18;sin incidencias")
excel_es_text <- paste0(paste(enc2utf8(excel_es_lines), collapse = "\r\n"), "\r\n")
writeBin(iconv(excel_es_text, "UTF-8", "CP1252", toRaw = TRUE)[[1]],
         file.path(fixture_dir, "excel_es_ansi.csv"))
writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(excel_es_text)),
         file.path(fixture_dir, "excel_es_utf8_bom.csv"))
message("written: excel_es_ansi.csv, excel_es_utf8_bom.csv")

## ---------------------------------------------------------------------------
## 8. A header with one name fewer than the rows have fields.
##
##   short_header.csv   ";" and decimal comma, the pH column has no name
##
## A column added to the sheet without writing its name in the header. With
## one name fewer, read.table() took the first column for row names without a
## word: the bottle codes vanished and every name moved one column to the
## left ("tratamiento" held the methane, "CH4 (mL)" the pH). With a repeated
## first value it failed ("duplicate 'row.names' are not allowed"). Now the
## header names the first columns and the fourth one is called V4
## (read_dataset()). Written byte by byte, with no random value.
## ---------------------------------------------------------------------------
short_header_lines <- c(
  "botella;tratamiento;CH4 (mL)",
  "B1;Control;152,3;7,12",
  "B2;Control;148,9;7,08",
  "B3;Control;155,1;7,15",
  "B4;FeCl3;181,4;7,31",
  "B5;FeCl3;176,0;7,27",
  "B6;FeCl3;184,7;7,35")
writeBin(charToRaw(paste0(paste(short_header_lines, collapse = "\n"), "\n")),
         file.path(fixture_dir, "short_header.csv"))
message("written: short_header.csv")

## ---------------------------------------------------------------------------
## 9. BMP of a co-digestion: 4 mixtures x 6 bottles = 24 rows, 24 units.
##
## Sludge alone (the reference) and sludge with 10, 20 and 30 % grease (VS
## basis), six bottles each, one row per bottle as BioTracker's BMP export
## writes it. Six replicates is what the sensitivity analysis needs: with a
## smallest group of 5 or more the robust estimand and the extremes scenario
## exist, so the "Sensitivity" tab of the results appears (the guide's
## 12_sensibilidad). One 30 % bottle is partly inhibited, an extreme that
## the primary analysis keeps and one scenario leaves out. Its own seed, so
## the files above do not change when this block changes.
## ---------------------------------------------------------------------------
set.seed(2026)
mixtures <- c("Lodo", "Lodo + 10 % grasa", "Lodo + 20 % grasa",
              "Lodo + 30 % grasa")
codig_mean <- c(310, 352, 381, 398)
codig <- do.call(rbind, lapply(seq_along(mixtures), function(m) {
  b <- rnorm(6, codig_mean[m], 14)
  data.frame(mezcla = mixtures[m], bmp = b,
             k = c(0.24, 0.22, 0.20, 0.17)[m] + rnorm(6, 0, 0.012),
             stringsAsFactors = FALSE)
}))
codig$bmp[24] <- 268        # the inhibited bottle (30 % grease)
codig$k[24] <- 0.09
codig_out <- data.frame(
  botella = sprintf("C%02d", seq_len(nrow(codig))),
  experimento = "BMP-CODIG-01",
  mezcla = codig$mezcla,
  `BMP (NmL CH4/g SV)` = round(codig$bmp, 1),
  `k (1/d)` = round(codig$k, 3),
  `S/I` = 2,
  check.names = FALSE, stringsAsFactors = FALSE)
write_fixture(codig_out, "bmp_codigestion.csv", out_dir = example_dir)

## ---------------------------------------------------------------------------
## 10. BMP repeated with three inocula: 3 substrates x 3 inocula x 3 bottles.
##
## The same BMP test set up three times, each time with a different inoculum
## (Numora 2.8.0, «Bloque»). The inoculum moves every bottle of its run
## (here from -35 to +45 NmL/g VS), more than the substrates differ: ignoring
## it, the differences between substrates drown in the spread of the
## inocula; with «inoculo» as the block they come out clearly. Its own seed,
## so the files above do not change when this block changes.
## ---------------------------------------------------------------------------
set.seed(2030)
inocula <- c("Inóculo A", "Inóculo B", "Inóculo C")
substrates <- c("Lodo", "Lodo + 10 % grasa", "Lodo + 20 % grasa")
inoc <- expand.grid(botella = 1:3, inoculo = inocula, sustrato = substrates,
                    stringsAsFactors = FALSE)
inoc_shift <- c(-35, 0, 45)[match(inoc$inoculo, inocula)]
inoc_eff <- c(0, 22, 40)[match(inoc$sustrato, substrates)]
inoc_out <- data.frame(
  botella = sprintf("I%02d", seq_len(nrow(inoc))),
  experimento = "BMP-INOC-01",
  inoculo = inoc$inoculo,
  sustrato = inoc$sustrato,
  `BMP (NmL CH4/g SV)` = round(310 + inoc_shift + inoc_eff + stats::rnorm(nrow(inoc), 0, 12), 1),
  `S/I` = 2,
  check.names = FALSE, stringsAsFactors = FALSE)
write_fixture(inoc_out, "bmp_tres_inoculos.csv", out_dir = example_dir)

## ---------------------------------------------------------------------------
## 11. Bottles with five doses of methanol: 5 doses x 3 bottles = 15 units.
##
## One row per bottle with its endpoints (Numora 2.9.0, «numeric dose»): the
## methane produced falls with the dose and its spread grows with it; the
## volatile fatty acids rise. A line describes both (lack of fit far from
## significant), and the two responses go together (a negative Spearman
## correlation). Its own seed, so the files above do not change when this
## block changes.
## ---------------------------------------------------------------------------
set.seed(2031)
dose_levels <- c(0, 0.5, 1, 2, 4)
dos <- data.frame(dosis = rep(dose_levels, each = 3))
dos_out <- data.frame(
  botella = sprintf("M%02d", seq_len(nrow(dos))),
  experimento = "BOT-METANOL-01",
  `metanol (g/L)` = dos$dosis,
  `CH4 acumulado (mL)` = round(210 - 22 * dos$dosis + stats::rnorm(nrow(dos), 0, 6 + 2.5 * dos$dosis), 1),
  `AGV (mg/L)` = round(250 + 70 * dos$dosis + stats::rnorm(nrow(dos), 0, 35), 0),
  check.names = FALSE, stringsAsFactors = FALSE)
write_fixture(dos_out, "botellas_metanol_dosis.csv", out_dir = example_dir)

## ---------------------------------------------------------------------------
## 12. Six trickle-bed reactors before and after adding trace elements.
##
## Two rows per reactor, one per condition, each the steady-state value
## (Numora 3.0.0, «the same units under each condition»). The reactors differ
## far more between them than the change moves each one: paired, the gain is
## clear; compared as independent groups, it is lost in the spread. Its own
## seed, so the files above do not change when this block changes.
## ---------------------------------------------------------------------------
set.seed(2332)
n_r <- 6
r_base <- stats::rnorm(n_r, 0, 1)
pa <- expand.grid(reactor = sprintf("R%d", seq_len(n_r)),
                  condicion = c("antes", "después"), stringsAsFactors = FALSE)
i_r <- match(pa$reactor, sprintf("R%d", seq_len(n_r)))
after <- pa$condicion == "después"
pa_out <- data.frame(
  reactor = pa$reactor,
  experimento = "TBR-OLIGO-01",
  `condición` = pa$condicion,
  `CH4 en el biogás (%)` = round(88 + 3 * r_base[i_r] + 2.2 * after + stats::rnorm(nrow(pa), 0, 0.5), 1),
  `productividad de CH4 (L/L·d)` = round(2.4 + 0.6 * r_base[i_r] + 0.25 * after + stats::rnorm(nrow(pa), 0, 0.08), 2),
  check.names = FALSE, stringsAsFactors = FALSE)
write_fixture(pa_out, "reactores_antes_despues.csv", out_dir = example_dir)

## ---------------------------------------------------------------------------
## 13. Twelve digesters followed for four weeks: three conditions (control,
## iron, iron + nickel), four reactors each, sampled on eight days
## with two samplings lost.
##
## Every reactor is one curve (Numora 1.0.1, «Curves»): the methane yield
## climbs in all of them, faster with iron + nickel; the pH barely moves. The
## reactors start at different heights, so their samplings are not
## replicates. Its own seed, so the files above do not change.
## ---------------------------------------------------------------------------
set.seed(2610)
cu_days <- c(0, 3, 7, 10, 14, 17, 21, 28)
cu_conds <- c("control", "Fe", "Fe + Ni")
cu <- do.call(rbind, lapply(seq_along(cu_conds), function(j) {
  do.call(rbind, lapply(1:4, function(i) {
    lev <- stats::rnorm(1, 180, 15)
    slope <- stats::rnorm(1, 3, 0.6) + c(0, 0.6, 2.2)[j]
    e <- as.numeric(stats::arima.sim(list(ar = 0.5), length(cu_days), sd = 6))
    data.frame(reactor = sprintf("D%d", (j - 1) * 4 + i),
               `condición` = cu_conds[j], `día` = cu_days,
               `rendimiento de CH4 (mL/g SV)` = round(lev + slope * cu_days + e, 0),
               pH = round(stats::rnorm(1, 7.4, 0.08) + stats::rnorm(length(cu_days), 0, 0.04), 2),
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
}))
cu <- cu[-c(13, 61), ]
write_fixture(cu, "reactores_curvas.csv", out_dir = example_dir)
