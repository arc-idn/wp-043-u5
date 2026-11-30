# Step 4. House look of the exhibits: the centre palette by name (MNC = maroon), the chart theme with black x and y axes, the table style, number
# formats, and the helper ctab() that writes the numbers behind every table to outputs/tables/<name>.csv (the name of edition 3) and keeps the
# table for the appendix. Reads R/arc_style.R (through R/03_setup.R) and the objects of R/01_bundle.R; writes outputs/tables/*.csv as the exhibits run.
CODE <- "MNC-E-04"
# centre palette by name (maroon centre): lead = centre colour, tint, gold accent, and the fixed hues of the house palette
pal9 <- arc_palette(CODE, "cat")                         # nine series colours, in order, for unordered groups
ARC <- c(NAVY = arc_palette(CODE, "lead"), BLUE = arc_palette(CODE, "tint"), TEAL = ARC_FIX[["teal"]],
         AMBER = arc_palette(CODE, "accent"), RED = ARC_FIX[["rust"]], PURPLE = ARC_FIX[["purple"]],
         GREEN = ARC_FIX[["green"]], ORANGE = ARC_FIX[["orange"]], GREY = ARC_FIX[["grey"]])
SEVCOL <- arc_palette(CODE, "sev")                       # mild, moderate, severe: teal, gold, rust

y0 <- function() expand_limits(y = 0)
yr2 <- function(x) sprintf("%02d", x %% 100)
fmt <- function(x) formatC(as.numeric(x), format = "d", big.mark = ",")      # English format; as.numeric: a bigint count never prints as 0
rib <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")   # English format: decimal point

# ---- tables: the title of a table is its caption in the text, so the table keeps no header of its own -----------------------------------
TBLS <- list()                                       # tables kept while their figure is drawn, printed in Appendix A.1
XL <- list()                                         # every table written, for the companion workbook
nodash <- function(s) gsub(intToUtf8(8211), "-", gsub(intToUtf8(8212), ", ", s))   # no em or en dash reaches the page
# ctab(): writes the table to outputs/tables/Table_<id>.csv (the id is the text before the first full stop of the title of edition 3), keeps it in
# TBLS under the lower-case id and returns the table in house style; the note of edition 3 becomes the source note under the table.
ctab <- function(df, title = NULL, sub = NULL, note = NULL) {
  id <- sub("^(Table [A-Za-z0-9]+)[.:].*$", "\\1", title)
  d <- as.data.frame(df); d[] <- lapply(d, function(c) if (is.factor(c)) as.character(c) else c)
  if (is.character(title) && !identical(id, title)) {
    utils::write.csv(d, file.path(OUT_DIR, "tables", paste0(gsub(" ", "_", id), ".csv")), row.names = FALSE)
    XL[[gsub(" ", "_", id)]] <<- d
  }
  g <- gt::gt(d)
  if (!is.null(note)) g <- gt::tab_source_note(g, gt::md(nodash(note)))
  g <- gt_arc(g)
  if (is.character(title) && !identical(id, title)) TBLS[[tolower(sub("^Table ", "", id))]] <<- g
  g
}
