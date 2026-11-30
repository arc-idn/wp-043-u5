# Step 9. Companion workbook: every table of the paper as one sheet (outputs/u5_jkn_report_tables.xlsx), under the id of the table of edition 3.
# Reads the record of tables XL (R/04_house.R); writes the file to outputs/.
write_workbook <- function() {
  invisible({
    sheets <- lapply(XL, as.data.frame)
    names(sheets) <- make.unique(substr(names(sheets), 1, 31), sep = "_")
    writexl::write_xlsx(sheets, file.path(OUT_DIR, "u5_jkn_report_tables.xlsx"))
  })
}
