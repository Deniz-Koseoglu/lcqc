#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#LABELS of the exports for a LIMS (Phase 6 part 2, design/phase6_trending_exports_testmixes_spec.md 3, 6), in
#English, Russian and Turkish. Rows are added to lcqc_labels() by .lcqc_label_table() (R/labels.R). Non-ASCII
#characters are escaped (\uXXXX) so the source stays ASCII.
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#The rows: data.frame(what, code, en, ru, tr), as .lcqc_label_rows().
.lcqc_export_label_rows <- function() {
  data.frame(what = character(), code = character(), en = character(), ru = character(), tr = character(),
             stringsAsFactors = FALSE)
}
