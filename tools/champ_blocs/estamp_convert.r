# Command-line entry point used by the Galaxy tools when the input is an
# ESTAMP V2 export. Writes ficheterrain.csv, champbloc_ivr.csv and
# champbloc_qecb.csv (V1 format, history included) into --out-dir.
#
# Rscript estamp_convert.r --export export.csv --blocs bloc_Q1.csv,...,bloc_Q5.csv
#   [--history-dir data/estamp_v1] [--out-dir converted]
#   [--include-drafts] [--sep auto|";"|","|tab|"|"] [--encoding UTF-8|CP1252]

args <- commandArgs(trailingOnly = FALSE)
# Rscript writes the spaces of the script path as "~+~" in --file
script_dir <- dirname(normalizePath(gsub("~+~", " ", sub("^--file=", "", grep("^--file=", args, value = TRUE)), fixed = TRUE)))
source(file.path(script_dir, "R", "estamp_v2_to_v1.R"))

cli <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  i <- match(paste0("--", name), cli)
  if (is.na(i) || i == length(cli)) default else cli[i + 1]
}

export_path <- opt("export")
bloc_paths <- strsplit(opt("blocs", ""), ",", fixed = TRUE)[[1]]
if (is.null(export_path) || length(bloc_paths) != 5) {
  stop("Usage: --export <export.csv> --blocs <bloc_Q1.csv,...,bloc_Q5.csv> [--out-dir dir]", call. = FALSE)
}

tables <- convert_estamp_v2(
  export_path, bloc_paths,
  history_dir = opt("history-dir", file.path(script_dir, "data", "estamp_v1")),
  include_drafts = "--include-drafts" %in% cli,
  sep = opt("sep", "auto")
)
out <- write_estamp_v1(tables, opt("out-dir", "."), toupper(opt("encoding", "UTF-8")))
message(paste(sprintf("%s : %d lignes", basename(out), vapply(tables, nrow, integer(1))), collapse = "\n"))
