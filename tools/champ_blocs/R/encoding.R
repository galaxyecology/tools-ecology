# Galaxy jobs can run in the C locale, where R stops reading a file at its first
# accented character: switch to a UTF-8 locale when one is available.
if (!l10n_info()$`UTF-8`) {
  for (loc in c("C.UTF-8", "C.utf8", "en_US.UTF-8")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break
  }
  # without one, R would silently read only the start of the files: better stop
  if (!l10n_info()$`UTF-8`) stop("No UTF-8 locale available on this server (C.UTF-8 or en_US.UTF-8 needed).", call. = FALSE)
}

# Encoding of a CSV file given to the tools: UTF-8 (with or without BOM) or,
# failing that, Latin-1 as the original V1 exports (Windows "ANSI").
input_encoding <- function(path) {
  bytes <- readBin(path, "raw", file.info(path)$size)
  if (length(bytes) >= 3 && identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) return("UTF-8-BOM")
  if (validUTF8(rawToChar(bytes[bytes != as.raw(0)]))) "UTF-8" else "Latin1"
}
