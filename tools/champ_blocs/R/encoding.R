# Encoding of a CSV file given to the tools: UTF-8 (with or without BOM) or,
# failing that, Latin-1 as the original V1 exports (Windows "ANSI").
input_encoding <- function(path) {
  bytes <- readBin(path, "raw", file.info(path)$size)
  if (length(bytes) >= 3 && identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) return("UTF-8-BOM")
  if (validUTF8(rawToChar(bytes[bytes != as.raw(0)]))) "UTF-8" else "Latin1"
}
