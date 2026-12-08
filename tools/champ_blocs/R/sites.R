# Site codes and protocol region for the indicator scripts, replacing the
# hard-coded site lists of cb_ivr.r and cb_dissimilarity.r.
#
# - Sites already followed in ESTAMP V1 keep their historical code (and so the
#   site/date keys the scripts use for data fixes): data/sites.csv, first match
#   wins, in the order of the former if/else chain.
# - Any other habitat gets a code built from the data: territory code (prefix
#   of "code site") + habitat name in CamelCase, e.g. ORNE_LucSurMer.
# - The region no longer comes from the site: it comes from the protocol.

# Reference table: field (habitat or site) ; pattern (fixed text) ; code ; label.
read_site_table <- function(path) {
  x <- readLines(path, warn = FALSE, encoding = "UTF-8")
  parts <- strsplit(x[-1], ";", fixed = TRUE)
  tab <- as.data.frame(do.call(rbind, parts), stringsAsFactors = FALSE)
  names(tab) <- strsplit(x[1], ";", fixed = TRUE)[[1]]
  tab[] <- lapply(tab, function(v) { Encoding(v) <- "UTF-8"; v })
  tab
}

# Habitat name without the "(champ de blocs)" suffixes.
habitat_label <- function(habitat) {
  x <- gsub("\\s*\\(champs? (de )?blocs?\\)", "", habitat)
  trimws(gsub("\\s+", " ", x))
}

# CamelCase ASCII name, e.g. "Saint-Aubin-sur-Mer" -> "SaintAubinSurMer".
# Accents are folded with chartr, not iconv, so the result does not depend on
# the locale.
camel_ascii <- function(x) {
  from <- "\u00e0\u00e2\u00e4\u00e7\u00e9\u00e8\u00ea\u00eb\u00ee\u00ef\u00f4\u00f6\u00f9\u00fb\u00fc\u00ff\u00c0\u00c2\u00c4\u00c7\u00c9\u00c8\u00ca\u00cb\u00ce\u00cf\u00d4\u00d6\u00d9\u00db\u00dc"
  to <- "aaaceeeeiioouuuyAAACEEEEIIOOUUU"
  x <- chartr(enc2utf8(from), to, enc2utf8(x))
  words <- strsplit(gsub("[^A-Za-z0-9]+", " ", x), " ", fixed = TRUE)
  vapply(words, function(w) {
    w <- w[w != ""]
    paste0(toupper(substr(w, 1, 1)), substr(w, 2, nchar(w)), collapse = "")
  }, character(1))
}

# Site code (analysis key, "TERR_Name": the scripts split it on non-alphanumeric
# characters) and site label (plots, reports) for each row.
site_names <- function(zone_habitat, code_site, site, table_path) {
  tab <- read_site_table(table_path)
  code <- rep(NA_character_, length(zone_habitat))
  label <- rep(NA_character_, length(zone_habitat))
  for (i in seq_len(nrow(tab))) {
    target <- if (tab$field[i] == "site") site else zone_habitat
    hit <- is.na(code) & !is.na(target) & grepl(tab$pattern[i], target, fixed = TRUE)
    code[hit] <- tab$code[i]
    label[hit] <- tab$label[i]
  }
  new <- is.na(code)
  terr <- toupper(sub("_.*$", "", code_site[new]))
  terr[is.na(terr) | !grepl("^[A-Z0-9]+$", terr)] <- "XXXX"
  label[new] <- habitat_label(zone_habitat[new])
  # No habitat: fall back on the site name, so the code never ends with "_".
  label[new][is.na(label[new]) | label[new] == ""] <- ifelse(is.na(site[new]), "Inconnu", site[new])[is.na(label[new]) | label[new] == ""]
  code[new] <- paste0(terr, "_", camel_ascii(label[new]))
  code[new][grepl("_$", code[new])] <- paste0(code[new][grepl("_$", code[new])], "Inconnu")
  list(code = code, label = label)
}

# Region used by cb_dissimilarity.r, from the protocol of the fiche:
# - "Bretagne": ESTAMP V1 Brittany protocol, which did not record oysters,
#   mussels, hermellas, hydroids and some mobile species;
# - "EGMP.BASQ": protocols recording every species, i.e. the V1 Pertuis / Pays
#   basque protocol and the V2 national protocol (2023).
# In the V1 history, the protocol and the former site list give the same region.
# Fiches without a QECB protocol fall back on the territory, as before.
protocol_region <- function(type_protocole, site_code) {
  south <- substr(site_code, 1, 4) %in% c("EGMP", "BASQ")
  out <- ifelse(south, "EGMP.BASQ", "Bretagne")
  p <- ifelse(is.na(type_protocole), "", type_protocole)
  out[grepl("Bretagne", p, fixed = TRUE)] <- "Bretagne"
  out[grepl("Pertuis|Pays Basque|national", p)] <- "EGMP.BASQ"
  out
}
