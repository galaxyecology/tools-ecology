# Conversion of ESTAMP V2 exports (national protocol 2023) into the ESTAMP V1
# files read by the EVAL'HABLOC tools: ficheterrain.csv, champbloc_ivr.csv,
# champbloc_qecb.csv.
#
# The conversion rules were agreed with the OFB and the MNHN (see README).
# Base R only, so the Galaxy requirements of the existing tools are enough.
# Non-ASCII literals are written as \u escapes so the script behaves the same
# whatever the locale of the Galaxy job.

# ---------------------------------------------------------------------------
# Rules
# ---------------------------------------------------------------------------

# Declare strings as UTF-8 (their bytes already are) so that comparisons work
# in a C locale too, where \u literals are not marked.
mark_utf8 <- function(x) {
  Encoding(x) <- "UTF-8"
  x
}

BLOC_FIXE <- mark_utf8("Bloc fix\u00e9")
RETOURNE <- mark_utf8("Retourn\u00e9")
NON_RETOURNE <- mark_utf8("Non retourn\u00e9")
FACE_SUP <- mark_utf8("face sup\u00e9rieure")
FACE_INF <- mark_utf8("face inf\u00e9rieure")

# Offset for the numeric fiche ids of V2 sorties: V1 ids are ~370 000-570 000.
V2_ID_OFFSET <- 9000000

# Numeric fiche id per "Libelle de sortie".
# The ids are stable within one run only (rank of the sorted labels); a hash of
# the label would keep them stable across runs.
make_fiche_ids <- function(libelles) {
  u <- sort(unique(libelles), method = "radix")  # radix: same order whatever the locale of the job
  V2_ID_OFFSET + match(libelles, u)
}

# Keep or drop draft fiches ("Brouillon"), warning with the number dropped.
filter_fiches <- function(export, include_drafts = FALSE) {
  if (include_drafts || is.null(export$Etat)) return(export)
  drafts <- !is.na(export$Etat) & export$Etat == "Brouillon"
  if (any(drafts)) {
    warning(sprintf("%d fiche(s) en brouillon \u00e9cart\u00e9e(s) (option \u00ab inclure les brouillons \u00bb d\u00e9coch\u00e9e).",
                    sum(drafts)), call. = FALSE)
  }
  export[!drafts, , drop = FALSE]
}

# Block number over the whole sortie, from the per-quadrat number of V2.
# Mobile block n of quadrat k -> 2 (k - 1) + n ; fixed block or bedrock of
# quadrat k -> k. Any other case (second fixed block, missing value) -> NA.
renumber_bloc <- function(type_bloc, nomquadrat, numero) {
  k <- suppressWarnings(as.integer(sub("^Q", "", nomquadrat)))
  n <- suppressWarnings(as.integer(sub(" .*$", "", numero)))
  mobile <- !is.na(type_bloc) & type_bloc == "Bloc mobile"
  fixe <- !is.na(type_bloc) & type_bloc %in% c(BLOC_FIXE, "Roche en place")
  out <- rep(NA_integer_, length(k))
  ok_m <- mobile & !is.na(k) & k %in% 1:5 & n %in% 1:2
  ok_f <- fixe & !is.na(k) & k %in% 1:5 & n %in% 1L
  out[ok_m] <- 2L * (k[ok_m] - 1L) + n[ok_m]
  out[ok_f] <- k[ok_f]
  out
}

# Dominant colour expected by cb_dissimilarity.r, from the V2 block state
# (MNHN rule): turned -> "Verte" (accolement correction applied),
# not turned -> "Brune" (no correction).
etat_to_couleur <- function(etat) {
  out <- rep(NA_character_, length(etat))
  out[!is.na(etat) & etat == RETOURNE] <- "Verte"
  out[!is.na(etat) & etat == NON_RETOURNE] <- "Brune"
  out
}

# "lat,lon" (barycentre) or "lat,lon,lat,lon,..." (corners) -> matrix of up to
# 4 points, columns lat1, lon1, ..., lat4, lon4.
split_gps <- function(gps) {
  parts <- strsplit(ifelse(is.na(gps), "", gps), ",", fixed = TRUE)
  m <- t(vapply(parts, function(p) {
    v <- suppressWarnings(as.numeric(trimws(p)))
    v <- v[seq_len(min(8L, 2L * (length(v) %/% 2L)))]
    c(v, rep(NA_real_, 8L - length(v)))
  }, numeric(8)))
  colnames(m) <- paste0(c("lat", "lon"), rep(1:4, each = 2))
  m
}

# Number as written in the V1 export: plain decimal, dot separator.
fmt_num <- function(x) {
  out <- format(x, scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
  out[is.na(x)] <- NA_character_
  out
}

# ---------------------------------------------------------------------------
# Reading
# ---------------------------------------------------------------------------

# Column of a data frame by name, NA when the column is absent (unknown or
# missing columns never stop the conversion, see required_cols for the others).
col_of <- function(df, name) {
  if (name %in% names(df)) df[[name]] else rep(NA_character_, nrow(df))
}

required_cols <- function(df, cols, file) {
  missing <- setdiff(cols, names(df))
  if (length(missing)) {
    stop(sprintf("%s : colonne(s) obligatoire(s) absente(s) : %s (colonnes lues : %s)", file,
                 paste(missing, collapse = ", "), paste(head(names(df), 5), collapse = " | ")), call. = FALSE)
  }
}

# Lines of a text file as UTF-8 strings, whatever the locale of the job. A
# file that is not valid UTF-8 is read as Windows-1252 (e.g. saved by Excel).
read_text <- function(path) {
  x <- readLines(path, warn = FALSE, encoding = "bytes")
  # UTF-8 BOM removed on the raw bytes: a regex on it depends on the R version and locale of the job
  if (length(x)) {
    first <- charToRaw(x[1])
    if (length(first) >= 3 && all(first[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) x[1] <- rawToChar(first[-(1:3)])
  }
  if (!all(validUTF8(x))) x <- iconv(x, from = "CP1252", to = "UTF-8", sub = "?")
  mark_utf8(x)
}

# Field separator: given ("auto", ";", ",", "tab", "|" or the character
# itself) or, for "auto", the candidate found most often in the header line
# (column names never contain one).
SEPARATORS <- c(`;` = ";", `,` = ",", tab = "\t", `|` = "|")
detect_sep <- function(header, sep = "auto") {
  if (sep != "auto") return(if (sep %in% names(SEPARATORS)) SEPARATORS[[sep]] else sep)
  counts <- vapply(SEPARATORS, function(s) lengths(regmatches(header, gregexpr(s, header, fixed = TRUE))), 1L)
  if (max(counts) == 0) stop("Séparateur introuvable dans la ligne d'en-tête", call. = FALSE)
  SEPARATORS[[which.max(counts)]]
}

# Split a CSV text into records (character vectors of fields). Quotes open a
# field only at its start ("" inside is a quote); a quote elsewhere, or one
# never closed, is kept as a plain character. Returns list(records, line) with
# the line number where each record starts.
split_records <- function(text, sep) {
  ch <- strsplit(text, "", fixed = TRUE)[[1]]
  n <- length(ch)
  records <- list(); starts <- integer()
  fields <- character(); buf <- character(); line <- 1L; rec_line <- 1L
  i <- 1L; quoted <- FALSE; field_start <- 1L; literal <- integer()
  end_field <- function() { fields <<- c(fields, paste(buf, collapse = "")); buf <<- character() }
  while (i <= n) {
    c <- ch[i]
    if (quoted) {
      if (c == "\"") {
        if (i < n && ch[i + 1] == "\"") {
          buf <- c(buf, "\""); i <- i + 1L
        } else {
          quoted <- FALSE
          # text goes on after the closing quote: the quotes were part of it
          if (i < n && !(ch[i + 1] %in% c(sep, "\n", "\r"))) buf <- c("\"", buf, "\"")
        }
      } else {
        if (c == "\n") line <- line + 1L
        buf <- c(buf, c)
      }
      if (quoted && i == n) {
        # never closed: read again from the field start with that quote as text
        literal <- c(literal, field_start); i <- field_start; buf <- character(); quoted <- FALSE
        line <- line_at_start
        next
      }
    } else if (c == "\"" && !length(buf) && !(i %in% literal)) {
      quoted <- TRUE; field_start <- i; line_at_start <- line
    } else if (c == sep) {
      end_field()
    } else if (c == "\n") {
      end_field()
      if (!(length(fields) == 1 && fields == "")) { records[[length(records) + 1L]] <- fields; starts <- c(starts, rec_line) }
      fields <- character(); line <- line + 1L; rec_line <- line
    } else if (c != "\r") {
      buf <- c(buf, c)
    }
    i <- i + 1L
  }
  if (length(buf) || length(fields)) {
    end_field()
    if (!(length(fields) == 1 && fields == "")) { records[[length(records) + 1L]] <- fields; starts <- c(starts, rec_line) }
  }
  list(records = records, line = starts)
}

is_num <- function(x) is.na(x) | x %in% c("", "NA") | !is.na(suppressWarnings(as.numeric(x)))

# Bring a record with too many fields back to n: the extra fields are a
# separator typed in a text field. Every text column (one holding something
# else than numbers in the well-formed rows) is tried; the merge that leaves
# the most numeric columns numeric wins. NULL when no single merge wins.
repair_split_text <- function(rec, n, numeric_cols, text_cols, sep) {
  e <- length(rec) - n
  cands <- text_cols[text_cols <= n]
  if (!length(cands)) return(NULL)
  tries <- lapply(cands, function(c) c(rec[seq_len(c - 1)], paste(rec[c:(c + e)], collapse = sep), rec[-seq_len(c + e)]))
  score <- vapply(tries, function(r) sum(is_num(r[numeric_cols])), 1L)
  best <- which(score == max(score))
  if (length(best) != 1) return(NULL)
  list(record = tries[[best]], col = cands[best])
}

# Read one ESTAMP V2 CSV file, with the usual export defects repaired:
# - line break typed in a text field without quotes (record split in two);
# - separator typed in a text field without quotes (record too long).
# Repaired and unreadable rows are reported in one warning per file; an
# unreadable row is dropped.
read_v2_csv <- function(path, sep = "auto") {
  text <- read_text(path)
  sep <- detect_sep(text[1], sep)
  parsed <- split_records(paste(text, collapse = "\n"), sep)
  header <- mark_utf8(trimws(parsed$records[[1]]))
  n <- length(header)
  recs <- parsed$records[-1]
  lines <- parsed$line[-1]
  len <- lengths(recs)
  ok <- len == n
  good <- if (any(ok)) do.call(rbind, recs[ok]) else matrix("", 0, n)
  numeric_cols <- which(vapply(seq_len(n), function(j) all(is_num(good[, j])) && any(!good[, j] %in% c("", "NA")), TRUE))
  text_cols <- setdiff(seq_len(n), numeric_cols)
  out <- list(); notes <- character()
  i <- 1L
  while (i <= length(recs)) {
    rec <- recs[[i]]; first <- lines[i]; what <- NULL
    while (length(rec) < n && i < length(recs)) {          # line break in a text field
      nxt <- recs[[i + 1L]]
      rec <- c(rec[-length(rec)], paste(rec[length(rec)], nxt[1], sep = "\n"), nxt[-1])
      i <- i + 1L
      what <- "saut de ligne dans un champ texte"
    }
    if (length(rec) > n) {                                   # separator in a text field
      fixed <- repair_split_text(rec, n, numeric_cols, text_cols, sep)
      if (!is.null(fixed)) {
        rec <- fixed$record
        what <- c(what, sprintf("séparateur dans le champ « %s »", header[fixed$col]))
      }
    }
    if (length(rec) == n) {
      out[[length(out) + 1L]] <- rec
      if (length(what)) notes <- c(notes, sprintf("ligne %d réparée (%s)", first, paste(what, collapse = ", ")))
    } else {
      notes <- c(notes, sprintf("ligne %d écartée (%d champs au lieu de %d)", first, length(rec), n))
    }
    i <- i + 1L
  }
  if (length(notes)) warning(sprintf("%s : %s", basename(path), paste(notes, collapse = " ; ")), call. = FALSE)
  m <- if (length(out)) do.call(rbind, out) else matrix(character(), 0, n)
  df <- as.data.frame(m, stringsAsFactors = FALSE)
  names(df) <- header
  df[] <- lapply(df, function(x) { x <- trimws(x); x[x %in% c("", "NA")] <- NA; mark_utf8(x) })
  df
}

# Read export.csv and bloc_Q1..Q5.csv ("NA" = missing; encoding and separator
# detected, see read_text and read_v2_csv).
# Returns list(export, blocs) with all quadrats stacked in blocs.
read_estamp_v2 <- function(export_path, bloc_paths, sep = "auto") {
  export <- read_v2_csv(export_path, sep)
  required_cols(export, c("Libelle de sortie", "datesortie", "Code Site", "Habitat"), basename(export_path))
  blocs <- lapply(seq_along(bloc_paths), function(i) {
    b <- read_v2_csv(bloc_paths[i], sep)
    required_cols(b, c("Libelle de sortie", "nomquadrat", "typeblocechantillon", "numeroblocechantillon"),
                  basename(bloc_paths[i]))
    names(b)[grepl("^num-bloc", names(b))] <- "num-bloc"
    b
  })
  all_cols <- unique(unlist(lapply(blocs, names)))
  blocs <- do.call(rbind, lapply(blocs, function(b) { b[setdiff(all_cols, names(b))] <- NA_character_; b[all_cols] }))
  unknown <- setdiff(blocs$`Libelle de sortie`, export$`Libelle de sortie`)
  if (length(unknown)) {
    stop(sprintf("Blocs rattachés à des sorties absentes de l'export : %s", paste(unknown, collapse = ", ")), call. = FALSE)
  }
  list(export = export, blocs = blocs)
}

# Read one V1 file of the embedded history: list(names, data) with every value
# as character, so that the rows are written back unchanged. The V1 files are
# Windows-1252 (a superset of Latin-1: typographic quotes, ellipsis).
read_estamp_v1 <- function(path) {
  raw <- read.table(text = read_text(path), sep = ";", header = FALSE, quote = "\"",
                    colClasses = "character", na.strings = "", comment.char = "", fill = TRUE,
                    encoding = "UTF-8")
  header <- unlist(raw[1, ], use.names = FALSE)
  n <- max(which(!is.na(header) & header != ""))
  data <- raw[-1, seq_len(n), drop = FALSE]
  data[] <- lapply(data, mark_utf8)
  names(data) <- mark_utf8(header[seq_len(n)])
  rownames(data) <- NULL
  list(names = names(data), data = data)
}

# ---------------------------------------------------------------------------
# Building the V1 tables (columns by position, in the V1 order)
# ---------------------------------------------------------------------------

empty_table <- function(n_rows, col_names) {
  df <- as.data.frame(matrix(NA_character_, nrow = n_rows, ncol = length(col_names)), stringsAsFactors = FALSE)
  names(df) <- col_names
  df
}

# One row per sortie, the 31 columns of ficheterrain.csv.
to_ficheterrain <- function(export, fiche_ids, col_names) {
  stopifnot(length(col_names) == 31)
  out <- empty_table(nrow(export), col_names)
  if (!nrow(export)) return(out)
  type_suivi <- col_of(export, "Type de suivi")
  type_suivi[!is.na(type_suivi) & type_suivi == "Champs de blocs"] <- "Suivi des champs de blocs"
  out[[1]] <- fmt_num(fiche_ids[export$`Libelle de sortie`])          # ID Fiche
  out[[2]] <- type_suivi                                              # type de suivi
  out[[3]] <- paste(substr(export$datesortie, 1, 10), "00:00:00.0")  # date sortie
  out[[6]] <- col_of(export, "coefficientmaree")                      # coefficient maree
  out[[7]] <- col_of(export, "heuremareebasse")                       # heure maree basse
  out[[11]] <- export$`Libelle de sortie`                             # libelle sortie
  out[[12]] <- col_of(export, "referentsortie")                       # referent sortie
  out[[13]] <- col_of(export, "equipeterrain")                        # equipe terrain
  out[[14]] <- col_of(export, "Territoire")                           # territoire
  out[[15]] <- col_of(export, "Code Site")                            # code site
  out[[16]] <- col_of(export, "Site")                                 # site
  out[[17]] <- col_of(export, "Sous-site")                            # sous site
  out[[18]] <- export$Habitat                                         # zone habitat
  out[[19]] <- col_of(export, "Protocole")                            # type protocole
  out[[20]] <- col_of(export, "Version")                              # version protocole
  out[[21]] <- col_of(export, "Createur")                             # auteur saisie
  out[[22]] <- col_of(export, "campagneorganisme")                    # organisme suivi
  out[[31]] <- col_of(export, "commentairesconditionsgenerales")      # commentaires
  # 4-5, 8-10, 23-30 (hours, low-tide height, period, campaign, weather):
  # absent from the national protocol, left empty.
  out
}

# Strata description rebuilt from the descriptive IVR fields (not used by the
# indicator), "Autre" replaced by its precision.
strata_description <- function(export, k) {
  pick <- function(main, other) {
    v <- col_of(export, sprintf("%s_IVR_%d", main, k))
    o <- col_of(export, sprintf("%s_IVR_%d", other, k))
    ifelse(!is.na(v) & v == "Autre" & !is.na(o), o, v)
  }
  parts <- cbind(pick("natureroche", "naturerocheautre"),
                 pick("naturesubstrat", "naturesubstratautre"),
                 col_of(export, sprintf("taillemoyenneblocs_IVR_%d", k)),
                 pick("couverturedominante", "couverturedominanteautre"))
  out <- apply(parts, 1, function(p) paste(p[!is.na(p)], collapse = " ; "))
  out[out == ""] <- NA_character_
  out
}

# One row per quadrat k observed (quadratk == "Oui"), the 16 columns of
# champbloc_ivr.csv.
to_champbloc_ivr <- function(export, fiche_ids, col_names) {
  stopifnot(length(col_names) == 16)
  rows <- lapply(1:5, function(k) {
    keep <- !is.na(col_of(export, paste0("quadrat", k))) & col_of(export, paste0("quadrat", k)) == "Oui"
    e <- export[keep, , drop = FALSE]
    out <- empty_table(nrow(e), col_names)
    if (!nrow(e)) return(out)
    gps <- split_gps(col_of(e, sprintf("gps_IVR_%d", k)))
    out[[1]] <- fmt_num(fiche_ids[e$`Libelle de sortie`])                      # ID Fiche
    out[[2]] <- e$`Libelle de sortie`                                          # id
    out[[3]] <- as.character(k)                                                # Numero Quadrat
    for (j in 1:8) out[[3 + j]] <- fmt_num(gps[, j])                           # GPS1..4 Lat/Long
    out[[12]] <- col_of(e, sprintf("numerophoto_IVR_%d", k))                   # Numero Photo
    out[[13]] <- col_of(e, sprintf("numerostrate_IVR_%d", k))                  # Numero strate
    out[[14]] <- strata_description(e, k)                                      # Description Strate
    out[[15]] <- col_of(e, sprintf("nbblocsnonretournes_IVR_%d", k))           # Nb Blocs Non Retournes
    out[[16]] <- col_of(e, sprintf("nbblocsretournes_IVR_%d", k))              # Nb Blocs Retournes
    out
  })
  out <- do.call(rbind, rows)
  o <- order(as.numeric(out[[1]]), as.integer(out[[3]]))
  out <- out[o, , drop = FALSE]
  # One row per quadrat and sortie (first one kept).
  out <- out[!duplicated(paste(out[[1]], out[[3]])), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# V1 column (by position) <- V2 field with _Sup / _Inf suffix.
QECB_FACE_FIELDS <- c(
  `9` = "pourcentalguesbrunes", `10` = "stratealguesbrunes",
  `11` = "pourcentalguesrouges", `12` = "stratealguesrouges",
  `13` = "pourcentalguesvertes", `14` = "stratealguesvertes",
  `15` = "pourcentcladophora", `16` = "pourcentlithophyllum",
  `17` = "pourcentrecouvrementsediment", `18` = "typesediment",
  `19` = "pourcentrochenue",
  `20` = "nblittorinaobtusata", `21` = "nbgibbulacineraria", `22` = "nbgibbulapennanti",
  `23` = "nbgibbulaumbilicalis", `24` = "nbphallusiamamillata", `25` = "nbtethyaaurantium",
  `38` = "nbcrassostreagigas", `39` = "nbostreaedulis",
  `40` = "pourcentmytilus", `41` = "pourcenthermelles", `42` = "pourcenthydraires",
  `43` = "pourcenteponges", `44` = "pourcentascidiescoloniales", `45` = "pourcentascidiessolitaires",
  `46` = "pourcentbryozoairesdresses", `47` = "pourcentbalanesvivantes"
)

# V1 column (by position) <- V2 block-level field, copied on both face rows.
QECB_BLOC_FIELDS <- c(
  `48` = "commentairesavantapres", `49` = "pourcentsurfaceaccolement", `50` = "typesubstratsousbloc",
  `52` = "nbtourteau", `53` = "nbetrille", `54` = "nbcrabevert", `55` = "nbpourpre",
  `56` = "nbcrabeverruqueux", `57` = "nbpoulpe", `58` = "nbgalathees", `59` = "nboursin",
  `61` = "nbcrevette", `62` = "nbormeau", `63` = "nbpourprebouchesang", `64` = "nbbigorneau",
  `65` = "nbxanthepoilu", `66` = "nbpetonclenoir", `67` = "commentairesretournement"
)

# Block-type code used in the built block reference.
bloc_code <- function(type_bloc) {
  ifelse(type_bloc == "Bloc mobile", "BM", ifelse(type_bloc == "Roche en place", "RP", "BF"))
}

# Drop the blocks the V1 tool cannot take (renumbering impossible, duplicates
# within a sortie), with a warning listing them. The first block is kept, so
# blocs must come in priority order (see convert_estamp_v2).
clean_blocs <- function(blocs, fiche_ids) {
  blocs$numero_v1 <- renumber_bloc(blocs$typeblocechantillon, blocs$nomquadrat, blocs$numeroblocechantillon)
  bad <- is.na(blocs$numero_v1)
  if (any(bad)) {
    warning(sprintf("%d bloc(s) \u00e9cart\u00e9(s) (quadrat, type ou num\u00e9ro de bloc invalide) : %s",
                    sum(bad), paste(sprintf("%s %s %s %s", blocs$`Libelle de sortie`[bad], blocs$nomquadrat[bad],
                                            blocs$typeblocechantillon[bad], blocs$numeroblocechantillon[bad]),
                                    collapse = " | ")), call. = FALSE)
  }
  blocs <- blocs[!bad, , drop = FALSE]
  # Fixed block and bedrock count as one (the script merges them): one per quadrat.
  key <- paste(fiche_ids[blocs$`Libelle de sortie`], blocs$typeblocechantillon == "Bloc mobile", blocs$numero_v1)
  dup <- duplicated(key)
  if (any(dup)) {
    warning(sprintf("%d bloc(s) en double \u00e9cart\u00e9(s), premier conserv\u00e9 : %s",
                    sum(dup), paste(sprintf("%s %s %s %s", blocs$`Libelle de sortie`[dup], blocs$nomquadrat[dup],
                                            blocs$typeblocechantillon[dup], blocs$numeroblocechantillon[dup]),
                                    collapse = " | ")), call. = FALSE)
  }
  blocs[!dup, , drop = FALSE]
}

# One row per observed face: 2 for a mobile block, 1 (upper face) for a fixed
# block or bedrock. The 67 columns of champbloc_qecb.csv.
to_champbloc_qecb <- function(blocs, fiche_ids, col_names) {
  stopifnot(length(col_names) == 67)
  blocs <- clean_blocs(blocs, fiche_ids)
  if (!nrow(blocs)) return(empty_table(0, col_names))
  mobiles <- which(blocs$typeblocechantillon == "Bloc mobile")
  faces <- data.frame(i = c(seq_len(nrow(blocs)), mobiles),
                      face = c(rep("Sup", nrow(blocs)), rep("Inf", length(mobiles))))
  b <- blocs[faces$i, , drop = FALSE]
  by_face <- function(field) {
    sup <- col_of(b, paste0(field, "_Sup"))
    inf <- col_of(b, paste0(field, "_Inf"))
    ifelse(faces$face == "Sup", sup, inf)
  }
  out <- empty_table(nrow(b), col_names)
  out[[1]] <- fmt_num(fiche_ids[b$`Libelle de sortie`])                            # id
  out[[2]] <- b$`Libelle de sortie`                                                # ID Fiche
  out[[3]] <- b$typeblocechantillon                                                # Type Bloc
  out[[4]] <- as.character(b$numero_v1)                                            # Numero Bloc echantillon
  out[[5]] <- ifelse(faces$face == "Sup", FACE_SUP, FACE_INF)  # Face
  out[[6]] <- etat_to_couleur(col_of(b, "blocconsiderecomme"))                     # Couleur dominante
  out[[7]] <- by_face("numerophoto")                                               # Numero Photo
  out[[8]] <- paste0(b$`Libelle de sortie`, "_", b$nomquadrat, "_",               # Reference bloc
                     bloc_code(b$typeblocechantillon), sub(" .*$", "", b$numeroblocechantillon),
                     ifelse(faces$face == "Sup", "sup", "inf"))
  for (pos in names(QECB_FACE_FIELDS)) out[[as.integer(pos)]] <- by_face(QECB_FACE_FIELDS[[pos]])
  # 26-30, 32-36: sub-quadrat counts, no longer recorded -> empty.
  # Serpules and spirorbes: the V2 cover percentage goes in the V1 count column
  # as is, without conversion to a count (OFB).
  out[[31]] <- by_face("pourcentserpules")                                         # Nb Spirobranchus total
  out[[37]] <- by_face("pourcentspirorbes")                                        # Nb spirorbis total
  for (pos in names(QECB_BLOC_FIELDS)) out[[as.integer(pos)]] <- col_of(b, QECB_BLOC_FIELDS[[pos]])
  # 51 (Commentaires sous bloc) and 60 (Lophozozymus incisus): not recorded -> empty.
  o <- order(as.numeric(out[[1]]), out[[3]], as.integer(out[[4]]), faces$face == "Inf")
  out <- out[o, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# ---------------------------------------------------------------------------
# Compilation with the embedded history and writing
# ---------------------------------------------------------------------------

V1_FILES <- c(ficheterrain = "ficheterrain.csv", champbloc_ivr = "champbloc_ivr.csv",
              champbloc_qecb = "champbloc_qecb.csv")

# Full conversion: V2 export -> V1 tables (history included).
# V1 / V2 boundary (OFB): every V2 sortie is added
# unless the history already holds a sortie at the same site code and date.
# A plain date cut-off would lose the 2023 data that two territories entered
# in V2 in 2024-2025.
convert_estamp_v2 <- function(export_path, bloc_paths, history_dir,
                              include_drafts = FALSE, sep = "auto") {
  history <- lapply(V1_FILES, function(f) read_estamp_v1(file.path(history_dir, f)))
  v2 <- read_estamp_v2(export_path, bloc_paths, sep)
  export <- filter_fiches(v2$export, include_drafts)

  h <- history$ficheterrain$data
  in_v1 <- paste(export$`Code Site`, substr(export$datesortie, 1, 10)) %in% paste(h[[15]], substr(h[[3]], 1, 10))
  no_date <- is.na(export$datesortie) | export$datesortie == ""
  if (any(in_v1)) {
    warning(sprintf("%d sortie(s) ESTAMP V2 déjà présente(s) dans l'historique V1 (même site, même date) écartée(s) : %s",
                    sum(in_v1), paste(export$`Libelle de sortie`[in_v1], collapse = ", ")), call. = FALSE)
  }
  if (any(no_date)) {
    warning(sprintf("%d sortie(s) sans date écartée(s) : %s",
                    sum(no_date), paste(export$`Libelle de sortie`[no_date], collapse = ", ")), call. = FALSE)
  }
  export <- export[!(in_v1 | no_date), , drop = FALSE]

  no_hab <- is.na(export$Habitat)
  if (any(no_hab)) {
    warning(sprintf("%d sortie(s) sans habitat écartée(s) : %s",
                    sum(no_hab), paste(export$`Libelle de sortie`[no_hab], collapse = ", ")), call. = FALSE)
  }
  export <- export[!no_hab, , drop = FALSE]

  # Several fiches for the same habitat and date should not exist (OFB): the
  # most complete one is kept and the others are dropped.
  # Most complete = most blocks, then most filled fields, then Validee >
  # Terminee > Brouillon.
  sortie <- paste(export$Habitat, substr(export$datesortie, 1, 10))
  n_blocs <- as.vector(table(v2$blocs$`Libelle de sortie`)[export$`Libelle de sortie`])
  n_blocs[is.na(n_blocs)] <- 0
  n_filled <- rowSums(!is.na(export) & export != "", na.rm = TRUE)
  etat_rank <- match(col_of(export, "Etat"), mark_utf8(c("Validée", "Terminée", "Brouillon")), nomatch = 4L)
  # radix, as in make_fiche_ids: the fiches stay in the order of their ids, which cb_dissimilarity.r relies on
  o <- order(sortie, -n_blocs, -n_filled, etat_rank, method = "radix")
  export <- export[o, , drop = FALSE]
  sortie <- sortie[o]
  dup <- duplicated(sortie)
  if (any(dup)) {
    groups <- sortie %in% sortie[dup]
    warning(sprintf("%d fiche(s) en doublon (même habitat, même date) écartée(s), la plus complète est gardée : %s",
                    sum(dup), paste(tapply(ifelse(dup[groups], paste0("-", export$`Libelle de sortie`[groups]),
                                                  paste0("+", export$`Libelle de sortie`[groups])),
                                           sortie[groups], paste, collapse = " "), collapse = " | ")), call. = FALSE)
  }
  export <- export[!dup, , drop = FALSE]
  sortie <- sortie[!dup]
  ids <- setNames(make_fiche_ids(sortie), export$`Libelle de sortie`)
  blocs <- v2$blocs[v2$blocs$`Libelle de sortie` %in% names(ids), , drop = FALSE]
  blocs <- blocs[order(match(blocs$`Libelle de sortie`, export$`Libelle de sortie`)), , drop = FALSE]
  converted <- list(
    ficheterrain = to_ficheterrain(export, ids, history$ficheterrain$names),
    champbloc_ivr = to_champbloc_ivr(export, ids, history$champbloc_ivr$names),
    champbloc_qecb = to_champbloc_qecb(blocs, ids, history$champbloc_qecb$names)
  )
  mapply(function(h, v) rbind(h$data, setNames(v, names(h$data))), history, converted, SIMPLIFY = FALSE)
}

# Write the three files as the V1 export: ";", text quoted, numbers plain, empty
# cell for missing values, LF line ends. champbloc_ivr rows end with an extra
# ";" as in V1 (cb_ivr.r drops that 17th column by position). Encoding: UTF-8
# with BOM (read by the tools and by Excel), or "CP1252" as the V1 export.
write_estamp_v1 <- function(tables, out_dir, encoding = c("UTF-8", "CP1252")) {
  encoding <- match.arg(encoding)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  cell <- function(x) {
    x <- enc2utf8(as.character(x))
    num <- !is.na(x) & grepl("^-?[0-9]+(\\.[0-9]+)?$", x)
    out <- paste0("\"", gsub("\"", "\"\"", x, fixed = TRUE), "\"")
    out[num] <- x[num]
    out[is.na(x)] <- ""
    out
  }
  for (name in names(V1_FILES)) {
    df <- tables[[name]]
    header <- paste(paste0("\"", names(df), "\""), collapse = ";")
    body <- do.call(paste, c(lapply(df, cell), sep = ";"))
    if (name == "champbloc_ivr") body <- paste0(body, ";")
    lines <- c(header, body)
    if (encoding == "CP1252") lines <- iconv(lines, from = "UTF-8", to = "CP1252", sub = "?")
    else lines[1] <- paste0("\ufeff", lines[1])
    con <- file(file.path(out_dir, V1_FILES[[name]]), open = "wb")
    writeLines(lines, con, sep = "\n", useBytes = TRUE)
    close(con)
  }
  invisible(file.path(out_dir, V1_FILES))
}
