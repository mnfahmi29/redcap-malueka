# =============================================================================
# CRF VARIABLE EXTRACTION — HELPER FUNCTIONS
#
# Sourced by "6._Request_33_variables.R".
# Tested by "tests/test_crf_extract_helpers.R".
#
# The main job of these helpers is to find a requested CRF variable even when
# its column name differs slightly between files:
#   - extra / double spaces          "Interpretation  (kesan ...)" vs 4 spaces
#   - readxl duplicate suffix        "Crossing midline...300"
#   - pandas duplicate suffix        "Crossing midline.1"  (2nd occurrence)
#   - REDCap numbered suffix         "Diabetes mellitus_12"
#   - capitalisation                 only used when the match is unique
# Case is otherwise respected, because the CRF uses it to separate
# CT ("kesan ekspertise") from MRI ("Kesan Ekspertise").
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(lubridate)
})

READXL_SUFFIX <- "\\.\\.\\.\\d+$"

# -----------------------------------------------------------------------------
# Names
# -----------------------------------------------------------------------------

norm_name <- function(x) {
  str_squish(str_remove(x, READXL_SUFFIX))
}

has_readxl_suffix <- function(x) str_detect(x, READXL_SUFFIX)

# CSV files can carry repeated column names; give every copy a readxl-style
# "...<position>" suffix so that each one stays addressable.
make_names_unique <- function(nm) {
  dup <- nm %in% nm[duplicated(nm)]
  nm[dup] <- paste0(nm[dup], "...", which(dup))
  nm
}

resolve_one <- function(nm, cand, fallback = TRUE, exclude = character(0)) {

  none <- list(cols = character(0), rule = "none")

  # 1. Exact (+ the same name with different spacing, e.g. DB B copies)
  if (cand %in% nm) {
    variants <- nm[norm_name(nm) == norm_name(cand) & !has_readxl_suffix(nm)]
    variants <- setdiff(variants, cand)
    if (length(variants) == 0) return(list(cols = cand, rule = "exact"))
    return(list(cols = c(cand, variants), rule = "exact + whitespace"))
  }

  # pandas-style ".N" = (N+1)-th occurrence of the base name
  pm   <- str_match(cand, "^(.*)\\.(\\d+)$")
  base <- if (is.na(pm[1, 1])) cand else pm[1, 2]
  k    <- if (is.na(pm[1, 1])) 0L else as.integer(pm[1, 3])

  # 2. Same name after whitespace / readxl-suffix normalisation
  matches <- nm[norm_name(nm) == norm_name(base)]
  if (length(matches) > 0) {
    if (k == 0 && !any(has_readxl_suffix(matches))) {
      return(list(cols = matches, rule = "whitespace"))
    }
    if (length(matches) >= k + 1) {
      return(list(cols = matches[k + 1], rule = paste("occurrence", k + 1)))
    }
    return(none)
  }

  if (k > 0 || !fallback) return(none)

  # Fallbacks below may not take a column that another variable claimed.
  free <- setdiff(nm, exclude)

  # 3. REDCap "_N" suffix on the data side (only if the request has none)
  if (!str_detect(cand, "_\\d+$")) {
    m <- free[str_remove(norm_name(free), "_\\d+$") == norm_name(cand)]
    if (length(m) == 1) return(list(cols = m, rule = "_N suffix"))
  }

  # 4. Case-insensitive, unique only
  m <- nm[tolower(norm_name(nm)) == tolower(norm_name(cand))]
  if (length(m) == 1 && !(m %in% exclude)) {
    return(list(cols = m, rule = "case-insensitive"))
  }

  none
}

resolve_cols <- function(nm, candidates, fallback = TRUE,
                         exclude = character(0)) {
  cols  <- character(0)
  rules <- character(0)
  for (cand in unique(candidates)) {
    r <- resolve_one(nm, cand, fallback = fallback, exclude = exclude)
    new <- setdiff(r$cols, cols)
    if (length(new) > 0) {
      cols  <- c(cols, new)
      rules <- c(rules, r$rule)
    }
  }
  list(
    cols = cols,
    rule = if (length(rules) == 0) "none" else paste(unique(rules), collapse = "; ")
  )
}

suggest_names <- function(nm, cand, n = 3) {
  if (length(nm) == 0) return(NA_character_)
  a <- tolower(norm_name(cand))
  b <- tolower(norm_name(nm))
  d <- as.numeric(utils::adist(a, b)) / pmax(nchar(a), nchar(b))
  ord <- order(d)[seq_len(min(n, length(nm)))]
  ord <- ord[d[ord] <= 0.6]
  if (length(ord) == 0) NA_character_ else paste(nm[ord], collapse = " | ")
}

# -----------------------------------------------------------------------------
# Values
# -----------------------------------------------------------------------------

blank_to_na <- function(x) {
  if (is.character(x)) x[!is.na(x) & trimws(x) == ""] <- NA_character_
  x
}

is_missing <- function(x) {
  if (is.character(x)) is.na(x) | trimws(x) == "" else is.na(x)
}

posix_to_date <- function(x) {
  if (inherits(x, "POSIXt")) as.Date(format(x, "%Y-%m-%d")) else x
}

coalesce_cols <- function(df, cols) {
  n <- nrow(df)
  if (length(cols) == 0) return(rep(NA, n))

  vals <- lapply(cols, function(cl) posix_to_date(blank_to_na(df[[cl]])))
  if (length(vals) == 1) return(vals[[1]])

  # all-NA logical columns (readxl type guess) carry no information
  informative <- vals[!vapply(vals, function(v) is.logical(v) && all(is.na(v)),
                              logical(1))]
  if (length(informative) == 0) return(rep(NA, n))

  if (all(vapply(informative, is.numeric, logical(1)))) {
    return(do.call(coalesce, lapply(informative, as.numeric)))
  }
  if (all(vapply(informative, inherits, logical(1), what = "Date"))) {
    return(do.call(coalesce, informative))
  }
  do.call(coalesce, lapply(informative, function(v) {
    if (inherits(v, "Date")) format(v, "%Y-%m-%d") else as.character(v)
  }))
}

cmp_value <- function(v) {
  v <- posix_to_date(v)
  s <- if (inherits(v, "Date")) format(v, "%Y-%m-%d") else as.character(v)
  s <- tolower(str_squish(s))
  s[!is.na(s) & s == ""] <- NA_character_
  num <- suppressWarnings(as.numeric(str_replace(s, ",", ".")))
  ifelse(!is.na(num), as.character(num), s)
}

count_conflicts <- function(df, cols) {
  if (length(cols) < 2) return(0L)
  m <- sapply(cols, function(cl) cmp_value(df[[cl]]))
  if (is.null(dim(m))) m <- matrix(m, nrow = 1)
  as.integer(sum(apply(m, 1, function(r) length(unique(r[!is.na(r)])) > 1)))
}

as_num_safe <- function(x) {
  if (is.numeric(x)) {
    return(list(value = as.numeric(x), n_failed = 0L, examples = character(0)))
  }
  chr <- blank_to_na(as.character(x))
  num <- suppressWarnings(as.numeric(str_replace(str_squish(chr), ",", ".")))
  failed <- !is.na(chr) & is.na(num)
  if (any(failed)) {
    return(list(value = chr, n_failed = sum(failed),
                examples = head(unique(chr[failed]), 5)))
  }
  list(value = num, n_failed = 0L, examples = character(0))
}

as_date_safe <- function(x) {
  ok <- function(v) list(value = v, n_failed = 0L, examples = character(0))

  if (inherits(x, "Date"))   return(ok(x))
  if (inherits(x, "POSIXt")) return(ok(posix_to_date(x)))
  if (is.logical(x) && all(is.na(x))) return(ok(as.Date(rep(NA, length(x)))))
  if (is.numeric(x)) {
    serial <- !is.na(x) & x > 20000 & x < 80000
    out <- as.Date(rep(NA, length(x)))
    out[serial] <- as.Date(x[serial], origin = "1899-12-30")
    failed <- !is.na(x) & !serial
    if (any(failed)) {
      return(list(value = as.character(x), n_failed = sum(failed),
                  examples = head(unique(as.character(x[failed])), 5)))
    }
    return(ok(out))
  }

  chr <- str_squish(blank_to_na(as.character(x)))
  out <- as.Date(rep(NA, length(chr)))

  serial <- !is.na(chr) & str_detect(chr, "^\\d{5}(\\.\\d+)?$")
  out[serial] <- as.Date(as.numeric(chr[serial]), origin = "1899-12-30")

  rest <- !is.na(chr) & !serial
  if (any(rest)) {
    parsed <- suppressWarnings(as.Date(parse_date_time(
      chr[rest],
      orders = c("dmy", "ymd", "dmy HMS", "ymd HMS", "dmy HM", "ymd HM"),
      quiet = TRUE
    )))
    out[rest] <- parsed
  }

  failed <- !is.na(chr) & is.na(out)
  if (any(failed)) {
    return(list(value = chr, n_failed = sum(failed),
                examples = head(unique(chr[failed]), 5)))
  }
  ok(out)
}

# -----------------------------------------------------------------------------
# Derived variables
# -----------------------------------------------------------------------------

gcs_total <- function(e, v, m) {
  num <- function(x) suppressWarnings(as.numeric(as.character(x)))
  e <- num(e); v <- num(v); m <- num(m)
  valid <- !is.na(e) & !is.na(v) & !is.na(m) &
    e >= 1 & e <= 4 & v >= 1 & v <= 5 & m >= 1 & m <= 6
  ifelse(valid, e + v + m, NA_real_)
}

age_at <- function(birth, ref) {
  birth <- posix_to_date(birth)
  ref   <- posix_to_date(ref)
  yrs <- floor(time_length(interval(birth, ref), "years"))
  yrs[!is.na(yrs) & (yrs < 0 | yrs > 120)] <- NA_real_
  as.numeric(yrs)
}

# -----------------------------------------------------------------------------
# Specification + extraction
# -----------------------------------------------------------------------------

# One requested output column
v <- function(section, item_no, item, out, candidates,
              type = "text", only_source = NULL) {
  stopifnot(type %in% c("text", "num", "date"))
  list(section = section, item_no = item_no, item = item, out = out,
       candidates = candidates, type = type, only_source = only_source)
}

extract_spec <- function(df, spec, source_col = "Source_DB") {

  nm <- names(df)
  n  <- nrow(df)
  data_out <- list()
  cb_rows  <- list()

  # Pass 1: strict matching for every variable (exact / spacing / occurrence)
  resolved <- lapply(spec, function(s) resolve_cols(nm, s$candidates, fallback = FALSE))
  claimed  <- unique(unlist(lapply(resolved, `[[`, "cols")))

  # Pass 2: fallbacks only for what is still missing, never on claimed columns
  for (i in seq_along(spec)) {
    if (length(resolved[[i]]$cols) == 0) {
      r <- resolve_cols(nm, spec[[i]]$candidates, fallback = TRUE, exclude = claimed)
      resolved[[i]] <- r
      claimed <- union(claimed, r$cols)
    }
  }

  for (i in seq_along(spec)) {

    s     <- spec[[i]]
    r     <- resolved[[i]]
    value <- coalesce_cols(df, r$cols)
    n_conflict <- count_conflicts(df, r$cols)

    conv <- switch(
      s$type,
      num  = as_num_safe(value),
      date = as_date_safe(value),
      text = list(value = value, n_failed = 0L, examples = character(0))
    )
    value <- conv$value

    if (!is.null(s$only_source) && source_col %in% nm) {
      value[!(df[[source_col]] %in% s$only_source)] <- NA
    }

    n_avail <- as.integer(sum(!is_missing(value)))

    status <- if (length(r$cols) == 0) {
      "NOT FOUND"
    } else if (n_avail == 0) {
      "EMPTY"
    } else if (conv$n_failed > 0) {
      "OK (kept as text)"
    } else {
      "OK"
    }

    data_out[[s$out]] <- value

    cb_rows[[length(cb_rows) + 1]] <- tibble(
      section            = s$section,
      item_no            = s$item_no,
      item               = s$item,
      output_column      = s$out,
      type               = s$type,
      status             = status,
      matched_columns    = if (length(r$cols)) paste(r$cols, collapse = " | ") else NA_character_,
      match_rule         = r$rule,
      requested_names    = paste(s$candidates, collapse = " | "),
      only_source        = if (is.null(s$only_source)) NA_character_ else paste(s$only_source, collapse = " | "),
      n_nonmissing       = n_avail,
      pct_nonmissing     = if (n > 0) round(100 * n_avail / n, 1) else NA_real_,
      n_source_conflicts = n_conflict,
      conversion_note    = if (conv$n_failed > 0)
        paste0(conv$n_failed, " value(s) could not be converted to ", s$type,
               ", e.g. ", paste(conv$examples, collapse = "; "))
      else NA_character_,
      suggestion         = if (length(r$cols) == 0)
        suggest_names(nm, s$candidates[1]) else NA_character_
    )
  }

  list(
    data     = as_tibble(data_out),
    codebook = bind_rows(cb_rows)
  )
}

pct_available_by_source <- function(data, source_col, cols) {
  src <- as.character(data[[source_col]])
  src[is.na(src)] <- "(no source)"
  groups <- c("All", sort(unique(src)))

  out <- tibble(variable = cols)
  for (g in groups) {
    rows <- if (g == "All") rep(TRUE, nrow(data)) else src == g
    out[[g]] <- vapply(cols, function(cl) {
      x <- data[[cl]][rows]
      if (length(x) == 0) NA_real_ else round(100 * mean(!is_missing(x)), 1)
    }, numeric(1), USE.NAMES = FALSE)
  }
  out
}

# -----------------------------------------------------------------------------
# Brain metastasis classification (uses script 4 dx_* flags + Tumor Coding)
#
#   definite : dx_brain_metastasis = 1   ("brain metastasis", "metastasis
#              cerebri/otak", ...)  OR  Tumor Coding 5 (= Brain Metas, CRF B)
#   possible : generic "metastasis" wording without a brain/spine site, and
#              not a spinal metastasis / MESCC / Tumor Coding 6
#   no       : everything else
# -----------------------------------------------------------------------------

classify_brain_met <- function(dx_brain_metastasis, dx_metastasis,
                               dx_spinal_metastasis, dx_mescc, tumor_coding) {
  flag <- function(x) as.numeric(as.character(x)) %in% 1
  code <- str_extract(as.character(tumor_coding), "[1-6]")

  definite <- flag(dx_brain_metastasis) | code %in% "5"
  spinal   <- flag(dx_spinal_metastasis) | flag(dx_mescc) | code %in% "6"
  possible <- !definite & flag(dx_metastasis) & !spinal

  ifelse(definite, "definite", ifelse(possible, "possible", "no"))
}

# -----------------------------------------------------------------------------
# Row filters: admission year range + optional diagnosis filter.
# Returns the kept rows and the excluded rows with the reason.
# -----------------------------------------------------------------------------

filter_rows <- function(data, year_from = NULL, year_to = NULL,
                        dx_filter = "all",
                        date_col = "episode_admission_date") {

  n <- nrow(data)
  reasons <- rep("", n)
  # append msg to the reasons where cond is TRUE (msg may be one per row)
  add <- function(r, cond, msg) {
    cond <- rep_len(cond, length(r))
    msg  <- rep_len(msg,  length(r))
    ifelse(cond, ifelse(r == "", msg, paste(r, msg, sep = "; ")), r)
  }

  if (!is.null(year_from) || !is.null(year_to)) {
    yf <- if (is.null(year_from)) -Inf else year_from
    yt <- if (is.null(year_to))   Inf  else year_to
    yr <- as.integer(format(as.Date(data[[date_col]]), "%Y"))
    range_txt <- paste0(if (is.finite(yf)) yf else "...", "-", if (is.finite(yt)) yt else "...")

    reasons <- add(reasons, is.na(yr), "no admission date")
    out_of_range <- !is.na(yr) & (yr < yf | yr > yt)
    reasons <- add(reasons, out_of_range,
                   paste0("admission year ", yr, " outside ", range_txt))
  }

  if (identical(dx_filter, "brain_metastasis")) {
    bm <- data[["brain_metastasis"]]
    if (is.null(bm)) stop("dx_filter = 'brain_metastasis' needs the brain_metastasis column")
    reasons <- add(reasons, bm %in% "possible", "possible brain metastasis - check manually")
    reasons <- add(reasons, !(bm %in% c("definite", "possible")), "not brain metastasis")
  } else if (!identical(dx_filter, "all")) {
    stop("dx_filter must be 'all' or 'brain_metastasis'")
  }

  keep <- reasons == ""
  list(
    kept     = data[keep, , drop = FALSE],
    excluded = bind_cols(tibble(exclusion_reason = reasons[!keep]),
                         data[!keep, , drop = FALSE])
  )
}
