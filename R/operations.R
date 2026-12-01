# The Operations pipeline: pre-computes `$`-bound values before a rule's
# Check runs. A binding is one of:
#   - kind "scalar": a value (atomic vector, or a list for a set) used the
#     same way for every row of the dataset being checked.
#   - kind "grouped": an aggregate computed per group (e.g. per USUBJID),
#     joined back onto each row of the dataset being checked by matching
#     group-column values.
#   - kind "per_row": already one value per row of the CURRENT dataset
#     (only `dy`, which is inherently row-aligned - it doesn't aggregate).
# Operators needing CDISC Library metadata (codelist terms, the official
# SDTM Model's variable order/labels, etc.) are not implemented - there is
# no bundled data for them - and simply return NULL, which surfaces as an
# unresolvable binding.

# A filter value ending in "&" is a PREFIX WILDCARD, not a literal - per
# the reference engine's own `_is_wildcard_pattern()` /
# `_apply_wildcard_filter()` (base_operation.py): `value.endswith("&")`
# selects `series.str.startswith(value.rstrip("&"), na=False)`, and only
# a non-"&" value falls through to `filtered_df[variable] == value`.
# Confirmed against CORE-000846's real fixture, whose `QNAM: RACE&` must
# match RACE1/RACE2/RACE3/RACEOTH/RACEA; read literally it matches
# nothing, silently collapsing a `record_count` to 0 and inverting the
# rule's `less_than_or_equal_to 1` verdict.
#
# `na=False` on the Python side also means a blank/NA cell is a
# non-match rather than an unknown - so NAs are folded to FALSE for the
# equality path too, which otherwise propagates NA into the row index and
# silently drops those rows' membership decision.
#' Filter a data.table to rows matching an Operations `filter` spec
#' @param dt A data.table.
#' @param filter Named list of column/value constraints (a value ending in
#'   `"&"` is a prefix wildcard), or `NULL`.
#' @return The filtered data.table.
#' @noRd
apply_operation_filter <- function(dt, filter) {
  if (is.null(filter)) {
    return(dt)
  }
  # CORE 1.0 writes the wildcard as "%" (base_operation.py there); "&" is
  # CDISC's. See rule_engine() for why one cannot stand in for the other.
  wildcard <- if (engine_is_core1()) "%" else "&"
  # A filter on a column the dataset does not have cannot be applied, and
  # skipping it counted or collected over rows the rule meant to exclude.
  # Both engines stop there: CORE 1.0 skips the rule (ColumnNotFoundError,
  # sql_base_operation.py) and CDISC's fails on the missing column.
  assert_operation_columns(dt, names(filter), "filters on")
  keep <- rep(TRUE, nrow(dt))
  for (col in names(filter)) {
    value <- filter[[col]]
    matched <- if (is.character(value) && length(value) == 1L && endsWith(value, wildcard)) {
      startsWith(as.character(dt[[col]]), sub(paste0("[", wildcard, "]+$"), "", value))
    } else {
      dt[[col]] == value
    }
    matched[is.na(matched)] <- FALSE
    keep <- keep & matched
  }
  dt[keep, ]
}

#' Refuse an operation that names a column its dataset does not have
#'
#' A missing grouping, filter or target column used to be dropped or answered
#' with no binding, which the Check then read as "no violation". Both engines
#' stop instead: CORE 1.0 skips the rule with ColumnNotFoundError
#' (aggregate_operation.py `_resolve_column`, sql_rules_engine.py), and
#' CDISC's engine fails on the missing column in pandas. Raising here makes
#' check_study() record the skip and its reason.
#'
#' @param dt The operation's dataset.
#' @param cols Column names the operation needs.
#' @param what How the operation uses them, for the message.
#' @return `invisible(NULL)`, or an error.
#' @noRd
assert_operation_columns <- function(dt, cols, what) {
  missing <- setdiff(cols, names(dt))
  if (length(missing) > 0) {
    stop("an operation ", what, " ", paste(missing, collapse = ", "),
         ", which the dataset does not have", call. = FALSE)
  }
  invisible(NULL)
}

#' One of CORE 1.0's length aggregates, grouped by variable name over the study
#' @param study The study.
#' @param column A column of global_length_summary().
#' @param fn `max` or `min`.
#' @return A grouped binding keyed on `variable_name`.
#' @noRd
length_aggregate <- function(study, column, fn) {
  summary <- global_length_summary(study)
  pick <- function(x) {
    x <- x[!is.na(x)]
    if (length(x)) fn(x) else NA_real_
  }
  agg <- summary[, list(.value = pick(get(column))), by = "variable_name"]
  grouped_binding("variable_name", agg, ".value")
}

# CORE 1.0's own reference tables that coreval does not bundle
# (enums/static_tables.py), and what each is, for the reason a rule naming one
# is refused with.
core1_static_table_names <- c(
  ig_codelists = "its controlled terminology table", ig_datasets = "its Implementation Guide tables",
  ig_variables = "its Implementation Guide tables", ex_whodrug = "the WHODrug dictionary",
  ex_meddra = "the MedDRA dictionary", ex_unii = "the UNII dictionary", ex_medrt = "the MED-RT dictionary",
  ex_loinc = "the LOINC dictionary", ex_snomed = "the SNOMED CT dictionary"
)
core1_static_tables <- names(core1_static_table_names)

#' The bundled Library version a study's declared version names
#'
#' The Library data is keyed "3-2"; a study, or `check_study(version =)`,
#' writes "3.2", and either can say "3.2.0". Compared literally, "3.2" matched
#' nothing and the newest version was used instead, so an SDTMIG 3.2 study was
#' judged against 3.4's variables, labels and Core designations (CORE-000334
#' on CDISC's pilot reported Expected variables 3.2 does not have). Compared
#' as versions here; with none declared, or none bundled, the newest.
#'
#' @param version The declared version, or `NA`.
#' @param available The versions bundled for the standard.
#' @return One of `available`.
#' @noRd
pick_library_version <- function(version, available) {
  if (!is.null(version) && length(version) == 1 && !is.na(version) && nzchar(version)) {
    hit <- available[normalise_version(available) == normalise_version(version)]
    if (length(hit)) {
      return(hit[[1]])
    }
  }
  newest_library_version(available)
}

#' Construct a scalar Operations binding (one value used for every row)
#' @param value The value, used identically for every row.
#' @return A binding list with `kind = "scalar"`.
#' @noRd
scalar_binding <- function(value) list(kind = "scalar", value = value)

#' Construct a grouped Operations binding (a per-group aggregate joined back by `group_cols`)
#' @param group_cols Column names to join on.
#' @param table A data.table with `group_cols` plus `value_col`.
#' @param value_col Name of the aggregate value column in `table`.
#' @return A binding list with `kind = "grouped"`.
#' @noRd
grouped_binding <- function(group_cols, table, value_col, regex = NULL) {
  list(
    kind = "grouped", group_cols = group_cols, table = table,
    value_col = value_col,
    # Carried so resolve_binding() can key each row the SAME way the table
    # was grouped. A regex-grouped table holds reduced values (a date, not a
    # full datetime), so keying rows off their raw values would match nothing.
    regex = regex
  )
}

#' Construct a per-row Operations binding (already one value per row of the current dataset)
#' @param value A vector already aligned to the current dataset's rows.
#' @return A binding list with `kind = "per_row"`.
#' @noRd
per_row_binding <- function(value) list(kind = "per_row", value = value)

#' Sorted, unique, non-blank values of a vector
#' @param x A vector.
#' @return A sorted vector of unique non-blank values.
#' @noRd
distinct_values <- function(x) {
  x <- x[!is.na(x) & x != ""]
  sort(unique(x))
}

# Picks the max/min of a set of (possibly partial) date strings, ignoring
# invalid ones, using the same partial-date comparison as the date
# operators (op_date.R).
#' Pick the max/min of a set of (possibly partial) date strings, ignoring invalid ones
#' @param x Character vector of date strings.
#' @param want_max If `TRUE`, pick the maximum; otherwise the minimum.
#' @return A single date string, or `NA_character_` if none are valid.
#' @noRd
pick_date <- function(x, want_max) {
  if (engine_is_core1()) {
    return(core1_pick_date(x, want_max))
  }
  # One pass of the date regex, reused three times. Validating, detecting
  # precision and parsing each recomputed the components over the same vector.
  comp <- extract_date_components(ifelse(is.na(x), "", x))
  keep <- is_valid_date_str(x, comp)
  x <- x[keep]
  if (length(x) == 0) {
    return(NA_character_)
  }
  comp <- subset_date_components(comp, keep)
  # Vectorised, like compute_dy(): the scalar wrappers re-ran the date regex
  # once per element.
  values <- as.numeric(parse_date(x, detect_precision(x, comp), comp))
  x[if (want_max) which.max(values) else which.min(values)]
}

#' CORE 1.0's latest or earliest date
#'
#' A port of `SqlDateOperation` (date_operation.py). The values compare as
#' ISO 8601 text in byte order, so a partial date sorts as the start of its
#' period: "2014-02" is after "2014-01-05" and before "2014-02-01". A space
#' before the time counts as "T" (2011-01-14 00:00:00 is a date there, and was
#' not one here), the components after the first missing one are dropped, and
#' a time zone is kept, not converted. Comparing as instants instead, a tie of
#' "2014-02" and "2014-02-01" went the other way (CORE-000238, CORE-000239).
#'
#' @param x Date strings.
#' @param want_max `TRUE` for the latest.
#' @return One value as 1.0 returns it, or `NA_character_` when none is valid.
#' @noRd
core1_pick_date <- function(x, want_max) {
  valid <- paste0(
    "^(?!0000)(\\d{4}|-)(-(0[1-9]|1[0-2]|-)(-(0[1-9]|[12]\\d|3[01]|-)",
    "(T([01]\\d|2[0-3]|-)(:([0-5]\\d|-)(:([0-5]\\d(\\.\\d+)?|-))?)?(Z|[+-]([01]\\d|2[0-3])(:?[0-5]\\d)?)?)?)?)?$"
  )
  known_pattern <- "^(\\d{4}(-\\d{2}(-\\d{2}(T\\d{2}(:\\d{2}(:\\d{2}(\\.\\d+)?)?)?(Z|[+-]\\d{2}(:?\\d{2})?)?)?)?)?)"
  value <- gsub(" ", "T", sub("[[:space:]]+$", "", x[!is.na(x)]), fixed = TRUE)
  value <- value[grepl(valid, value, perl = TRUE)]
  at <- regexpr(known_pattern, value, perl = TRUE)
  known <- ifelse(at > 0, substr(value, 1L, at + attr(at, "match.length") - 1L), "")
  known <- known[nzchar(known)]
  full <- nchar(known) >= 10L
  real <- !full | !is.na(as.Date(substr(known, 1L, 10L), format = "%Y-%m-%d"))
  known <- known[real]
  if (length(known) == 0) {
    return(NA_character_)
  }
  ordered <- sort(known, method = "radix")
  if (want_max) ordered[length(ordered)] else ordered[1L]
}

#' Compute a per-group aggregate for a grouped Operations binding
#' @param dt A data.table.
#' @param group_cols Grouping column names.
#' @param name Column to aggregate.
#' @param fn Aggregation function applied to each group's values.
#' @param set_valued `TRUE` when `fn` returns a SET per group (`distinct`), so
#'   `.value` must stay a list column however few values a group happens to hold.
#' @return A data.table with `group_cols` plus a `.value` column, or `NULL` if no valid group columns.
#' @noRd
compute_group_agg <- function(dt, group_cols, name, fn, set_valued = FALSE) {
  # Grouping by fewer columns than the rule names answers a different
  # question (CORE-000214 grouped DS by USUBJID alone when EPOCH was absent).
  assert_operation_columns(dt, group_cols, "groups by")
  # The column is pulled out BEFORE the data.table call rather than looked up
  # inside it. `dt[, ..., by =]` evaluates its expression with the columns in
  # scope, so `get(name)` found any column actually called `name` in place of
  # this function's argument, then tried to look up that column's first VALUE
  # as a variable: "object 'POP1' not found". No SDTM domain has a column
  # called `name`, which is why it never showed; every USDM entity does.
  work <- dt[, group_cols, with = FALSE]
  work[[".target"]] <- dt[[name]]
  agg <- work[, list(.value = list(fn(.SD[[1L]]))), by = group_cols, .SDcols = ".target"]
  # Unlist scalar (non-set) results back into a plain column. Whether the
  # aggregation is set-valued is DECLARED by the caller, which knows the
  # operator. It used to be probed, as `!is.list(fn(character(0)))`, and the
  # probe was wrong: `distinct_values()` returns an atomic vector, so a grouped
  # `distinct` read as scalar and got unlisted whenever every group happened to
  # hold exactly one value. An atomic column then answers `values[NA]` with
  # NA_character_ where a list column answers with the empty set, so `empty`
  # returned NA instead of TRUE and CORE-000868 reported nothing for the row
  # whose set was empty. The reference never collapses: distinct.py's
  # `_apply_dropna_list` is `sorted(x.dropna())`, a list per group
  # unconditionally, merged how="left" (base_operation.py:149).
  #
  # The length guard stays. `unlist()` on groups holding more than one value
  # would change the row count rather than fail, which is the silent kind of
  # wrong.
  if (!set_valued && nrow(agg) == 0) {
    # No group at all, after a filter: unlist() gave NULL and deleted the
    # column, so every row read as no answer, where a row whose group is
    # missing from a non-empty table reads as NA. CORE-000370 reported a
    # subject or not depending on whether another subject had a record.
    agg$.value <- vector(typeof(dt[[name]]), 0L)
  } else if (!set_valued && all(lengths(agg$.value) == 1)) {
    agg$.value <- unlist(agg$.value)
  }
  agg
}

#' Compute a `dy` Operations binding (study day relative to DM.RFSTDTC)
#' @param op One Operations spec entry.
#' @param study Full study object.
#' @param current_dataset The dataset being checked.
#' @param current_domain Domain code, used to resolve a `"--"`-templated `op$name` (e.g. `"--STDTC"`).
#' @return A `per_row_binding()` of numeric study-day values.
#' @noRd
compute_dy <- function(op, study, current_dataset, current_domain) {
  n <- nrow(current_dataset$data)
  dm <- study$datasets[["DM"]]
  if (is.null(dm) || !("RFSTDTC" %in% names(dm$data)) || !("USUBJID" %in% names(current_dataset$data))) {
    return(per_row_binding(rep(NA_character_, n)))
  }
  target_name <- resolve_var_name(op$name, dataset_wildcard(current_dataset, current_domain))
  if (!(target_name %in% names(current_dataset$data))) {
    return(per_row_binding(rep(NA_character_, n)))
  }
  target_vals <- as.character(current_dataset$data[[target_name]])
  usubjid <- current_dataset$data$USUBJID

  # Each subject's reference start date, looked up for every row at once.
  # match() on a name that is absent gives NA rather than erroring, so a
  # USUBJID with no DM record - a real data-quality problem this package
  # exists to catch - yields NA for that row instead of crashing the whole
  # operation, which is what `[[` on a named atomic vector would do.
  rf <- dm$data$RFSTDTC[match(usubjid, dm$data$USUBJID)]
  rf <- as.character(rf)
  if (engine_is_core1()) {
    rf <- core1_dy_reference(current_dataset$data, target_vals)
  }

  # Worked out once per distinct (date, reference date) pair and indexed back
  # out: 1.2 million QS rows hold a few thousand such pairs, and doing the
  # whole calculation per row held several row-length copies at once.
  pair <- data.table::data.table(tv = target_vals, rv = rf)
  first <- which(!duplicated(pair))
  pos <- if (length(first) == n) seq_len(n) else
    pair[first][pair, on = c("tv", "rv"), which = TRUE]
  rm(pair)
  target_vals <- target_vals[first]
  rf <- rf[first]
  n <- length(first)

  # Vectorised for the same reason op_date.R is: this ran per row, calling the
  # SCALAR date wrappers, so the date regex was re-run twice for every row of
  # every domain for every rule needing --DY. It was 84% of a whole
  # check_study().
  # Study day is defined on the DATE portion of each timestamp, not the
  # instant: "--DY = (date portion of --DTC) - (date portion of RFSTDTC) + 1".
  # Keeping the time made difftime return fractions, so a row whose --DY was
  # perfectly correct compared unequal and got flagged. With an RFSTDTC of
  # 2012-11-30T20:00, a --DTC of 2012-11-23 gave -7.83 against a stored -7,
  # and same-day 2012-11-30T13:00 gave -0.29 against a stored 1. Any study
  # whose RFSTDTC carries a time would see nearly every --DY reported.
  target_dates <- sub("T.*$", "", target_vals)
  rf_dates <- sub("T.*$", "", rf)

  usable <- !is.na(rf) & nzchar(rf) & !is.na(target_vals) & nzchar(target_vals)
  day <- rep(NA_real_, n)
  if (any(usable)) {
    idx <- which(usable)
    # The date regex is the expensive part, so run it ONCE per vector and hand
    # the components to everything that needs them. Validating and then
    # parsing each side re-ran it, so the same two columns were scanned four
    # times instead of twice. `is_valid_date_str()` and `parse_date()` both
    # take a `comp` argument for exactly this.
    comp_t <- extract_date_components(ifelse(is.na(target_dates), "", target_dates))
    comp_r <- extract_date_components(ifelse(is.na(rf_dates), "", rf_dates))
    ok <- is_valid_date_str(target_dates[idx], subset_date_components(comp_t, idx)) &
      is_valid_date_str(rf_dates[idx], subset_date_components(comp_r, idx))
    idx <- idx[ok]
    if (length(idx) > 0) {
      delta <- as.numeric(difftime(
        parse_date(target_dates[idx], comp = subset_date_components(comp_t, idx)),
        parse_date(rf_dates[idx], comp = subset_date_components(comp_r, idx)),
        units = "days"
      ))
      # Study day has no zero: the day before the reference date is -1, the
      # reference date itself is day 1.
      day[idx] <- ifelse(delta < 0, delta, delta + 1)
    }
  }
  per_row_binding(day[pos])
}

#' RFSTDTC for CORE 1.0's study day, refusing what its SQL refuses
#'
#' 1.0 reads both dates from the row being checked, which carries DM's RFSTDTC
#' from the rule's merge (day_data_validator.py): with a subject twice in DM,
#' each row has its own. Without the column it raises, and `TO_DATE()` raises
#' on any value shaped like a date that is no date (2014-02-30), which ends the
#' rule for the dataset. Answered instead, rows were reported for a rule 1.0
#' never ran.
#'
#' @param dt The dataset being checked, after its Match Datasets merge.
#' @param target The target dates, one per row.
#' @return RFSTDTC as text, one per row.
#' @noRd
core1_dy_reference <- function(dt, target) {
  if (!"RFSTDTC" %in% names(dt)) {
    stop("needs RFSTDTC on each record, which CORE 1.0 takes from the DM merge", call. = FALSE)
  }
  rf <- as.character(dt$RFSTDTC)
  iso <- "^\\d{4}(-\\d{2}(-\\d{2}([T ]\\d{2}(:\\d{2}(:\\d{2}(\\.\\d+)?)?)?(Z|[+-]\\d{2}:?\\d{2})?)?)?)?$"
  for (x in list(target, rf)) {
    x <- x[!is.na(x) & grepl(iso, x, perl = TRUE)]
    day <- substr(x, 1L, 10L)
    full <- nchar(day) == 10L
    bad <- day[full][is.na(as.Date(day[full], format = "%Y-%m-%d"))]
    month <- substr(x[nchar(day) >= 7L], 6L, 7L)
    if (length(bad) > 0 || any(!month %in% sprintf("%02d", 1:12))) {
      stop("a date is not a real date (", c(bad, x[nchar(day) >= 7L][!month %in% sprintf("%02d", 1:12)])[1],
           "), and CORE 1.0 stops the rule on it", call. = FALSE)
    }
  }
  rf
}

#' Compute a max_date/max or min_date Operations binding
#' @param dt The domain's data.table (or `NULL`).
#' @param op One Operations spec entry.
#' @param want_max If `TRUE`, pick the maximum date per group/overall; otherwise the minimum.
#' @return A binding (see `scalar_binding()`/`grouped_binding()`), or `NULL` if it can't be computed.
#' @noRd
date_extreme_binding <- function(dt, op, want_max) {
  if (is.null(dt)) {
    return(NULL)
  }
  assert_operation_columns(dt, op$name, "takes the latest or earliest date of")
  filtered <- apply_operation_filter(dt, op$filter)
  picker <- function(x) pick_date(x, want_max = want_max)
  if (is.null(op$group)) {
    scalar_binding(picker(filtered[[op$name]]))
  } else {
    agg <- compute_group_agg(filtered, op$group, op$name, picker)
    if (is.null(agg)) NULL else grouped_binding(op$group, agg, ".value")
  }
}

#' The dataset columns an Operations entry needs by name
#'
#' Used only to decide whether the raw dataset can answer the operation at all,
#' so it lists the places a column name can appear rather than trying to be a
#' complete reading of the spec. A `$`-prefixed value is an earlier binding,
#' not a column, and is left out.
#'
#' @param op An Operations entry.
#' @return A character vector of column names, possibly empty.
#' @noRd
operation_columns_used <- function(op) {
  names_used <- c(
    as.character(unlist(op$group %||% character(0))),
    names(op$filter %||% list()),
    # `version`/`ct_version` and `term_code` name columns too, and for a rule
    # that joins another entity in they are columns of the JOINED data rather
    # than the raw dataset. Leaving them out meant the fallback below never
    # triggered for them and the operation refused a column that was there.
    as.character(op$version %||% character(0)),
    as.character(op$ct_version %||% character(0)),
    as.character(op$term_code %||% character(0)),
    as.character(op$term_value %||% character(0))
  )
  for (entry in op$map %||% list()) {
    names_used <- c(names_used, setdiff(names(entry), "output"))
  }
  names_used <- names_used[nzchar(names_used) & !startsWith(names_used, "$")]
  unique(names_used)
}

#' Look one term up per row, in the CT version that row cites
#'
#' The other shape of `codelist_terms`. [ct_terms_for()] answers "every term of
#' this codelist" once for the whole dataset; this one answers "for this row's
#' code, in this row's terminology version, what is the matching term's other
#' attribute" - the reference's `_handle_multiple_versions`, which merges the
#' dataset against the CT table on (version, codelist, term) and returns one
#' column.
#'
#' `term_code`, `term_value` and `term_pref_term` say which side the row
#' supplies, `returntype` says which side it wants, and the match is
#' case-insensitive, all as the reference has it. The default return differs by
#' supplied side: a code asks for a value, a value or a preferred term asks for
#' a code (codelist_terms.py:42-53).
#'
#' Preferred terms come from [ct_pref_terms()], a separate file loaded only when
#' a rule asks. They used to be refused outright, on the grounds that nothing
#' bundled needs them; 59 USDM rules do.
#'
#' @param op The Operations entry.
#' @param study Full study object.
#' @param dt The dataset being checked.
#' @param bindings The Operations results resolved so far.
#' @return A [per_row_binding()], one value per row.
#' @noRd
ct_terms_per_row <- function(op, study, dt, bindings = list()) {
  supplied <- if (!is.null(op$term_code)) {
    "code"
  } else if (!is.null(op$term_value)) {
    "value"
  } else {
    "pref_term"
  }
  returntype <- op$returntype %||% (if (identical(supplied, "code")) "value" else "code")
  source_col <- as.character(op$term_code %||% op$term_value %||% op$term_pref_term)[[1]]
  version_col <- as.character(op$version %||% op$ct_version %||% "")[[1]]
  if (is.null(dt) || !(source_col %in% names(dt)) || !(version_col %in% names(dt))) {
    stop("codelist_terms needs columns '", source_col, "' and '", version_col,
         "', which this dataset does not have", call. = FALSE)
  }
  tbl <- ct_codelists()
  if (is.null(tbl)) {
    stop("the bundled controlled terminology is not installed", call. = FALSE)
  }
  # `codelist_code` is normally an earlier Operations result, written
  # `$codelist_code`. Resolved against an empty binding list it fell through to
  # the literal-text branch, so the lookup key was the string "$codelist_code",
  # which matches no codelist, and every row of every one of these rules came
  # back NA. The sibling `codelist_extensible` passed its bindings all along.
  codelist_code <- resolve_operation_reference(op$codelist_code, bindings, dt)
  if (is.null(codelist_code)) {
    stop("codelist_terms cannot resolve its codelist code", call. = FALSE)
  }
  family <- ct_family_for(op$ct_package_type)
  versions <- trimws(as.character(dt[[version_col]]))
  packages <- ifelse(is.na(versions) | !nzchar(versions), NA_character_,
                     paste0(family, "-", versions))
  codes <- rep_len(as.character(codelist_code), nrow(dt))
  keys <- tolower(trimws(as.character(dt[[source_col]])))

  # One split per distinct (package, codelist) rather than per row: a study can
  # hold thousands of rows citing a handful of versions.
  wanted <- unique(data.table::data.table(package = packages, codelist_code = codes))
  wanted <- wanted[!is.na(wanted$package), ]
  # Preferred terms live in their own file, in the same row order, so the row
  # index found in the main table indexes that one too. Read only when a side
  # of this operation actually asks for one, which is what keeps its 19 MB out
  # of every other study.
  prefs <- if ("pref_term" %in% c(supplied, returntype)) {
    p <- ct_pref_terms()
    if (is.null(p)) {
      stop("needs controlled terminology preferred terms, which are not ",
           "installed with this build of the package", call. = FALSE)
    }
    p$term_pref_terms
  } else {
    NULL
  }
  term_field <- function(kind, row) {
    switch(kind,
      code = tbl$term_codes[row],
      value = tbl$term_values[row],
      pref_term = prefs[row]
    )
  }
  lookup <- list()
  for (i in seq_len(nrow(wanted))) {
    row <- match(paste(wanted$package[i], wanted$codelist_code[i]),
                 paste(tbl$package, tbl$codelist_code))
    if (is.na(row)) {
      next
    }
    # The Unit Separator the build joins terms with, as ct_terms_for() has it.
    # This said "" - an empty separator, which strsplit() reads as "split into
    # single characters", so a codelist's terms came back as a pile of letters
    # and no row ever matched. Unreachable while every rule using this function
    # was skipped for want of preferred terms, which is exactly why it survived.
    split_field <- function(x) if (nzchar(x)) strsplit(x, "\x1f", fixed = TRUE)[[1]] else character(0)
    from <- split_field(term_field(supplied, row))
    to <- split_field(term_field(returntype, row))
    if (length(from) == length(to)) {
      lookup[[paste(wanted$package[i], wanted$codelist_code[i])]] <-
        stats::setNames(to, tolower(from))
    }
  }
  out <- vapply(seq_len(nrow(dt)), function(i) {
    entry <- lookup[[paste(packages[i], codes[i])]]
    if (is.null(entry) || is.na(keys[i]) || !nzchar(keys[i])) {
      return(NA_character_)
    }
    # match(), not `entry[[key]]`. `[[` on a named CHARACTER vector raises
    # "subscript out of bounds" for a name that is not there rather than
    # returning NULL, so the is.null() guard that used to be here never ran and
    # a value absent from the codelist aborted the whole operation. That value
    # is the normal case for these rules: it is the violation they look for.
    j <- match(keys[i], names(entry))
    if (is.na(j)) NA_character_ else unname(entry[[j]])
  }, character(1))
  per_row_binding(out)
}

#' Which bundled CT family a declared `ct_package_type` names
#'
#' The reference builds this name by lower-casing the declared type and
#' appending "ct" (`_ct_package_type_api_name`, rule_processor.py:339-342), then
#' uses it as the cache file's own prefix. So DDF means ddfct, which is bundled
#' like the rest. Matching on ADAM and SEND and defaulting everything else to
#' sdtmct - the rule `get_codelist_attributes` follows, and which
#' [ct_packages_per_row()] still implements for it - silently sent all 116 of
#' the DDF `codelist_terms` operations to sdtmct, where their codelists are not.
#'
#' An undeclared type is refused rather than guessed at. This used to fall back
#' to the study's standard, which is coreval's own invention: the reference
#' passes None and looks for a "None-<version>" cache that cannot exist, so it
#' finds no terminology at all. Every operation in the 1054-rule build that
#' reaches here declares a type, so nothing is lost by saying so out loud.
#'
#' @param what A declared `ct_package_type`, e.g. `"SDTM"`, `"DDF"`.
#' @return A family prefix, e.g. `"sdtmct"`, `"ddfct"`.
#' @noRd
ct_family_for <- function(what) {
  declared <- trimws(as.character(what %||% "")[[1]])
  if (!nzchar(declared)) {
    stop("this operation names no ct_package_type, so there is no terminology ",
         "package to look its terms up in", call. = FALSE)
  }
  paste0(tolower(declared), "ct")
}

#' Resolve an Operations parameter that may name a column, a binding, or a literal
#'
#' A parameter like `codelist_code` can be `$codelist_code` (an earlier
#' Operations result), a column of the dataset, or a plain value. The reference
#' does not distinguish, because it writes every operation result into the
#' dataset as a column and then just looks for the name; bindings are kept
#' separate here, so the three cases are tried in that order.
#'
#' @param value The parameter, possibly `NULL`.
#' @param bindings Bindings resolved so far.
#' @param dt The dataset being checked.
#' @return A character vector (length 1, or one per row), or `NULL`.
#' @noRd
resolve_operation_reference <- function(value, bindings, dt) {
  if (is.null(value)) {
    return(NULL)
  }
  # A list written out in the rule is that list (set_operation_base.py,
  # _resolve_param). Read through its first element, CORE-000737's 41
  # parameter codes were one.
  if (length(value) > 1) {
    return(as.character(unlist(value)))
  }
  key <- as.character(value)[[1]]
  bound <- bindings[[key]]
  if (!is.null(bound)) {
    if (identical(bound$kind, "scalar") || identical(bound$kind, "per_row")) {
      return(as.character(bound$value))
    }
    return(NULL)
  }
  if (!is.null(dt) && key %in% names(dt)) {
    return(as.character(dt[[key]]))
  }
  # Not a binding and not a column, so the rule means the text itself. A
  # codelist C-code written out in full is a legitimate way to say it.
  key
}

#' Rename a grouped binding's group columns to their `group_aliases`
#'
#' An Operations entry can aggregate over one dataset and be used while
#' checking another: `record_count` with `domain: StudyIdentifier`,
#' `group: parent_id`, `group_aliases: id` counts StudyIdentifier rows per
#' `parent_id` and joins the answer onto StudyVersion's `id`. The group columns
#' are named as the SOURCE holds them, and the aliases name the same columns as
#' the dataset being checked holds them.
#'
#' Positional, per the reference's `_rename_grouping_columns`: alias `i`
#' replaces group column `i`, and a group column with no alias keeps its name.
#' Applied to whatever the operation produced rather than inside each type,
#' because the reference does it once for every grouped result too.
#'
#' Without this the join back onto each row matches on a column the dataset
#' being checked does not have, so every row resolves to nothing and the
#' condition reads as unresolvable. That is what left CORE-000401's
#' `$num_sponsor_ids` empty and stopped the rule reporting anything.
#'
#' @param binding A binding from `compute_operation()`, possibly `NULL`.
#' @param op The Operations entry.
#' @return The binding, with group columns renamed where an alias applies.
#' @noRd
apply_group_aliases <- function(binding, op) {
  aliases <- op$group_aliases
  if (is.null(binding) || is.null(aliases) || !identical(binding$kind, "grouped")) {
    return(binding)
  }
  aliases <- as.character(unlist(aliases))
  group <- as.character(unlist(op$group))
  # The binding's own group_cols, not op$group: a group column that was not a
  # column of the source data has already been dropped, so positions are taken
  # from what actually survived.
  for (i in seq_along(binding$group_cols)) {
    pos <- match(binding$group_cols[[i]], group)
    if (!is.na(pos) && pos <= length(aliases) && !identical(aliases[[pos]], binding$group_cols[[i]])) {
      data.table::setnames(binding$table, binding$group_cols[[i]], aliases[[pos]])
      binding$group_cols[[i]] <- aliases[[pos]]
    }
  }
  binding
}

#' The largest or smallest value of a column, whatever its type
#'
#' `max`/`min` and `max_date`/`min_date` are four different operations in the
#' reference, not two: `Maximum` is a plain aggregate over whatever the column
#' holds, while `MaxDate` parses ISO 8601 first. Both `max` and `max_date`
#' routed through the date picker here, which validates against a date regex
#' and yields NA for anything else, so `max` over a non-date column silently
#' produced no binding at all and the rule using it quietly found nothing.
#'
#' Only one bundled rule uses `max` today and its column is a date, so nothing
#' shipped was wrong. USDM's CORE-000808 takes `min` of an `id` column holding
#' values like `Code_16`, which is what made the gap visible.
#'
#' Blank strings are dropped before comparing. An empty character is not a
#' value, and keeping it would make it the minimum of every text column.
#'
#' @param dt A data.table, or `NULL`.
#' @param op The Operations entry.
#' @param want_max `TRUE` for the maximum.
#' @return A binding, or `NULL` when the column is absent.
#' @noRd
extreme_binding <- function(dt, op, want_max, bindings = list()) {
  # The largest or smallest of an earlier operation's values: CORE-002112
  # takes the max of `$count_ietestcd`, a count per IETESTCD. Read as a
  # column name it matched nothing, and the rule silently found nothing.
  if (is.character(op$name) && startsWith(op$name, "$") && is.null(op$group)) {
    b <- bindings[[op$name]]
    if (is.null(b)) {
      return(NULL)
    }
    v <- unlist(if (identical(b$kind, "grouped")) b$table[[b$value_col]] else b$value)
    v <- v[!is.na(v)]
    if (is.character(v)) v <- v[nzchar(v)]
    if (length(v) == 0) {
      return(scalar_binding(NA))
    }
    return(scalar_binding(if (want_max) max(v) else min(v)))
  }
  if (is.null(dt)) {
    return(NULL)
  }
  assert_operation_columns(dt, op$name, "takes the largest or smallest value of")
  filtered <- apply_operation_filter(dt, op$filter)
  picker <- function(x) {
    if (is.character(x)) x <- x[!is.na(x) & nzchar(x)] else x <- x[!is.na(x)]
    if (length(x) == 0) {
      return(if (is.character(x)) NA_character_ else NA_real_)
    }
    if (want_max) max(x) else min(x)
  }
  if (is.null(op$group)) {
    scalar_binding(picker(filtered[[op$name]]))
  } else {
    agg <- compute_group_agg(filtered, op$group, op$name, picker)
    if (is.null(agg)) NULL else grouped_binding(op$group, agg, ".value")
  }
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# The CDISC Library's own variable metadata, for whichever standard the
# study actually declares. Keyed by (standard, version, domain, variable),
# with Core designation, ordinal, label, role and data type.
#
# A CORE test case that LOOKS SDTM-flavoured is not necessarily SDTMIG - its
# `_env` can declare SENDIG or another standard entirely (CORE-000355's EX
# fixture is SENDIG 3.1). Using SDTMIG's list there would produce a
# plausible-but-wrong answer, so the standard is always resolved from the
# study rather than assumed.
# The newest ordinary version among a standard's cached versions.
#
# Not `max()`: alongside the numbered releases ("3-1-2", "3-4") the cache
# also holds APPENDIX variants keyed by name ("ap-1-0", "md-1-0", "md-1-1"),
# and a plain lexicographic max picks "md-1-1" over "3-4" - silently
# selecting an appendix's variable list as if it were the newest SDTMIG.
# Numbered versions are also compared component-wise, so "3-10" would sort
# above "3-4" rather than below it as string comparison would have it.
#' Pick the newest numbered version from a set of CDISC Library version strings
#' @param versions Character vector of dashed version strings.
#' @return A single version string.
#' @noRd
newest_library_version <- function(versions) {
  versions <- unique(versions)
  numbered <- versions[grepl("^[0-9]", versions)]
  if (length(numbered) == 0) {
    return(max(versions))
  }
  parts <- lapply(strsplit(numbered, "-", fixed = TRUE), as.numeric)
  width <- max(lengths(parts))
  padded <- vapply(parts, function(p) {
    paste(sprintf("%06d", c(p, rep(0, width - length(p)))), collapse = ".")
  }, character(1))
  numbered[order(padded)][length(numbered)]
}

#' The rows of a bundled Library table for a study's standard and version
#'
#' The Library keeps a guide's sub-variants under their base standard, with
#' the variant folded into the version: SENDIG-DART 1.1 is `sendig` /
#' `dart-1-1`, SDTMIG-MD 1.0 is `sdtmig` / `md-1-0`. CDISC's engine reads them
#' that way (utilities/utils.py, normalize_standard_input). Looked up by the
#' product name as given, a DART study found no rows at all, and its
#' required-variable rules ran and reported nothing.
#'
#' A plain SENDIG or SDTMIG study is never answered from a variant's rows,
#' even when its version is unknown and the newest is taken.
#'
#' @param tbl A table with `standard` and `version` columns.
#' @param study Full study object.
#' @return The matching rows, possibly none.
#' @noRd
library_rows <- function(tbl, study) {
  product <- study$standard$product %||% NA_character_
  standard <- if (is.na(product)) "sdtmig" else tolower(product)
  if (identical(standard, "tig")) {
    standard <- tig_library_standard(study)
  }
  version <- study$standard$version %||% NA_character_
  variant <- regmatches(standard, regexec("^(sendig|sdtmig)-(.+)$", standard))[[1]]
  if (length(variant) == 3) {
    rows <- tbl[tbl$standard == variant[[2]] & startsWith(tbl$version, paste0(variant[[3]], "-")), ]
    if (!is.na(version) && nzchar(version)) {
      version <- paste0(variant[[3]], "-", version)
    }
  } else {
    rows <- tbl[tbl$standard == standard, ]
    if (standard %in% c("sendig", "sdtmig")) {
      rows <- rows[grepl("^[0-9]", rows$version), ]
    }
  }
  if (nrow(rows) == 0) {
    return(rows)
  }
  rows[rows$version == pick_library_version(version, rows$version), ]
}

#' Rows of CDISC Library variable metadata matching a study's standard and domain
#' @param study Full study object (its `$standard` selects standard/version).
#' @param domain Domain code.
#' @return A data.frame of matching rows (possibly zero-row).
#' @noRd
library_variables_for <- function(study, domain) {
  # Looked up by the domain a dataset belongs to, so LB1 finds LB's variables.
  domain <- domain_code_of(study, domain)
  # TIG bundles a table per sub-standard (tig-sdtm, tig-send, tig-adam), as
  # the engine fetches the Library standard per sub-standard
  # (cdisc_library_service.py). Fixed to tig-sdtm, a SEND study was told its
  # DM lacked RACE and DTHFL. An undeclared or unknown version falls back to
  # the newest available for that standard.
  rows <- library_rows(.coreval_env$library_variables, study)

  # Every SUPPxx dataset (SUPPAE, SUPPDM, ...) follows the SUPPQUAL template
  # and is keyed as "SUPPQUAL" in the Library data, not by its own literal
  # domain name - the same fallback domain_class() already uses.
  lookup_domain <- if (startsWith(toupper(domain), "SUPP") && nchar(domain) > 4) "SUPPQUAL" else domain
  rows[toupper(rows$domain) == toupper(lookup_domain), ]
}

#' The label the STANDARD gives a domain, for a study's declared standard
#'
#' Not the label the study's own metadata carries. The reference reads this from
#' the standard's dataset metadata (`operations/domain_label.py`), and the two
#' differ: SENDIG calls `LB` "Laboratory" where SDTMIG calls it
#' "Laboratory Test Results". CORE-000272 asks whether `--CAT` equals that
#' label, so answering with the study's own label answers a different question -
#' it missed the violation CDISC's engine reports on that rule's own fixture,
#' whose `.env` declares SENDIG 3-1.
#'
#' Falls back to the dataset's own label when the standard or domain is unknown,
#' which is better than returning nothing for a sponsor's custom domain.
#'
#' @param study Full study object (its `$standard` selects standard/version).
#' @param domain Domain code.
#' @param dataset The domain's dataset, for the fallback label.
#' @return A single label string, or `NA_character_`.
#' @noRd
standard_domain_label <- function(study, domain, dataset = NULL) {
  domain <- domain_code_of(study, domain)
  fallback <- if (is.null(dataset)) NA_character_ else (dataset$label %||% NA_character_)
  tbl <- .coreval_env$dataset_labels
  if (is.null(tbl)) {
    return(fallback)
  }
  rows <- library_rows(tbl, study)
  if (nrow(rows) == 0) {
    return(fallback)
  }
  hit <- rows$label[toupper(rows$domain) == toupper(domain)]
  if (length(hit) == 0) fallback else hit[1]
}

# Class names differ cosmetically between sources ("FINDINGS ABOUT" in a
# rule's Scope, "Findings About" in the Model cache), so compare them
# case- and hyphen-insensitively rather than literally.
#' Normalize an observation-class name for comparison
#' @param x Character vector of class names.
#' @return The normalized names.
#' @noRd
normalize_class <- function(x) toupper(gsub("-", " ", x, fixed = TRUE))

# An Operations spec can narrow a metadata lookup to rows whose `key_name`
# field equals `key_value` (e.g. role == "Timing"). Both keys are optional;
# without them every row is kept.
#' Apply an Operations spec's optional `key_name`/`key_value` filter
#' @param rows A data.frame of metadata rows.
#' @param op One Operations spec entry.
#' @return The filtered rows.
#' @noRd
filter_metadata_rows <- function(rows, op) {
  key <- op$key_name
  if (is.null(key) || nrow(rows) == 0 || !(key %in% names(rows))) {
    return(rows)
  }
  rows[!is.na(rows[[key]]) & rows[[key]] == op$key_value, ]
}

# The SDTM Model's own variables for a domain's observation class, with the
# generic "--" templates resolved against that domain (so "--CHENDY" becomes
# "LBCHENDY" for LB).
#
# This is the FALLBACK behind library_variables_for(): an Implementation
# Guide's per-domain list doesn't enumerate every variable a sponsor may
# legitimately use, but the Model's generic templates cover many of them.
# Without it a Model-defined variable looks entirely undefined, and rules
# comparing observed metadata against the Library's treat it as unknown
# rather than checking it against the type the Model actually specifies.
#' The SDTM Model's variables for a domain, with `"--"` templates resolved
#' @param domain Domain code.
#' @param dataset The dataset being checked, for `"--"` resolution.
#' @return A data.frame with `variable`, `label`, `role`, `type`.
#' @noRd
model_variables_for <- function(domain, dataset = NULL) {
  tbl <- .coreval_env$model_variables
  cls <- dataset_class(dataset, domain)
  # Every class inherits the General Observations variables, and Findings
  # About the Findings class's too (get_allowed_class_variables()).
  classes <- c("General Observations", cls)
  if (identical(normalize_class(cls), normalize_class("FINDINGS ABOUT"))) {
    classes <- c(classes, "Findings")
  }
  rows <- tbl[normalize_class(tbl$class) %in% normalize_class(classes), ]
  if (nrow(rows) == 0) {
    return(rows)
  }
  rows$variable <- resolve_var_name(rows$variable, dataset_wildcard(dataset, domain))
  rows[!duplicated(rows$variable), ]
}

# The standard's full expected variable ORDER for a domain, which is NOT
# either source read alone: the reference merges the Implementation Guide's
# per-domain list INTO the SDTM Model's, positionally
# (`sdtm_utilities.get_variables_metadata_from_standard`).
#
# The Model supplies the skeleton, in three sections - General Observations
# identifiers, the class's own variables, then General Observations timing.
# Each IG variable then either REPLACES a Model variable of the same name,
# keeping the Model's position, or is INSERTED at its section's boundary:
# an Identifier after the identifiers, a Timing at the very end, anything
# else just before the timing section.
#
# Order is the entire point - the only rule using this asks whether a
# dataset's column order is an ordered subset of the standard's - so
# approximating it is worse than not answering. Appending the Model's
# extras at the end, for instance, puts CMDTC after CMSTDTC and reports a
# violation that isn't there.
#' The standard's expected variable order for a domain (IG merged into Model)
#' @param study Full study object (its `$standard` selects standard/version).
#' @param domain Domain code.
#' @param dataset The dataset being checked, for `"--"` resolution.
#' @return A character vector of variable names in the standard's order.
#' @noRd
standard_variable_order <- function(study, domain, dataset) {
  cls <- dataset_class(dataset, domain)
  model <- .coreval_env$model_variables
  wildcard <- dataset_wildcard(dataset, domain)

  # Only the three general observation classes (plus Findings About) build
  # from the Model at all. Everything else - Special Purpose, Trial Design,
  # Relationship - takes the Implementation Guide's list verbatim, in its
  # own ordinal order. Giving those the Model's identifier/timing skeleton
  # too would pad the expected order with variables the standard doesn't
  # list for them, and an "is this an ordered subset" check would then
  # accept orders it should reject (caught on SE).
  detectable <- normalize_class(c("Findings", "Interventions", "Events", "Findings About"))
  if (!(normalize_class(cls) %in% detectable)) {
    ig_only <- library_variables_for(study, domain)
    if (nrow(ig_only) == 0) {
      return(character(0))
    }
    ig_only <- ig_only[order(ig_only$ordinal), , drop = FALSE]
    return(resolve_var_name(ig_only$variable, wildcard))
  }

  in_class <- normalize_class(model$class) == normalize_class(cls)
  if (!any(in_class)) {
    return(character(0))
  }
  rows <- model[in_class, ]
  ordered <- function(x) x[order(x$ordinal), , drop = FALSE]
  from_general <- normalize_class(rows$source_class) == normalize_class("General Observations")

  identifiers <- ordered(rows[from_general & rows$role == "Identifier", ])$variable
  timing <- ordered(rows[from_general & rows$role == "Timing", ])$variable
  class_own <- ordered(rows[!from_general, ])$variable

  # Findings About is a special case in the reference: it inherits the
  # FINDINGS class variables too, and its own variables are SPLICED INTO
  # them immediately after "--TEST" rather than appended. Getting this wrong
  # only shows up as a wrong ORDER, which is precisely what the rule using
  # this checks.
  if (identical(normalize_class(cls), normalize_class("Findings About"))) {
    findings <- model[
      normalize_class(model$class) == normalize_class("Findings") &
        normalize_class(model$source_class) != normalize_class("General Observations"),
    ]
    findings_own <- ordered(findings)$variable
    at <- match("--TEST", findings_own)
    if (!is.na(at)) {
      class_own <- c(findings_own[seq_len(at)], class_own, findings_own[-seq_len(at)])
    }
  }
  skeleton <- resolve_var_name(c(identifiers, class_own, timing), wildcard)
  n_identifiers <- length(identifiers)
  n_timing <- length(timing)

  ig <- library_variables_for(study, domain)
  if (nrow(ig) == 0) {
    return(skeleton)
  }
  ig <- ig[order(ig$ordinal), , drop = FALSE]
  ig_names <- resolve_var_name(ig$variable, wildcard)

  for (k in seq_along(ig_names)) {
    name <- ig_names[k]
    at <- match(name, skeleton)
    if (!is.na(at)) {
      next # already positioned by the Model
    }
    role <- ig$role[k]
    insert_at <- if (identical(role, "Identifier")) {
      n_identifiers
    } else if (identical(role, "Timing")) {
      length(skeleton)
    } else {
      length(skeleton) - n_timing
    }
    skeleton <- append(skeleton, name, after = insert_at)
    if (identical(role, "Identifier")) {
      n_identifiers <- n_identifiers + 1L
    } else if (identical(role, "Timing")) {
      n_timing <- n_timing + 1L
    }
  }
  skeleton
}

#' Look up a domain's variables at a given Core designation (Req/Exp), standard- and version-aware
#' @param study Full study object.
#' @param domain Domain code.
#' @param core_value One of `"Req"`, `"Exp"`.
#' @return A character vector of variable names in ordinal order, or `NULL` if unresolvable.
#' @noRd
sdtmig_variables_for <- function(study, domain, core_value) {
  rows <- library_variables_for(study, domain)
  rows <- rows[rows$core == core_value, ]
  if (nrow(rows) == 0) {
    return(NULL)
  }
  rows$variable[order(rows$ordinal)]
}

#' The bundled Controlled Terminology table, read on first use
#'
#' Not loaded in `.onLoad()` like the other bundled metadata. It is the largest
#' thing the package ships - 0.54 MB on disk, about 16 MB once expanded - and
#' only the handful of rules that ask about codelist membership need it, so a
#' session that never runs one pays nothing.
#'
#' @return A data.frame of codelists, or `NULL` if the file is not installed.
#' @noRd
ct_codelists <- function() {
  if (is.null(.coreval_env$ct_codelists)) {
    path <- system.file("extdata", "ct_codelists.rds", package = "coreval")
    if (!nzchar(path)) {
      return(NULL)
    }
    .coreval_env$ct_codelists <- readRDS(path)
  }
  .coreval_env$ct_codelists
}

#' The preferred term of every bundled Controlled Terminology term
#'
#' A second file rather than a column of [ct_codelists()], and read on first use
#' for the same reason that one is: folded in it would take the loaded table
#' from about 16 MB to about 35 MB, and no rule coreval bundles asks for a
#' preferred term. 59 USDM rules do. Same rows in the same order as
#' [ct_codelists()], enforced at build time by data-raw/ct_pref_terms.R, so a
#' row index into one indexes the other.
#'
#' @return A data.frame keyed by `package` and `codelist_code`, or `NULL` if the
#'   file is not installed.
#' @noRd
ct_pref_terms <- function() {
  if (is.null(.coreval_env$ct_pref_terms)) {
    path <- system.file("extdata", "ct_pref_terms.rds", package = "coreval")
    if (!nzchar(path)) {
      return(NULL)
    }
    .coreval_env$ct_pref_terms <- readRDS(path)
  }
  .coreval_env$ct_pref_terms
}

#' The synonyms of every term of every extensible bundled codelist
#'
#' A third file, read on first use, for CORE 1.0's CORE-002117 alone. Keyed by
#' `package` and `codelist_code` like [ct_codelists()], with one field per term
#' in that table's term order (data-raw/ct_synonyms.R checks the alignment).
#'
#' @return A data.frame, or `NULL` if the file is not installed.
#' @noRd
ct_synonyms <- function() {
  if (is.null(.coreval_env$ct_synonyms)) {
    path <- system.file("extdata", "ct_synonyms.rds", package = "coreval")
    if (!nzchar(path)) {
      return(NULL)
    }
    .coreval_env$ct_synonyms <- readRDS(path)
  }
  .coreval_env$ct_synonyms
}

#' Extended define terms that an extensible codelist already covers
#'
#' CORE 1.0's define_extended_terms_in_ct.py. Each term the define marks
#' `def:ExtendedValue="Yes"` is compared with the terms of the codelist of the
#' same C-code in the study's terminology. It is reported when it equals a
#' term's submission value, equals one of that term's synonyms, or, where the
#' submission value is a ";"-separated list, when every ";"-separated part of
#' it is one of that list's parts. Parts and synonyms are trimmed; the
#' extended term itself is not, as there.
#'
#' @param extended The define's extended terms: `name`, `codelist`, `value`.
#' @param package The terminology package to compare against.
#' @param case_sensitive As the operation's `case_sensitive`, default `TRUE`.
#' @return Unique `"name (code): value"` strings, in the engine's order.
#' @noRd
define_extended_terms_in_ct <- function(extended, package, case_sensitive = TRUE) {
  cl <- ct_codelists()
  syn <- ct_synonyms()
  if (is.null(cl) || is.null(syn)) {
    stop("the bundled controlled terminology synonyms are not installed", call. = FALSE)
  }
  fold <- if (isTRUE(case_sensitive)) identity else toupper
  split_parts <- function(x) trimws(strsplit(x, ";", fixed = TRUE)[[1]])
  sep <- "\x1f"
  hits <- character(0)
  extended <- extended[!is.na(extended$value) & nzchar(extended$value) &
                         !is.na(extended$codelist), , drop = FALSE]
  for (code in unique(extended$codelist)) {
    row <- which(cl$package == package & cl$codelist_code == code)
    if (!length(row)) next
    values <- strsplit(cl$term_values[row[[1]]], sep, fixed = TRUE)[[1]]
    s <- which(syn$package == package & syn$codelist_code == code)
    synonyms <- if (length(s)) {
      out <- strsplit(syn$term_synonyms[s[[1]]], sep, fixed = TRUE)[[1]]
      c(out, rep("", length(values) - length(out)))
    } else {
      rep("", length(values))
    }
    lib_value <- fold(values)
    lib_syn <- lapply(synonyms, function(x) if (nzchar(x)) fold(split_parts(x)) else character(0))
    multi <- grepl(";", values, fixed = TRUE)
    lib_parts <- lapply(values, function(x) fold(split_parts(x)))
    mine <- extended[extended$codelist == code, , drop = FALSE]
    for (i in seq_len(nrow(mine))) {
      v <- fold(mine$value[[i]])
      ext_parts <- fold(split_parts(mine$value[[i]]))
      covered <- any(lib_value == v) ||
        any(vapply(lib_syn, function(x) v %in% x, logical(1))) ||
        any(multi & vapply(lib_parts, function(x) all(ext_parts %in% x), logical(1)))
      if (covered) {
        hits <- c(hits, paste0(mine$name[[i]], " (", code, "): ", mine$value[[i]]))
      }
    }
  }
  # The engine's ORDER BY runs under a locale collation, which puts
  # "Age at Death" before "AGEDTH". Case-folded first, then as written, gives
  # that order on every platform.
  hits <- unique(hits)
  hits[order(tolower(hits), hits, method = "radix")]
}

#' Package names of the bundled Controlled Terminology
#' @return A character vector, e.g. `"sdtmct-2026-03-27"`.
#' @noRd
ct_package_names <- function() {
  tbl <- ct_codelists()
  if (is.null(tbl)) character(0) else sort(unique(tbl$package))
}

#' The terms (or codes) of the codelists an Operations entry names
#'
#' Mirrors the reference's `CodelistTerms._handle_single_version()`: look each
#' codelist up by SUBMISSION VALUE, case-insensitively, within one CT package,
#' and return either the codelist's own attribute or its terms', depending on
#' `level` and `returntype`.
#'
#' Which package is used is the caller's choice, exactly as it is for the
#' reference's `-ct` argument - terminology changes between releases, so
#' picking one on the user's behalf would judge a study against terms it never
#' declared. A codelist the package does not contain raises, because answering
#' "not in the codelist" from a codelist that was never found would report
#' every value in the column as a violation.
#'
#' @param op The Operations entry.
#' @param study The study, for its declared `ct_package`.
#' @return A character vector of values or codes.
#' @noRd
ct_terms_for <- function(op, study) {
  package <- study$ct_package
  tbl <- ct_codelists()
  if (is.null(tbl)) {
    stop("the bundled controlled terminology is not installed", call. = FALSE)
  }
  rows <- tbl[tbl$package == package, ]
  if (nrow(rows) == 0) {
    stop("no bundled controlled terminology package named '", package, "'",
         call. = FALSE)
  }
  wanted <- as.character(unlist(op$codelists, use.names = FALSE))
  level <- op$level %||% "term"
  returntype <- op$returntype %||% (if (identical(level, "codelist")) "value" else "code")

  out <- character(0)
  for (name in wanted) {
    i <- match(tolower(name), tolower(rows$codelist))
    if (is.na(i)) {
      stop("codelist '", name, "' is not in controlled terminology package '",
           package, "'", call. = FALSE)
    }
    out <- c(out, if (identical(level, "codelist")) {
      if (identical(returntype, "code")) rows$codelist_code[i] else rows$codelist[i]
    } else {
      field <- if (identical(returntype, "value")) rows$term_values[i] else rows$term_codes[i]
      if (nzchar(field)) strsplit(field, "\x1f", fixed = TRUE)[[1]] else character(0)
    })
  }
  out
}

# Every Operations type compute_operation() can actually compute. The single
# source of truth: the conformance harness reads THIS, rather than keeping its
# own copy that could drift from what the switch below handles.
#
# It exists because the switch used to fall through to NULL for anything it did
# not recognise, so a rule declaring an unimplemented Operations type produced
# no binding, and its condition then resolved to literal text - reporting
# nothing at all, or everything, with no indication either way. CORE-000934
# (`split_by`) did exactly that: CDISC's engine reports rows 4 and 5 for its
# own fixture and check_study() reported none.
implemented_operation_types <- c(
  "codelist_terms",
  "get_codelist_attributes",
  "split_by",
  "dataset_names",
  "distinct",
  "domain_is_custom",
  "domain_label",
  "dy",
  "expected_variables",
  "extract_metadata",
  "get_column_order_from_dataset",
  "get_column_order_from_library",
  "get_dataset_filtered_variables",
  "get_model_column_order",
  "get_model_filtered_variables",
  "get_parent_model_column_order",
  "get_xhtml_errors",
  "get_countries",
  "global_max_variable_length",
  "global_min_variable_length",
  "max_variable_value_length",
  "get_define_external_dictionary_version",
  "get_external_dictionary_version",
  "define_extended_terms_in_ct",
  "define_variable_metadata",
  "intersect",
  "label_referenced_variable_metadata",
  "codelist_extensible",
  "map",
  "max",
  "max_date",
  "min",
  "min_date",
  "minus",
  "record_count",
  "referenced_domain_variable_names",
  "required_variables",
  "standard_domains",
  "study_domains",
  "valid_codelist_dates",
  "variable_count",
  "variable_exists"
)

# The reference offers two modes (minus.py) and the bundled rules take the
# default, order-sensitive one. Order-insensitive is a plain set difference
# keeping the left side's order. Order-sensitive walks the right side in order
# and subtracts each element against the left side's REMAINING part, so a left
# element that reappears out of order survives. The two agree whenever the
# right side is a subset of the left in the same order, which is the ordinary
# case; they part company on duplicates and on scrambled order, so the mode is
# ported rather than approximated.
#' Set difference, in either of the reference's two modes
#' @param left,right Character vectors.
#' @param order_insensitive Use the plain set difference.
#' @return A character vector.
#' @noRd
set_difference <- function(left, right, order_insensitive = FALSE) {
  if (order_insensitive) {
    return(left[!left %in% right])
  }
  out <- character(0)
  start <- 1L
  for (item in right) {
    remaining <- left[seq.int(start, length(left))[seq_len(max(0L, length(left) - start + 1L))]]
    if (!(item %in% remaining)) {
      next
    }
    matched <- FALSE
    i <- start
    while (i <= length(left)) {
      if (!identical(left[[i]], item)) {
        if (matched) {
          break
        }
        out <- c(out, left[[i]])
      } else {
        start <- i + 1L
        matched <- TRUE
      }
      i <- i + 1L
    }
  }
  if (start <= length(left)) {
    out <- c(out, left[seq.int(start, length(left))])
  }
  out
}

#' Compute one Operations spec entry into a binding
#' @param op One Operations spec entry.
#' @param study Full study object.
#' @param current_domain Domain code of the dataset being checked.
#' @param current_dataset The dataset being checked.
#' @return A binding (see `scalar_binding()`/`grouped_binding()`/`per_row_binding()`), or `NULL`
#'   if the operation can't be computed (unimplemented, or missing data/column).
#' @noRd
compute_operation <- function(op, study, current_domain, current_dataset, bindings = list()) {
  # A `group` entry can be a `$`-binding standing for a SET of column names
  # rather than a single column (CORE-001034 groups by "$TIMING_VARIABLES").
  # Left unexpanded it matches no column, is silently dropped, and the
  # grouping is quietly coarser than the rule asked for - which inflates
  # every count rather than failing visibly.
  #
  # Which columns came from such a set is kept: CDISC's engine skips a set
  # member the dataset does not have (record_count.py,
  # _build_effective_grouping: "Variables from an expanded list that are not
  # present in the dataframe are skipped"), while a column the rule names
  # itself must be there.
  group_from_set <- logical(0)
  if (!is.null(op$group)) {
    parts <- lapply(op$group, function(g) {
      if (is.character(g) && length(g) == 1L && startsWith(g, "$")) {
        b <- bindings[[g]]
        cols <- if (is.null(b)) character(0) else as.character(b$value)
        list(cols = cols, from_set = rep(TRUE, length(cols)))
      } else {
        list(cols = as.character(g), from_set = rep(FALSE, length(g)))
      }
    })
    op$group <- unlist(lapply(parts, `[[`, "cols"), use.names = FALSE)
    group_from_set <- unlist(lapply(parts, `[[`, "from_set"), use.names = FALSE)
  }
  # An Operations `domain` can be a "--" template like "SUPP--" meaning
  # "this domain's supplemental dataset". Resolving "--" to the DOMAIN
  # column's value doesn't work for a SUPP dataset (it has no DOMAIN of its
  # own), so when the template's resolution isn't a real dataset but the
  # CURRENT dataset's own name fits the template, the rule is talking about
  # the dataset being checked - which is the case for every bundled rule
  # scoped to SUPP--/CO/RELREC.
  # Exact, not `op$domain`: `$` on a list matches a prefix, so an operation
  # with only `domain_class: TRIAL DESIGN` (CORE-002056's standard_domains)
  # read as one over a dataset called "TRIAL DESIGN".
  op_domain <- op[["domain", exact = TRUE]]
  domain <- if (!is.null(op_domain)) op_domain else current_domain
  if (is.character(domain) && length(domain) == 1L && grepl("--", domain, fixed = TRUE)) {
    resolved <- sub("--", dataset_wildcard(current_dataset, current_domain), domain, fixed = TRUE)
    domain <- if (!is.null(study$datasets[[toupper(resolved)]])) {
      resolved
    } else if (grepl(paste0("^", sub("--", ".*", domain, fixed = TRUE), "$"), toupper(current_domain))) {
      current_domain
    } else {
      resolved
    }
  }
  # An operation that names no domain works on the dataset being CHECKED, which
  # by this point has had the rule's Match Datasets joins applied - the
  # reference runs its operations against the same merged evaluation_dataset.
  # Re-fetching the raw dataset from the study instead threw the join away, so
  # an operation keying on a joined column (USDM's `parent_rel.Code`) could not
  # see it.
  #
  # Dataset keys are upper-cased by every reader here, and an SDTM rule names
  # its domain that way already ("DM"), so the lookup below is a no-op for
  # them. USDM rules name entities in mixed case ("StudyIdentifier"), which
  # found nothing and left the binding unresolved.
  #
  # A domain split across files (LB1, LB2) is read whole, and a domain the
  # study does not have is refused: answered with nothing, the rule reported
  # every row as passing (CORE-000039 with no TV), where the reference skips
  # it as "operation domain not found".
  ds <- domain_dataset(study, domain)
  # One of CORE 1.0's own reference tables, bundled from its engine
  # (data-raw/core1_reference.R): read as the dataset the rule names.
  if (is.null(ds) && !is.null(op_domain) && tolower(op_domain) %in% names(.coreval_env$core1_reference)) {
    ds <- list(data = data.table::copy(.coreval_env$core1_reference[[tolower(op_domain)]]), meta = NULL)
  }
  if (is.null(ds) && !is.null(op_domain) && !is.null(study$datasets) &&
      !identical(toupper(domain), toupper(current_domain))) {
    # CORE 1.0's distinct answers a missing domain with an empty set
    # (sql_operations/distinct.py, `_empty_result_set_query()`), and its
    # rules are written for that: CORE-000235 asks for POOLDEF's POOLIDs only
    # in a branch it takes when the study has no POOLDEF.
    #
    # That is for a study dataset. CORE 1.0 also ships reference tables of its
    # own that a rule can name as a domain (enums/static_tables.py). The FDA
    # guides list and standards catalog are bundled (above); the rest, the
    # external dictionaries and its own Library tables, are not, and
    # answering one with an empty set would report every row against it.
    # Refused instead.
    if (tolower(domain) %in% names(core1_static_table_names)) {
      stop("needs ", core1_static_table_names[[tolower(domain)]], ", a reference table CORE 1.0's engine ",
           "ships and coreval does not bundle", call. = FALSE)
    }
    # The empty set has no type there, and PostgreSQL cannot test a number
    # for membership of it, so a numeric target stops the rule (see
    # membership_check()). Marked, so that can be told apart.
    if (engine_is_core1() && identical(op$operator, "distinct")) {
      return(scalar_binding(structure(character(0), core1_absent = toupper(domain))))
    }
    stop("operation needs ", toupper(domain), ", which is not in this study", call. = FALSE)
  }
  dt <- if (!is.null(ds)) ds$data else NULL
  # The dataset being checked as it is in the study, before any rule reshaped
  # it. A Variable Metadata rule checks a table of variables with no DOMAIN
  # column, so "--" templates resolved against that table came out as
  # "LB1DTC" for a split LB1 instead of "LBDTC".
  own <- study$datasets[[current_domain]]
  if (is.null(own)) own <- current_dataset
  # Only when the raw dataset cannot answer. Handing every operation the joined
  # dataset instead was tried and is wrong: it turned five passing rules
  # (CORE-000219, -000272, -000573, -000575, -000852) into failures and skips,
  # because a one-to-many Match Datasets join repeats left rows and so changes
  # every count and aggregate computed over them. The fallback widens only the
  # case the raw data genuinely does not cover, which is an operation keying on
  # a column the join produced.
  if (is.null(op_domain) && !is.null(current_dataset)) {
    wanted <- operation_columns_used(op)
    joined <- current_dataset$data
    if (length(wanted) > 0 && !all(wanted %in% names(dt)) && all(wanted %in% names(joined))) {
      dt <- joined
    }
  }

  # "--" in a grouping or filter column means the checked dataset's own
  # prefix, as CDISC's engine reads it (_replace_variable_wildcard with the
  # rule's domain). Left as written, "--TESTCD" matched no column and was
  # dropped from CORE-001034's grouping without a word.
  wildcard <- dataset_wildcard(own, current_domain)
  if (length(op$group) > 0) {
    op$group <- resolve_var_name(op$group, wildcard)
    keep <- !group_from_set | op$group %in% names(dt)
    op$group <- unique(op$group[keep])
  }
  if (!is.null(op$filter) && length(names(op$filter)) > 0) {
    names(op$filter) <- resolve_var_name(names(op$filter), wildcard)
  }

  # Refused, not answered with NULL. An unrecognised type used to leave the
  # binding missing, which resolve_condition_value() then treated as literal
  # text - the silent-failure shape this package keeps finding. Raising lets
  # check_study() record a skip with a reason.
  if (!(op$operator %in% implemented_operation_types)) {
    stop("unimplemented Operations type: ", op$operator, call. = FALSE)
  }
  binding <- switch(op$operator,
    distinct = {
      if (is.null(dt)) {
        return(NULL)
      }
      assert_operation_columns(dt, op$name, "collects the values of")
      filtered <- apply_operation_filter(dt, op$filter)
      # `value_is_reference` makes each value a COLUMN NAME to be looked up
      # in the domain that row points at, rather than a value in its own
      # right. The reference's Distinct keeps only those names that really
      # are columns of the referenced dataset (`_check_column_exists_in_dataset`),
      # dropping the rest - so the resulting set is "the IDVARs that name a
      # real variable of their RDOMAIN", which is exactly what lets
      # `IDVAR is_not_contained_by $rdomain_variables` flag a typo like
      # LBSEK while leaving a valid LBSEQ alone.
      if (isTRUE(op$value_is_reference)) {
        ref_col <- op$referenced_domain_variable %||% "RDOMAIN"
        if (!(ref_col %in% names(filtered))) {
          return(NULL)
        }
        # Decided once per distinct (domain, name) pair, which keeps the
        # first-seen order the row-by-row version produced.
        pairs <- unique(data.table::data.table(
          dom = toupper(as.character(filtered[[ref_col]])),
          name = as.character(filtered[[op$name]])
        ))
        names_seen <- vapply(seq_len(nrow(pairs)), function(i) {
          referenced <- study$datasets[[pairs$dom[i]]]
          candidate <- pairs$name[i]
          if (is.null(referenced) || is.na(candidate) || !(candidate %in% names(referenced$data))) {
            NA_character_
          } else {
            candidate
          }
        }, character(1))
        return(scalar_binding(distinct_values(names_seen)))
      }
      if (is.null(op$group)) {
        scalar_binding(distinct_values(filtered[[op$name]]))
      } else {
        agg <- compute_group_agg(filtered, op$group, op$name, distinct_values,
                                 set_valued = TRUE)
        if (is.null(agg)) NULL else grouped_binding(op$group, agg, ".value")
      }
    },
    # Every XHTML error in one narrative-content column, per row. See op_xhtml.R.
    get_xhtml_errors = xhtml_errors_binding(op, dt),
    record_count = {
      if (is.null(dt)) {
        return(NULL)
      }
      filtered <- apply_operation_filter(dt, op$filter)
      if (is.null(op$group)) {
        scalar_binding(nrow(filtered))
      } else {
        group_cols <- op$group
        assert_operation_columns(dt, group_cols, "groups by")
        # An Operations `regex` means "group on this much of the value" -
        # see apply_grouping_regex(). It has to be applied to BOTH sides,
        # and to the data the binding is later resolved against, or the
        # join back onto each row finds no matching group.
        dt <- apply_grouping_regex(dt, group_cols, op$regex)
        filtered <- apply_grouping_regex(filtered, group_cols, op$regex)
        # A filter can leave a group with zero matching rows - it must
        # still resolve to 0, not "no binding for this group." Build the
        # group set from the FULL (unfiltered) data, then left-join the
        # filtered counts onto it.
        all_groups <- unique(dt[, group_cols, with = FALSE])
        filtered_counts <- filtered[, list(.value = .N), by = group_cols]
        agg <- merge(all_groups, filtered_counts, by = group_cols, all.x = TRUE)
        agg$.value[is.na(agg$.value)] <- 0
        b <- grouped_binding(group_cols, agg, ".value", regex = op$regex)
        # A row whose group is not in the counted dataset at all - a DM
        # subject with no DS record - counts 0 in CORE 1.0
        # (numeric_operation.py, `COALESCE({value}, 0)`), and CORE-000679
        # asks for exactly that subject. CDISC's engine leaves it missing.
        if (engine_is_core1()) {
          b$fill <- 0
        }
        b
      }
    },
    max_date = date_extreme_binding(dt, op, want_max = TRUE),
    min_date = date_extreme_binding(dt, op, want_max = FALSE),
    max = extreme_binding(dt, op, want_max = TRUE, bindings = bindings),
    min = extreme_binding(dt, op, want_max = FALSE, bindings = bindings),
    minus = {
      # Set difference: the rule's `name` binding less its `subtract` binding.
      # CDISC added it so a finding can name WHICH variables are missing
      # rather than only that some are: CORE-000334 and CORE-000355 report
      # `$missing_expected_variables` and `$missing_required_variables`.
      #
      # Ported from the reference's minus.py. An unresolvable `name` gives the
      # empty set, and an unresolvable `subtract` leaves `name` untouched,
      # which is what the reference does when either column is absent.
      left <- resolve_operation_reference(op$name, bindings, dt)
      if (is.null(left)) {
        return(scalar_binding(character(0)))
      }
      right <- resolve_operation_reference(op$subtract, bindings, dt)
      if (is.null(right)) {
        return(scalar_binding(left))
      }
      if (engine_is_core1()) {
        # CORE 1.0's minus.py has one mode: the values of `name` not in
        # `subtract`, once each, in `name`'s order, upper-cased first when
        # case_sensitive is false. Order-sensitive subtraction against
        # CORE-000737's 41 codes left codes the dataset has as "missing".
        if (isFALSE(op$case_sensitive)) {
          left <- toupper(left)
          right <- toupper(right)
        }
        return(scalar_binding(unique(left[!is.na(left) & !left %in% right[!is.na(right)]])))
      }
      scalar_binding(set_difference(left, right, isTRUE(op$order_insensitive)))
    },
    # CORE 1.0's variable_length_operations.py: per variable name, over every
    # dataset of the study, the longest value (max_variable_value_length) or
    # the largest or smallest declared length (global_max/min_variable_length).
    max_variable_value_length = length_aggregate(study, "variable_max_value_length", max),
    global_max_variable_length = length_aggregate(study, "variable_length", max),
    global_min_variable_length = length_aggregate(study, "variable_length", min),
    # CORE 1.0's define_extended_terms_in_ct.py asks whether a term the define
    # adds to an extensible codelist is already one of the codelist's terms,
    # a SYNONYM of one, or part of one. The bundled terminology leaves the
    # synonyms out, so the check would quietly miss that case. Refused.
    define_extended_terms_in_ct = {
      if (is.null(study$define)) {
        stop("needs define.xml, which declares the extended terms: ", define_absent_reason(study),
             call. = FALSE)
      }
      pkg <- study$ct_package
      if (is.null(pkg) || !length(pkg) || is.na(pkg[[1]]) || !nzchar(pkg[[1]])) {
        stop("needs controlled terminology, and this study does not say ",
             "which version it follows", call. = FALSE)
      }
      if (!pkg[[1]] %in% ct_package_names()) {
        stop("no bundled controlled terminology package named '", pkg[[1]], "'", call. = FALSE)
      }
      extended <- study$define$extended_terms %||%
        data.frame(name = character(0), codelist = character(0), value = character(0))
      pkgs <- intersect(study_ct_packages(study), ct_package_names())
      scalar_binding(if (length(pkgs) == 1) {
        define_extended_terms_in_ct(extended, pkgs, !isFALSE(op$case_sensitive))
      } else {
        unique(unlist(lapply(pkgs, function(p) {
          define_extended_terms_in_ct(extended, p, !isFALSE(op$case_sensitive))
        }), use.names = FALSE))
      })
    },
    # CORE 1.0's define_exdict_version_operation.py: the version of an
    # external dictionary the define cites (the first codelist naming it).
    # None cited stops the rule, as it does there.
    get_define_external_dictionary_version = {
      ext <- study$define$external_dictionaries
      want <- tolower(op$external_dictionary_type %||% "")
      hit <- if (is.null(ext)) character(0) else ext$version[tolower(ext$dictionary) == want & !is.na(ext$version)]
      if (!length(hit)) {
        stop("the define cites no version of ", op$external_dictionary_type %||% "the dictionary",
             call. = FALSE)
      }
      scalar_binding(hit[[1]])
    },
    # The version of a dictionary the user supplied. None can be supplied yet.
    get_external_dictionary_version = stop(
      "needs the ", op$external_dictionary_type %||% "external", " dictionary, which is not supplied: ",
      "coreval does not read external dictionaries yet", call. = FALSE
    ),
    # CORE 1.0's label_referenced_variable_metadata.py: for each row, the
    # given attribute (role, or name) of every variable in the study's
    # Implementation Guide whose label is that row's value of `name`.
    # CORE-002122 reads FATEST as a variable label and asks whether it names a
    # qualifier that should have been its own variable.
    label_referenced_variable_metadata = {
      rows <- library_rows(.coreval_env$library_variables, study)
      if (nrow(rows) == 0) {
        stop("no bundled Implementation Guide for ", study$standard$product %||% "SDTMIG", call. = FALSE)
      }
      attribute <- op$attribute_name %||% "role"
      field <- switch(attribute, name = "variable", attribute)
      if (!field %in% names(rows)) {
        stop("label_referenced_variable_metadata has no attribute ", attribute, call. = FALSE)
      }
      column <- current_dataset$data[[op$name]]
      if (is.null(column)) {
        stop("label_referenced_variable_metadata reads ", op$name, ", which this dataset does not have",
             call. = FALSE)
      }
      by_label <- split(as.character(rows[[field]]), rows$label)
      per_row_binding(lapply(as.character(column), function(lbl) {
        if (is.na(lbl)) character(0) else unique(by_label[[lbl]] %||% character(0))
      }))
    },
    # CORE 1.0's get_countries.py: one attribute (country_name, alpha_2 or
    # alpha_3) of every country in a list. "GENC" and "ISO 3166" name a list;
    # anything else, "ISO 3166-1" included, gets ISO 3166 plus the GENC
    # entries whose names ISO lacks, as it does there. The lists are bundled
    # from that file (data-raw/core1_reference.R).
    get_countries = {
      ref <- .coreval_env$core1_reference
      attribute <- op$attribute_name %||% "country_name"
      if (!attribute %in% names(ref$countries_iso3166)) {
        stop("get_countries has no attribute ", attribute, call. = FALSE)
      }
      list_name <- op[["codelist", exact = TRUE]] %||% ""
      rows <- switch(
        list_name,
        "GENC" = ref$countries_genc,
        "ISO 3166" = ref$countries_iso3166,
        rbind(ref$countries_iso3166,
              ref$countries_genc[!ref$countries_genc$country_name %in% ref$countries_iso3166$country_name, ])
      )
      scalar_binding(unique(rows[[attribute]]))
    },
    # CORE 1.0's standard_domains.py: the domains the study's Implementation
    # Guide defines, optionally only those of one class (CORE-002056 asks for
    # the Trial Design ones and subtracts those the study has).
    standard_domains = {
      rows <- library_rows(.coreval_env$library_variables, study)
      if (nrow(rows) == 0) {
        stop("no bundled Implementation Guide for ", study$standard$product %||% "SDTMIG", call. = FALSE)
      }
      doms <- unique(rows$domain)
      if (!is.null(op$domain_class)) {
        cls <- vapply(doms, domain_class, character(1))
        doms <- doms[!is.na(cls) & toupper(cls) == toupper(op$domain_class)]
      }
      scalar_binding(doms)
    },
    # CORE 1.0's define_variable_metadata.py: one attribute of one variable
    # as this dataset's define declares it. A boolean comes as Python writes
    # it, "True" or "False", which is what CORE-002001 compares with. A
    # variable the define does not have stops the rule, as it does there.
    define_variable_metadata = {
      dv <- study$define$variables
      if (is.null(dv) || nrow(dv) == 0) {
        stop("needs define.xml variable metadata, and this study has none", call. = FALSE)
      }
      target <- resolve_var_name(op$name, dataset_wildcard(current_dataset, current_domain))
      own <- toupper(dv$define_dataset_name) %in%
        toupper(c(current_domain, dataset_unsplit_name(current_dataset, current_domain)))
      hit <- dv[own & dv$define_variable_name == target, ]
      if (nrow(hit) == 0 || !op$attribute_name %in% names(hit)) {
        stop("the define has no ", op$attribute_name, " for ", target, call. = FALSE)
      }
      v <- hit[[op$attribute_name]][[1]]
      scalar_binding(if (is.logical(v)) if (isTRUE(v)) "True" else "False" else as.character(v))
    },
    # CORE 1.0's intersect.py: the values of `name` also present in
    # `subtract`, once each, in `name`'s order. Upper-cased first when
    # case_sensitive is false (its default is true). CORE-000852 uses it to
    # keep only the Library's variables that the dataset has.
    intersect = {
      left <- resolve_operation_reference(op$name, bindings, dt)
      right <- resolve_operation_reference(op$subtract, bindings, dt)
      if (is.null(left) || is.null(right)) {
        return(NULL)
      }
      left <- as.character(left)
      right <- as.character(right)
      if (isFALSE(op$case_sensitive)) {
        left <- toupper(left)
        right <- toupper(right)
      }
      scalar_binding(unique(left[!is.na(left) & left %in% right[!is.na(right)]]))
    },
    # CORE 1.0's referenced_domain_variable_names.py: for each row, the
    # variable names of the study's dataset whose domain is the value of the
    # `name` column on that row (RDOMAIN in CORE-000712). The first dataset
    # of a domain answers for it, and a domain the study lacks gives an empty
    # set, as do rows when the column itself is absent. Domains are derived
    # from dataset names, as 1.0 does.
    #
    # CDISC's engine (referenced_domain_variable_names.py) takes a dataset's
    # domain from its DOMAIN column and joins the variables of every dataset
    # of that domain, so a split domain answers with all of them.
    referenced_domain_variable_names = {
      column <- current_dataset$data[[op$name]]
      n <- nrow(current_dataset$data)
      core1 <- engine_is_core1()
      domains <- if (core1) {
        core1_derive_domain(names(study$datasets))
      } else {
        vapply(study$datasets, function(d) {
          x <- d$data[["DOMAIN"]]
          if (is.null(x) || length(x) == 0) "" else toupper(trimws(as.character(x[[1]])))
        }, character(1), USE.NAMES = FALSE)
      }
      if (!core1) column <- toupper(trimws(as.character(column)))
      by_domain <- list()
      for (i in seq_along(domains)) {
        # Every file of a split domain: 1.0 reads the domain's merged table, so
        # a column only LB2 has is LB's (CORE-000712 reported it as unknown).
        if (nzchar(domains[i])) {
          vars <- toupper(names(study$datasets[[i]]$data))
          by_domain[[domains[i]]] <- unique(c(by_domain[[domains[i]]], vars[!startsWith(vars, ".")]))
        }
      }
      per_row_binding(lapply(seq_len(n), function(i) {
        key <- if (is.null(column)) NA_character_ else as.character(column[[i]])
        if (is.na(key) || is.null(by_domain[[key]])) character(0) else by_domain[[key]]
      }))
    },
    get_column_order_from_dataset = if (is.null(dt)) NULL else scalar_binding(names(dt)),
    # The standard's expected variable order - see standard_variable_order(),
    # which merges the IG's per-domain list into the Model's skeleton
    # positionally rather than reading either alone.
    get_column_order_from_library = {
      # The dataset itself, not the variable table built from it: that has no
      # DOMAIN column, so a custom domain had no class and no order, and
      # CORE-000852 reported every custom dataset as out of order.
      order_names <- standard_variable_order(study, current_domain, own)
      # No order at all is no answer, and NULL reported the dataset against an
      # empty list.
      if (length(order_names) == 0) {
        stop("needs the SDTM Model class of ", current_domain, ", which its variables do not tell",
             call. = FALSE)
      }
      scalar_binding(order_names)
    },
    # The SDTM MODEL's variables for this domain's class, filtered by a
    # metadata key (e.g. role == "Timing"). Distinct from
    # get_column_order_from_library, which reads the Implementation Guide's
    # per-domain list rather than the abstract Model's per-class one.
    # Which CT package versions CDISC actually published, as the ISO dates
    # a study's own TSVCDVER would cite. Only the DATES are bundled, not the
    # terminology itself (see data-raw/ct_packages.R) - which is all this
    # operation needs, and is why the operations that need the terms
    # themselves stay unimplemented.
    # Membership of a CDISC Controlled Terminology codelist. `level` picks
    # the codelist itself or its terms; `returntype` picks submission values
    # or C-codes. The rules use the result as a set, with
    # `is_contained_by`/`is_not_contained_by`.
    # One column split on a delimiter, giving each row a LIST of parts rather
    # than one value - PPSPEC records several specimens as "LIVER;KIDNEY", and
    # the rule asks whether every part is a legal term. The reference is
    # `self.evaluation_dataset[target].str.split(delimiter)`.
    split_by = {
      target <- resolve_var_name(op$name %||% "", dataset_wildcard(current_dataset, current_domain))
      if (is.null(op$delimiter) || !nzchar(op$delimiter)) {
        stop("split_by needs a delimiter", call. = FALSE)
      }
      if (is.null(dt) || !(target %in% names(dt))) {
        NULL
      } else {
        per_row_binding(strsplit(as.character(dt[[target]]), op$delimiter, fixed = TRUE))
      }
    },
    # Two shapes. `codelists` asks for a whole codelist's terms, once for the
    # dataset; `term_code`/`term_value` asks one question per row, against the
    # terminology version that row cites.
    codelist_terms = if (!is.null(op$term_code) || !is.null(op$term_value) ||
                         !is.null(op$term_pref_term)) {
      ct_terms_per_row(op, study, dt, bindings)
    } else {
      scalar_binding(ct_terms_for(op, study))
    },
    # Every value of one attribute across a whole CT package - "every term
    # C-code CDISC published in this version" - for the rows that cite a
    # bundled package. Refused rather than answered with an empty set when the
    # data cites none, or when rows cite DIFFERENT versions: an empty set makes
    # `is_not_contained_by` true for every row, and picking one of several
    # versions would judge the rest against terminology they did not name.
    get_codelist_attributes = {
      # Two modes, as the reference has (get_codelist_attributes.py). Row
      # specific when `version` names a column, so each row answers from the
      # package it cites. Static otherwise, answering from the version the
      # study declares, which is how CORE-000929 now asks for the DOMAIN
      # codelist's term codes.
      per_row <- NULL
      row_specific <- !is.null(op$version) &&
        isTRUE(as.character(op$version)[[1]] %in% names(current_dataset$data))
      if (row_specific) {
        pkgs <- ct_packages_per_row(
          current_dataset$data, op$name %||% "", as.character(op$version)[[1]],
          study$standard$product
        )
        # CORE 1.0 answers a row whose version is blank, or names a package it
        # does not hold, from the study's own terminology (the CASE in
        # sql_operations/get_codelist_attributes.py `_version_clause`). CDISC's
        # engine has no such fallback.
        fallback <- study$ct_package
        if (engine_is_core1() && length(fallback) == 1 && !is.na(fallback) &&
            fallback %in% ct_package_names()) {
          pkgs[!pkgs %in% ct_package_names()] <- fallback
        }
        bundled <- unique(pkgs[nzchar(pkgs) & pkgs %in% ct_package_names()])
        if (length(bundled) == 0) {
          stop(
            "no row names a bundled controlled terminology package in ",
            op$name %||% "?", "/", op$version %||% "?",
            call. = FALSE
          )
        }
        # Rows citing different versions answer each from its own, as the
        # reference does row by row (CORE-001080 on a TS naming several). A row
        # citing a package it does not hold (UNII, ISO 8601) gets nothing there
        # either, and the rule's own condition leaves such rows out.
        if (length(bundled) > 1) {
          sets <- lapply(stats::setNames(nm = bundled), function(p) {
            ct_package_attribute(p, op$ct_attribute %||% "Term CCODE", op$ct_conditions)
          })
          per_row <- per_row_binding(lapply(pkgs, function(p) if (p %in% bundled) sets[[p]] else character(0)))
        }
      } else {
        bundled <- study$ct_package
        if (is.null(bundled) || !length(bundled) || !nzchar(bundled[[1]])) {
          stop("needs controlled terminology, and this study does not say ",
               "which version it follows", call. = FALSE)
        }
        if (!bundled %in% ct_package_names()) {
          stop("no bundled controlled terminology package named '", bundled, "'",
               call. = FALSE)
        }
        bundled <- intersect(study_ct_packages(study), ct_package_names())
      }
      per_row %||% scalar_binding(if (length(bundled) == 1) {
        ct_package_attribute(bundled, op$ct_attribute %||% "Term CCODE", op$ct_conditions)
      } else {
        unique(unlist(lapply(bundled, function(p) {
          ct_package_attribute(p, op$ct_attribute %||% "Term CCODE", op$ct_conditions)
        }), use.names = FALSE))
      })
    },
    # A lookup table written into the rule itself. Each entry is a record of
    # key columns plus `output`; the row's output is the one whose keys match.
    # An entry with no keys at all is the reference's direct-assignment branch
    # (`if not merge_columns and len(map) == 1`), which every bundled use of
    # this type takes: `map: [{output: C66797}]` binds that constant.
    map = {
      entries <- op$map
      if (is.null(entries) || length(entries) == 0) {
        stop("map operation declares no entries", call. = FALSE)
      }
      key_names <- setdiff(unique(unlist(lapply(entries, names))), "output")
      if (length(key_names) == 0) {
        if (length(entries) != 1L) {
          stop("map operation has several entries but no keys to choose between them",
               call. = FALSE)
        }
        scalar_binding(as.character(entries[[1]]$output))
      } else {
        if (is.null(dt)) {
          return(NULL)
        }
        missing_keys <- setdiff(key_names, names(dt))
        if (length(missing_keys) > 0) {
          stop("map operation keys on column(s) the dataset does not have: ",
               paste(missing_keys, collapse = ", "), call. = FALSE)
        }
        lookup <- data.table::rbindlist(lapply(entries, function(e) {
          as.list(vapply(c(key_names, "output"), function(k) {
            v <- e[[k]]
            if (is.null(v)) NA_character_ else as.character(v)[[1]]
          }, character(1)))
        }), fill = TRUE)
        keys <- do.call(paste, c(lapply(key_names, function(k) as.character(dt[[k]])), sep = "\r"))
        lookup_keys <- do.call(paste, c(lapply(key_names, function(k) lookup[[k]]), sep = "\r"))
        per_row_binding(lookup$output[match(keys, lookup_keys)])
      }
    },
    # Whether the codelist a row cites is extensible in the CT version that
    # same row cites. Both vary by row, so this is per-row rather than scalar:
    # `version` names a column holding the CT release date and `codelist_code`
    # is usually an earlier binding rather than a column.
    codelist_extensible = {
      if (is.null(dt)) {
        return(NULL)
      }
      version_col <- op$version %||% op$ct_version %||% ""
      if (!(version_col %in% names(dt))) {
        stop("codelist_extensible needs a column of CT versions; '",
             version_col, "' is not one", call. = FALSE)
      }
      codes <- resolve_operation_reference(op$codelist_code, bindings, dt)
      if (is.null(codes)) {
        stop("codelist_extensible cannot resolve its codelist code: ",
             as.character(op$codelist_code %||% "?"), call. = FALSE)
      }
      family <- ct_family_for(op$ct_package_type)
      versions <- trimws(as.character(dt[[version_col]]))
      packages <- ifelse(is.na(versions) | !nzchar(versions), NA_character_,
                         paste0(family, "-", versions))
      tbl <- ct_codelists()
      if (is.null(tbl)) {
        stop("the bundled controlled terminology is not installed", call. = FALSE)
      }
      key <- paste(packages, codes, sep = "\r")
      ref <- paste(tbl$package, tbl$codelist_code, sep = "\r")
      # NA, not FALSE, where the pair is unknown. "This codelist is not
      # extensible" and "we have never heard of this codelist in that release"
      # are different answers, and collapsing them would let a rule report a
      # violation about terminology it could not look up.
      #
      # LOGICAL, not the string the bundled table stores. The rules that read
      # this binding compare it against YAML `true`, which arrives as R's TRUE
      # and which R coerces to the string "TRUE" when the other side is
      # character - so "True" == TRUE was FALSE on every row, that arm of the
      # rule never fired, and rules like CORE-000924 reported every record in
      # the dataset. The reference has a real bool here: the extensible flag
      # comes straight out of the cache as one, and only coreval's CSV build
      # step ever made it text. `== "True"` keeps NA as NA.
      per_row_binding(tbl$extensible[match(key, ref)] == "True")
    },
    valid_codelist_dates = {
      tbl <- .coreval_env$ct_packages
      types <- toupper(op$ct_package_types %||% op$ct_package_type %||% character(0))
      if (length(types) > 0) {
        tbl <- tbl[tbl$package_type %in% types, ]
      }
      if (nrow(tbl) == 0) NULL else scalar_binding(sort(unique(tbl$package_date)))
    },
    # The variables of THIS dataset that carry a given metadata role,
    # taken from the standard rather than guessed from names. The reference
    # derives the standard's list then intersects it with the dataset's
    # actual columns; only that intersection is observable here, so the
    # IG/Model ordering problem that blocks get_column_order_from_library
    # doesn't arise - CORE-001034 uses the result as GROUPING columns,
    # which is set-based.
    get_dataset_filtered_variables = {
      standard_rows <- rbind(
        library_variables_for(study, current_domain)[, c("variable", "role", "type"), drop = FALSE],
        model_variables_for(current_domain, own)[, c("variable", "role", "type"), drop = FALSE]
      )
      standard_rows <- filter_metadata_rows(standard_rows, op)
      wanted <- resolve_var_name(
        unique(standard_rows$variable), dataset_wildcard(own, current_domain)
      )
      present <- intersect(wanted, names(current_dataset$data))
      if (length(present) == 0) NULL else scalar_binding(present)
    },
    # For a SUPP dataset, the MODEL variables of the parent domain each row
    # points at via RDOMAIN - which can differ row by row, since one SUPP
    # dataset may carry qualifiers for several parents. Used to check that a
    # supplemental qualifier's QNAM doesn't collide with a real variable
    # name of its parent domain.
    # The parent's class comes from the parent alone. Asked with the SUPP
    # dataset, whose `$unsplit` answers for any key, every parent was looked
    # up as RELATIONSHIP and lost its own variables, so in a study check
    # CORE-000783 could never report a QNAM of AESEV.
    get_parent_model_column_order = if (engine_is_core1()) {
      # 1.0 names the parent from the file (derive_rdomain(): SUPPAE is AE's),
      # once for the dataset.
      key <- toupper(current_domain)
      parent <- if (startsWith(key, "SUPP")) substring(key, 5L) else if (startsWith(key, "SQ")) substring(key, 3L) else ""
      if (!nzchar(parent)) NULL else scalar_binding(model_variables_for(unname(core1_derive_domain(parent)))$variable)
    } else {
      rdomain <- current_dataset$data[["RDOMAIN"]]
      if (is.null(rdomain)) {
        NULL
      } else {
        by_parent <- lapply(
          stats::setNames(nm = unique(toupper(rdomain))),
          function(p) model_variables_for(p)$variable
        )
        per_row_binding(unname(by_parent[toupper(rdomain)]))
      }
    },
    get_model_filtered_variables = {
      rows <- filter_metadata_rows(model_variables_for(current_domain, own), op)
      if (nrow(rows) == 0) NULL else scalar_binding(rows$variable)
    },
    variable_exists = if (is.null(dt)) scalar_binding(FALSE) else scalar_binding(resolve_var_name(op$name, dataset_wildcard(ds, domain)) %in% names(dt)),
    variable_count = {
      target <- op$name
      count <- sum(vapply(names(study$datasets), function(dn) {
        resolve_var_name(target, dataset_wildcard(study$datasets[[dn]], dn)) %in% names(study$datasets[[dn]]$data)
      }, logical(1)))
      scalar_binding(count)
    },
    # The DOMAIN VALUES a study actually contains, not its dataset NAMES.
    # The reference (operations/study_domains.py) is
    # `list({(dataset.domain or "") for dataset in get_datasets()})`, where
    # SDTMDatasetMetadata.domain is `(first_record or {}).get("DOMAIN", None)`
    # - the DOMAIN column of each dataset's FIRST RECORD, and `""` when the
    # dataset has no DOMAIN column at all (every SUPP--/SQ-- dataset, and any
    # file whose header is unreadable).
    #
    # The distinction decides CORE-000457 ("SUPP--.RDOMAIN must name a dataset
    # present in the study"): its positive fixture ships an `ec.csv` with a
    # blank header row, so the reference sees no EC domain and flags
    # SUPPEC.RDOMAIN="EC", while a name-based set contains "EC" and reports
    # nothing. The empty string is deliberately kept in the set, so a
    # domainless dataset makes an RDOMAIN of "" compare as present.
    #
    # CORE 1.0 instead derives the domain from the dataset's NAME
    # (SdtmStandardsContext.derive_domain), so SUPPDM is "SUPPDM" there.
    # CORE-000844 in 1.0 asks whether $study_domains contains "SUPPDM".
    study_domains = if (engine_is_core1()) {
      scalar_binding(sort(unique(core1_derive_domain(names(study$datasets)))))
    } else scalar_binding(sort(unique(vapply(
      study$datasets,
      function(d) {
        dom <- d$data[["DOMAIN"]]
        if (is.null(dom) || length(dom) == 0) {
          return("")
        }
        first <- trimws(as.character(dom[1]))
        if (is.na(first)) "" else first
      },
      character(1)
    )))),
    # Matches the reference engine's own derivation (csv_metadata_reader.py:
    # dataset_name = Filename.upper() when there's no separate "Dataset
    # Name" column) - confirmed directly against CORE-000539/CORE-000540's
    # real fixtures, whose own reported $list_dataset_names values are
    # UPPERCASE (e.g. "['QS1', 'QSAE']", "['FA', 'FA1', 'FACM']"). An
    # earlier version used tolower() here - an unverified assumption that
    # silently broke every use of this binding downstream (e.g.
    # prefix_is_not_contained_by comparing an uppercase dataset_name
    # against a lowercase list never matches).
    dataset_names = scalar_binding(sort(toupper(names(study$datasets)))),
    domain_is_custom = scalar_binding({
      code <- domain_code_of(study, current_domain)
      # CDISC's engine, since its 1.0.0, asks about the domain an AP dataset is
      # associated with, and about SUPPQUAL for a SUPP dataset.
      if (!engine_is_core1()) {
        code <- if (grepl("^(SUPP|SQ)", toupper(current_domain))) {
          "SUPPQUAL"
        } else if (grepl("^AP.{2,}", toupper(current_domain))) {
          substring(toupper(current_domain), 3)
        } else {
          code
        }
      }
      !(code %in% ig_domains(study))
    }),
    domain_label = scalar_binding(standard_domain_label(study, current_domain, ds)),
    # A domain the guide does not define has no required or expected
    # variables: CDISC's engine reads a custom domain's from the Model class,
    # which carries no Core designation, and gets an empty list. A standard
    # with no bundled guide at all is refused: answered as empty, every
    # SENDIG-DART study passed these rules while its lookup was broken.
    required_variables = ,
    expected_variables = {
      if (nrow(library_rows(.coreval_env$library_variables, study)) == 0) {
        stop("no bundled Implementation Guide for ", study$standard$product %||% "SDTMIG",
             call. = FALSE)
      }
      core <- if (identical(op$operator, "required_variables")) "Req" else "Exp"
      scalar_binding(sdtmig_variables_for(study, domain, core) %||% character(0))
    },
    get_model_column_order = {
      cls <- dataset_class(own, current_domain)
      current_code <- domain_code_of(study, current_domain)
      # NULL here was no violation, so CORE-000550 and CORE-001079 ran on a
      # custom dataset of no known class and could find nothing.
      if (is.na(cls)) {
        stop("needs the SDTM Model class of ", current_domain, ", which its variables do not tell",
             call. = FALSE)
      } else {
        # Normalize "-" vs " " (e.g. model class "Special-Purpose" vs
        # sdtm_domain_classes.rds's "SPECIAL PURPOSE") before comparing.
        model_class <- normalize_class(.coreval_env$model_variables$class)
        allowed <- .coreval_env$model_variables$variable[model_class == normalize_class(cls)]
        # Findings About carries the Findings class's variables too, FATESTCD
        # and FAORRES among them (get_allowed_class_variables()).
        if (identical(normalize_class(cls), normalize_class("FINDINGS ABOUT"))) {
          allowed <- unique(c(allowed, .coreval_env$model_variables$variable[
            model_class == normalize_class("Findings")]))
        }
        # Some classes (Special-Purpose, Relationship, Trial Design, Study
        # Reference) have NO generic class-level variable list in the Model
        # at all - each domain in them (DM, RELREC, TA, TI, ...) defines its
        # own bespoke variables instead. Ask the Model for THAT domain's own
        # variables, which is where the reference engine reads them from too.
        # Returning NULL here instead (as this did until
        # sdtm_model_dataset_variables.rds existed) made the rule unresolvable
        # and silently found nothing on DM - CORE-000550's invalid ARMCDXX
        # went unreported.
        if (length(allowed) == 0) {
          dsv <- .coreval_env$model_dataset_variables
          # Every SUPP-- follows the Model's SUPPQUAL, as for the Library.
          model_code <- if (grepl("^(SUPP|SQ)..", current_code)) "SUPPQUAL" else current_code
          allowed <- dsv$variable[dsv$domain == model_code]
        }
        # An Associated Persons dataset carries its observation class's
        # variables PLUS the ones that make it an AP dataset in the first
        # place (APID, RSUBJID, SREL), which the Model keeps in a class of
        # their own. Without them APEG's own defining variables look
        # disallowed - coreval flagged all three and missed the one variable
        # (XEGBEATNO) that really is not in the Model.
        if (startsWith(current_code, "AP") && nchar(current_code) > 2 &&
          !startsWith(current_code, "APID")) {
          allowed <- c(allowed, .coreval_env$model_variables$variable[
            model_class == normalize_class("Associated Persons")
          ])
        }
        # Still nothing (a domain the Model does not describe at either
        # level): an empty `allowed` set would make "is_not_contained_by"
        # trivially flag every single variable as disallowed, and NULL read as
        # no violation. Neither is an answer, so the rule is skipped.
        if (length(allowed) == 0) {
          stop("the SDTM Model describes no variables for ", current_domain, call. = FALSE)
        } else {
          scalar_binding(resolve_var_name(allowed, dataset_wildcard(own, current_domain)))
        }
      }
    },
    # Confirmed against CORE-000538's real fixtures: extract_metadata's
    # "dataset_name" reports the domain code AS-IS (uppercase, e.g.
    # "SUPPAE"), unlike the plural dataset_names Operations type (used by
    # e.g. CORE-000539/540), which is separately confirmed lowercase.
    extract_metadata = switch(
      op$name %||% "",
      dataset_name = scalar_binding(current_domain),
      # The file's size in bytes (CORE-000765: larger than 5 GB). A dataset
      # that came from no file, a data frame in memory, has none, and is
      # refused rather than answered: NULL here read as "not larger".
      dataset_size = {
        size <- study$datasets[[current_domain]]$file_size
        if (is.null(size) || is.na(size)) {
          stop("needs the size of the dataset's file, and this dataset was not read from one",
               call. = FALSE)
        }
        scalar_binding(size)
      },
      NULL
    ),
    dy = compute_dy(op, study, current_dataset, current_domain),
    NULL
  )
  # A set is reported as the engines print one, `['ARMCD']`, even when it holds
  # one value; a single number or name is printed as it is. The binding cannot
  # tell the two apart by its value, so the operations that make sets say so.
  if (!is.null(binding) && op$operator %in% set_operations) {
    binding$set <- TRUE
  }
  apply_group_aliases(binding, op)
}

# The Operations whose result is a set of values. See compute_operation().
set_operations <- c(
  "distinct", "minus", "intersect", "standard_domains", "referenced_domain_variable_names",
  "get_column_order_from_dataset", "get_column_order_from_library", "codelist_terms",
  "get_dataset_filtered_variables", "get_parent_model_column_order",
  "get_model_filtered_variables", "study_domains", "dataset_names", "required_variables",
  "expected_variables", "get_model_column_order"
)

#' Compute all Operations bindings for a rule, keyed by operation id
#' @param rule A rule record.
#' @param study Full study object.
#' @param current_domain Domain code of the dataset being checked.
#' @param current_dataset The dataset being checked.
#' @return A named list of bindings (or `NULL` entries), keyed by `op$id`.
#' @noRd
compute_operation_bindings <- function(rule, study, current_domain, current_dataset) {
  bindings <- list()
  for (op in rule$operations) {
    # Operations are computed in declaration order because a later one may
    # REFER to an earlier one - CORE-001034 groups by "$TIMING_VARIABLES",
    # a set of column names produced by the operation above it.
    bindings[[op$id]] <- compute_operation(
      op, study, current_domain, current_dataset,
      bindings = bindings
    )
  }
  bindings
}

# Resolves a binding to a per-row value (length nrow(dataset)) for equality-
# style use, or leaves it as a set for %in%-style use - either way, the
# caller (resolve_condition_value / operators) decides how to use it; this
# just performs the grouped join when needed.
#' Resolve an Operations binding to a per-row value (or leave a scalar set as-is)
#' @param binding A binding from `compute_operation()`, or `NULL`.
#' @param dataset The dataset the binding is being applied to.
#' @return The scalar/set value, a per-row vector, or (for a grouped binding) the joined values.
#' @noRd
resolve_binding <- function(binding, dataset) {
  if (is.null(binding)) {
    return(NULL)
  }
  if (binding$kind == "scalar") {
    return(binding$value)
  }
  if (binding$kind == "per_row") {
    return(binding$value)
  }
  # grouped: join the aggregate table onto `dataset` by group_cols. When the
  # CURRENT dataset doesn't even have the join column (e.g. a grouped-by-
  # USUBJID binding computed from SV, applied to TV - a domain with no
  # USUBJID at all), this is unresolvable, not merely "NA for every row" -
  # returning NULL lets guarded_op()'s existing `is.null(ctx$value)` guard
  # make the whole condition NA (unresolvable), rather than a real value
  # vector of literal NAs. Confirmed necessary against CORE-000168: with a
  # literal-NA vector, is_not_contained_by's `target %in% c(NA, NA, ...)` is
  # FALSE for every real target value (NA never matches via `%in%`), so
  # `!FALSE` wrongly flagged every row of a domain the binding can't even
  # apply to, instead of leaving the condition unresolvable.
  group_cols <- binding$group_cols
  if (!all(group_cols %in% names(dataset$data))) {
    return(NULL)
  }
  # Separator must be unlikely to appear in real data - concatenating
  # multi-column keys with no separator at all collides across column
  # boundaries (e.g. ("1","23") and ("12","3") would both key to "123").
  key_of <- function(dt) do.call(paste, c(lapply(group_cols, function(c) dt[[c]]), sep = "\x1f"))
  row_keys <- key_of(apply_grouping_regex(
    dataset$data[, group_cols, with = FALSE], group_cols, binding$regex
  ))
  table_keys <- key_of(binding$table)
  idx <- match(row_keys, table_keys)
  values <- binding$table[[binding$value_col]]
  out <- values[idx]
  if (!is.null(binding$fill)) {
    out[is.na(idx)] <- binding$fill
  }
  out
}

#' The domains a study's Implementation Guide defines
#'
#' Both engines ask the study's own version: GF is standard in SDTMIG 3.4 and
#' custom in 3.2. CDISC's engine also accepts what the Model defines
#' (`is_custom_domain()`); 1.0 reads the guide alone. A product with no bundled
#' domains falls back on the table of every domain known.
#'
#' @param study The study.
#' @return A character vector.
#' @noRd
ig_domains <- function(study) {
  product <- tolower(study$standard$product %||% NA_character_)
  rows <- if (isTRUE(grepl("^(sdtmig|sendig)", product))) {
    library_rows(.coreval_env$library_variables, study)
  } else {
    .coreval_env$library_variables[0, ]
  }
  if (nrow(rows) == 0) {
    return(.coreval_env$domain_classes$domain)
  }
  doms <- unique(rows$domain)
  if (engine_is_core1()) doms else union(doms, .coreval_env$model_dataset_variables$domain)
}

#' The controlled terminology version a study declares in TS
#'
#' Studies record it themselves: the Trial Summary dataset carries `TSVCDREF`
#' (the terminology's publisher, "CDISC") and `TSVCDVER` (its version, an ISO
#' date). Reading it is better than asking the caller, because it is what the
#' study says about itself - the same principle as taking the standard and
#' version from the data rather than assuming SDTMIG.
#'
#' Rows whose `TSVCDREF` is not CDISC are ignored: they cite someone else's
#' terminology, which is not what the bundled packages are. Where the remaining
#' rows disagree - real TS datasets do, usually a stale row or two - the
#' version most rows agree on wins, and a tie takes the newest.
#'
#' @param study A study object.
#' @return A bundled package name, or `NULL` if TS says nothing usable.
#' @noRd
ct_package_from_ts <- function(study) {
  ts <- study$datasets[["TS"]]$data
  if (is.null(ts) || !all(c("TSVCDREF", "TSVCDVER") %in% names(ts))) {
    return(NULL)
  }
  ref <- toupper(trimws(as.character(ts$TSVCDREF)))
  ver <- trimws(as.character(ts$TSVCDVER))
  # "CDISC CT" is accepted by both engines (postgresql_data_service.py
  # CDISC_CT_REFERENCES; get_codelist_attributes.py), and by
  # ct_packages_per_row() below.
  keep <- !is.na(ver) & nzchar(ver) & !is.na(ref) & ref %in% c("CDISC", "CDISC CT")
  if (!any(keep)) {
    return(NULL)
  }
  counts <- sort(table(ver[keep]), decreasing = TRUE)
  top <- names(counts)[counts == counts[[1]]]
  version <- top[order(top, decreasing = TRUE)][1]

  # SEND studies cite SEND terminology, SDTM studies SDTM's, and the two
  # genuinely differ - SENDIG's LB codelist is not SDTMIG's.
  family <- ct_family(study$standard$product, tig_substandard(study))
  candidate <- paste0(family, "-", version)
  if (candidate %in% ct_package_names()) candidate else NULL
}

#' The CT package each row of a dataset cites, per `get_codelist_attributes`
#'
#' Trial Summary rows name their own terminology: a reference column (whose
#' value is "CDISC", "CDISC CT", or someone else entirely - ISO 8601, SNOMED,
#' UNII) and a version column. The reference builds a package name per row from
#' the two, prefixing CDISC's own with the standard family
#' (`get_codelist_attributes.py`).
#'
#' @param dt The dataset.
#' @param target Column naming the terminology's publisher.
#' @param version Column naming its version.
#' @param product The study's standard, e.g. `"SENDIG"`.
#' @return A character vector, `""` where the row cites nothing usable.
#' @noRd
#' The TIG sub-standard in force: the caller's, or the one the study declares
#' @param study A study object.
#' @return `"SDTM"`, `"SEND"`, `"ADAM"`, or `NULL`.
#' @noRd
tig_substandard <- function(study) {
  sub <- .coreval_env$substandard %||% study$standard$substandard
  if (is.null(sub) || length(sub) != 1 || is.na(sub) || !nzchar(sub)) NULL else toupper(sub)
}

#' The bundled Library standard for a TIG study, by its sub-standard
#' @param study A study object.
#' @return E.g. `"tig-send"`; `"tig-sdtm"` when no sub-standard is known.
#' @noRd
tig_library_standard <- function(study) {
  paste0("tig-", tolower(tig_substandard(study) %||% "SDTM"))
}

#' The terminology family a standard cites
#'
#' For TIG the engine takes the sub-standard's (get_codelist_attributes.py:
#' `if "tig" in std: std = substandard`), so a TIG-SEND study cites SEND
#' terminology.
#' @param product The standard, e.g. `"SENDIG"`.
#' @param substandard The TIG sub-standard, or `NULL`.
#' @return `"sdtmct"`, `"sendct"` or `"adamct"`.
#' @noRd
ct_family <- function(product, substandard = NULL) {
  std <- toupper(product %||% "")
  if (length(std) != 1 || is.na(std)) std <- ""
  if (identical(std, "TIG") && !is.null(substandard)) std <- toupper(substandard)
  if (grepl("ADAM", std, fixed = TRUE)) {
    "adamct"
  } else if (grepl("SEND", std, fixed = TRUE)) {
    "sendct"
  } else {
    "sdtmct"
  }
}

ct_packages_per_row <- function(dt, target, version, product) {
  n <- nrow(dt)
  if (!(target %in% names(dt)) || !(version %in% names(dt))) {
    return(rep("", n))
  }
  ref <- trimws(as.character(dt[[target]]))
  ver <- trimws(as.character(dt[[version]]))
  family <- ct_family(product, .coreval_env$substandard)
  out <- ifelse(
    is.na(ver) | !nzchar(ver), "",
    ifelse(!is.na(ref) & ref %in% c("CDISC", "CDISC CT"),
           paste0(family, "-", ver),
           paste0(ref, "-", ver))
  )
  out[is.na(out)] <- ""
  out
}

#' Every value of one attribute across a whole CT package
#'
#' `get_codelist_attributes` asks a package-wide question - "every term C-code
#' CDISC published in this version" - rather than about one codelist, so this
#' unions the attribute over all of the package's codelists. The attribute
#' names are the reference's own (`_extract_codes_by_attribute`).
#'
#' @param package A bundled CT package name.
#' @param attribute One of the `ct_attribute` values the reference accepts.
#' @return A character vector of values.
# The reference filters the codelists and terms a get_codelist_attributes
# operation draws from (`ct_conditions`, get_codelist_attributes.py). Each
# entry is one field and the value it must equal, and entries are alternatives.
# Only the codelist-level fields the bundled terminology carries are answered;
# anything else RAISES rather than being ignored, because quietly dropping a
# filter answers from the whole package, and `is_not_contained_by` against a
# wider set than the rule asked for reports nothing at all.
#' Keep the controlled terminology rows a rule's `ct_conditions` select
#' @param rows Rows of the bundled terminology for one package.
#' @param conditions The rule's `ct_conditions`, or `NULL`.
#' @param package The package name, for the error message.
#' @return The matching rows.
#' @noRd
apply_ct_conditions <- function(rows, conditions, package) {
  if (is.null(conditions) || !length(conditions)) {
    return(rows)
  }
  column_for <- c(
    "codelist code" = "codelist_code", "codelist ccode" = "codelist_code",
    "codelist_code" = "codelist_code", "codelist_ccode" = "codelist_code",
    "codelist value" = "codelist", "codelist_value" = "codelist",
    "extensible" = "extensible"
  )
  # CORE 1.0 ANDs every entry (get_codelist_attributes.py appends each to one
  # WHERE clause); CDISC's engine treats them as alternatives. CORE-002123
  # asks for codelists that are non-extensible AND SDTM's.
  core1 <- engine_is_core1()
  # TRUE to start ANDing, FALSE to start ORing.
  keep <- rep(core1, nrow(rows))
  for (condition in conditions) {
    this <- rep(TRUE, nrow(rows))
    for (field in names(condition)) {
      # 1.0's "Standard Type" is the package's family ("sdtm" in sdtmct-...).
      if (core1 && identical(tolower(field), "standard type")) {
        family <- sub("ct-.*$", "", rows$package)
        this <- this & tolower(family) %in% tolower(as.character(condition[[field]]))
        next
      }
      # Single brackets: `[[` on a name the vector does not carry raises
      # "subscript out of bounds", which would reach the user as the skip
      # reason in place of the sentence below.
      column <- column_for[tolower(field)]
      if (is.na(column)) {
        stop("a controlled terminology filter on '", field,
             "' is not supported by the bundled terminology", call. = FALSE)
      }
      want <- as.character(condition[[field]])
      have <- as.character(rows[[column]])
      # The bundled terminology writes Extensible as True/False; CORE 1.0's
      # rules ask for Yes/No (its CodelistReader writes those).
      if (identical(unname(column), "extensible")) {
        want <- ifelse(tolower(want) == "yes", "True", ifelse(tolower(want) == "no", "False", want))
      }
      this <- this & !is.na(have) & tolower(have) %in% tolower(want)
    }
    keep <- if (core1) keep & this else keep | this
  }
  # CORE 1.0 answers a filter nothing matches with an empty list: a 2014
  # package has no TS codelists from 2020, and CORE-002050 then has no terms
  # to compare with. CDISC's engine stops, and so does coreval for its rules.
  if (core1 && !any(keep)) {
    return(rows[0, ])
  }
  if (!any(keep)) {
    stop("no codelist in controlled terminology package '", package,
         "' matches the filter the rule asks for", call. = FALSE)
  }
  rows[keep, ]
}

#' @noRd
ct_package_attribute <- function(package, attribute, conditions = NULL) {
  tbl <- ct_codelists()
  if (is.null(tbl)) {
    stop("the bundled controlled terminology is not installed", call. = FALSE)
  }
  rows <- tbl[tbl$package == package, ]
  if (nrow(rows) == 0) {
    return(character(0))
  }
  rows <- apply_ct_conditions(rows, conditions, package)
  # Preferred terms are not bundled, so a rule asking for them is refused
  # rather than answered from data that is not here.
  values <- switch(
    attribute,
    "Codelist CCODE" = rows$codelist_code,
    # 1.0's name for the same thing.
    "Codelist Code" = rows$codelist_code,
    "Codelist Value" = rows$codelist,
    "Term CCODE" = unlist(strsplit(rows$term_codes, "\x1f", fixed = TRUE), use.names = FALSE),
    "Term Value" = unlist(strsplit(rows$term_values, "\x1f", fixed = TRUE), use.names = FALSE),
    "Term Submission Value" = unlist(strsplit(rows$term_values, "\x1f", fixed = TRUE), use.names = FALSE),
    # CORE 1.0's name for the CDISC Submission Value (get_codelist_attributes.py
    # maps it to the `value` column, which CodelistReader fills from
    # submissionValue). Its table holds a row for each codelist as well as
    # each term, so unless the rule narrows to a codelist by its code, the
    # codelists' own submission values are in the answer too.
    "Term Signification" = {
      terms <- unlist(strsplit(rows$term_values, "\x1f", fixed = TRUE), use.names = FALSE)
      by_code <- any(vapply(conditions %||% list(), function(cnd) {
        any(tolower(gsub("_", " ", names(cnd))) %in% c("codelist code", "codelist ccode"))
      }, logical(1)))
      if (by_code) terms else c(rows$codelist, terms)
    },
    stop("unsupported ct_attribute: ", attribute, call. = FALSE)
  )
  unique(values[nzchar(values)])
}

#' The domain code of a dataset in the study, from its key
#'
#' A split file (LB1) belongs to LB, and every question about what the
#' standard says of it (its variables, label, class, whether it is a custom
#' domain) is a question about LB. Asked about "LB1", each came back empty and
#' the rule depending on it found nothing: CORE-000334 reported no missing
#' expected variables for any split dataset.
#'
#' @param study The study object.
#' @param key A dataset key, or a domain code with no dataset of its own.
#' @return The upper-case domain code.
#' @noRd
domain_code_of <- function(study, key) {
  ds <- if (is.null(study)) NULL else study$datasets[[key]]
  if (is.null(ds)) toupper(key) else dataset_unsplit_name(ds, key)
}
