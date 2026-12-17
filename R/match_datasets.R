# Match Datasets: joins another domain's columns onto the dataset being
# checked, before the Check runs. Only the standard case is implemented -
# a plain equi-join on `Keys` against a regular SDTM domain. RELREC-based
# relationship joins, SUPPxx/SQxx pivot merges, and `Child` (parent-
# hierarchy) joins use genuinely different merge logic in the reference
# engine and are not implemented; attempting one raises an error (caught by
# callers as "can't evaluate this rule," not silently producing wrong
# answers).
#
# Column collisions: per the schema's own convention (seen directly in rule
# conditions, e.g. `SE.EPOCH`), a column present in both the current
# dataset and the matched dataset keeps its bare name on the current
# dataset's side; the matched dataset's version is exposed as
# "{MatchedDomainName}.{Column}". Non-colliding matched columns join in
# under their own bare name.
#
# Uses a left join (every row of the current dataset survives; unmatched
# rows get NA/blank for the joined-in columns) rather than the reference
# engine's default inner join, since dropping rows would break this
# package's row-per-record output contract - a real production study
# should have a DM record for every USUBJID anyway, so this rarely
# matters in practice.
#
# A one-to-many match (e.g. multiple time-windowed SE records per USUBJID)
# is kept as a full cartesian expansion, NOT deduplicated to "first match" -
# confirmed against the reference engine (a plain pd.merge with no row
# selection at all) and against a real rule: CORE-000097 matches SV to SE
# on USUBJID alone, and relies on its OWN Check conditions
# (SESTDTC <= SVSTDTC <= SEENDTC) to filter down to the one SE record whose
# time window actually contains the visit date. Deduplicating here to the
# first SE match would grab the wrong record. `.coreval_row_id` tracks each
# exploded row's original row, so downstream code (evaluate_rule(),
# assemble_findings()) can collapse back to one result per original record.
#' Collect every `name`/`value` string a Check tree references, plus Output Variables
#' @param rule A rule record.
#' @return A character vector of referenced target strings.
#' @noRd
collect_rule_targets <- function(rule) {
  walk <- function(node, acc) {
    if (is.null(node)) {
      return(acc)
    }
    for (field in c("name", "value")) {
      v <- node[[field]]
      if (is.character(v)) {
        acc <- c(acc, v)
      }
    }
    for (key in c("all", "any", "not")) {
      sub <- node[[key]]
      if (!is.null(sub)) {
        if (is.list(sub) && is.null(names(sub))) {
          for (item in sub) acc <- walk(item, acc)
        } else {
          acc <- walk(sub, acc)
        }
      }
    }
    acc
  }
  declared <- rule$outcome[["Output Variables"]]
  unique(c(walk(rule$check, character(0)), if (is.character(declared)) declared))
}

#' Split a Match Datasets `Keys` list into its left and right column names
#'
#' Two forms, mixable in one list. A bare string names a column both sides
#' share (`- rel_type`). A mapping names them separately
#' (`- Left: id` / `Right: parent_id`), which is how USDM joins an entity to
#' its children, whose foreign key is spelled differently.
#'
#' Each side goes through [resolve_var_name()] so a `--` prefix still resolves
#' against the current domain.
#'
#' @param spec_keys The `Keys` element of a Match Datasets entry.
#' @param wildcard The domain a `--` prefix resolves to.
#' @return `list(left, right)`, two character vectors of equal length.
#' @noRd
match_key_columns <- function(spec_keys, wildcard) {
  entries <- if (is.list(spec_keys)) spec_keys else as.list(spec_keys)
  left <- character(0)
  right <- character(0)
  for (entry in entries) {
    if (is.list(entry) && (!is.null(entry$Left) || !is.null(entry$Right))) {
      # A mapping giving only one side means the same name on both.
      l <- as.character(entry$Left %||% entry$Right)[[1]]
      r <- as.character(entry$Right %||% entry$Left)[[1]]
    } else {
      l <- as.character(entry)[[1]]
      r <- l
    }
    left <- c(left, resolve_var_name(l, wildcard))
    right <- c(right, resolve_var_name(r, wildcard))
  }
  list(left = left, right = right)
}

#' Rename a matched dataset's columns that the rule explicitly references as `<Name>.<col>`
#'
#' The reference engine prefixes the columns a rule NAMES as
#' `"<MatchName>.<column>"` before merging, whether or not they collide -
#' `dataset_preprocessor.py` builds `referenced_targets` from the rule's own
#' targets that start with `"<domain_name>."`, strips that prefix, and
#' renames exactly those columns; pandas' `suffixes=("", f".{domain}")`
#' then handles only the remaining true collisions.
#' @param right The matched dataset's data (mutated by reference).
#' @param rule A rule record (or `NULL` to skip).
#' @param match_name The Match Datasets `Name`.
#' @param keys Join keys, never renamed.
#' @return `invisible(NULL)`; `right` is modified in place.
#' @noRd
rename_referenced_match_columns <- function(right, rule, match_name, keys) {
  if (is.null(rule)) {
    return(invisible(NULL))
  }
  targets <- collect_rule_targets(rule)
  prefix <- paste0(match_name, ".")
  referenced <- sub(prefix, "", targets[startsWith(targets, prefix)], fixed = TRUE)
  referenced <- setdiff(intersect(referenced, names(right)), keys)
  if (length(referenced) > 0) {
    data.table::setnames(right, referenced, paste0(prefix, referenced))
  }
  invisible(NULL)
}

# Pivots a SUPPxx/SQxx supplemental-qualifier dataset from its long
# QNAM/QVAL shape into one column per QNAM, then left-joins it onto the
# parent domain - the reference engine's `process_supp()` +
# `merge_pivot_supp_dataset()` (data_processor.py).
#
# The join key is not the rule's declared `Keys`: the reference ignores
# those here and joins on the static identifier columns present in BOTH
# datasets (STUDYID/USUBJID/APID/POOLID/SPDEVID) plus, when the SUPP's own
# IDVAR names one, that record-level key. SUPP's IDVARVAL is renamed to the
# IDVAR column's name so it lines up with the parent's own column - and
# when the parent's key is numeric both sides are string-converted first,
# since IDVARVAL is always character (`1` must match `"1"`).
#' Pivot a SUPP/SQ dataset's QNAM/QVAL pairs into one column per QNAM
#'
#' One row per parent record, keyed on the columns that identify it. QORIG and
#' QEVAL describe one qualifier, not the record, so they are not part of the
#' key: kept in it, a record whose qualifiers came from different origins
#' pivoted into several rows, and the parent record was joined more than once.
#'
#' @param supp The supplemental dataset's data.
#' @return A data.table with one row per parent record and one column per QNAM.
#' @noRd
pivot_supp_dataset <- function(supp) {
  qnams <- unique(supp$QNAM[!is_blank(supp$QNAM)])
  id_cols <- intersect(
    c("STUDYID", "RDOMAIN", "USUBJID", "APID", "POOLID", "SPDEVID", "IDVAR", "IDVARVAL"),
    names(supp)
  )
  out <- unique(supp[, id_cols, with = FALSE])
  key <- function(dt) {
    do.call(paste, c(lapply(id_cols, function(c) as.character(dt[[c]])), sep = "\x1f"))
  }
  out_key <- key(out)
  supp_key <- key(supp)
  for (qnam in qnams) {
    rows <- which(supp$QNAM == qnam)
    out[[qnam]] <- supp$QVAL[rows][match(out_key, supp_key[rows])]
  }
  out
}

#' Join a SUPP/SQ dataset's qualifiers onto its parent domain
#'
#' The key is the static identifiers present in both datasets plus, when the
#' SUPP's IDVAR names one, the parent's record key, compared through
#' [key_text()] so the "       1" SAS writes, "1.0" and 1 all name the same
#' record. Compared as plain text, those matched nothing and every rule reading
#' a qualifier found nothing. A SUPP whose rows name different IDVARs (a
#' record-level AESEQ beside a subject-level blank) is joined one IDVAR at a
#' time, as the reference does.
#'
#' Every parent row is kept, once, in its own order.
#'
#' @param dataset The parent dataset being checked (`list(data, meta)`).
#' @param supp_dataset The supplemental dataset (`list(data, meta)`).
#' @return `dataset` with one joined-in column per QNAM.
#' @noRd
apply_supp_match <- function(dataset, supp_dataset) {
  supp <- supp_dataset$data
  if (!all(c("QNAM", "QVAL") %in% names(supp)) || nrow(supp) == 0) {
    return(dataset)
  }
  left <- data.table::copy(dataset$data)
  if (!(".coreval_row_id" %in% names(left))) {
    left$.coreval_row_id <- seq_len(nrow(left))
  }
  # CORE 1.0 links on these two, DOMAIN to RDOMAIN, and IDVAR (supp.py,
  # _get_linking_clauses).
  core1 <- engine_is_core1()
  # 1.0's column names have no case (table_schema.py, add_column), so a QNAM
  # of "aetrtem" fills the parent's AETRTEM, the column the rule reads.
  if (core1 && any(supp$QNAM != toupper(supp$QNAM), na.rm = TRUE)) {
    supp <- data.table::copy(supp)
    data.table::set(supp, j = "QNAM", value = toupper(supp$QNAM))
  }
  static_keys <- if (core1) c("STUDYID", "USUBJID") else c("STUDYID", "USUBJID", "APID", "POOLID", "SPDEVID")
  idvar_of <- if ("IDVAR" %in% names(supp)) trimws(as.character(supp$IDVAR)) else rep("", nrow(supp))
  idvar_of[is.na(idvar_of)] <- ""
  if (core1 && "IDVAR" %in% names(supp)) {
    # 1.0 names the parent column with IDVAR as PostgreSQL does, whatever its
    # case ("aeseq" is AESEQ), and with a leading space as no column at all.
    raw <- sub(" +$", "", as.character(supp$IDVAR))
    raw[is.na(raw)] <- ""
    upper_cols <- toupper(names(left))
    found <- match(toupper(raw), upper_cols)
    idvar_of <- ifelse(is.na(found), raw, names(left)[found])
  }

  # CORE 1.0's SUPP merge (merges/supp.py) takes every distinct IDVAR as a
  # parent column it requires, so outside SUPPDM a blank IDVAR asks for a
  # column named "" and the merge fails; and a QNAM the parent already has is
  # refused rather than merged. The rule cannot be answered there, so it is
  # not answered here.
  if (engine_is_core1() && !identical(toupper(unique(left$DOMAIN)[1]), "DM")) {
    if (any(!nzchar(idvar_of))) {
      stop("the supplemental dataset has records with a blank IDVAR, which CORE 1.0 ",
           "cannot link to their parent records", call. = FALSE)
    }
  }
  if (engine_is_core1()) {
    # supp.py's _validate_merge: without these on each side the merge raises.
    # Joined anyway, a SUPP without RDOMAIN linked on subject and IDVAR alone.
    parent_dm <- identical(toupper(unique(left$DOMAIN)[1]), "DM")
    need_supp <- c("STUDYID", "RDOMAIN", "USUBJID", if (!parent_dm) c("IDVAR", "IDVARVAL"))
    absent <- c(setdiff(need_supp, names(supp)), setdiff(c("STUDYID", "DOMAIN", "USUBJID"), names(left)))
    if (length(absent) > 0) {
      stop("Match Datasets: the supplemental merge needs ", paste(unique(absent), collapse = ", "),
           ", which is not there", call. = FALSE)
    }
    clash <- intersect(unique(as.character(supp$QNAM)), setdiff(names(left), ".coreval_row_id"))
    if (length(clash) > 0) {
      stop("the supplemental qualifier ", paste(clash, collapse = ", "),
           " has the name of a variable the parent dataset already has", call. = FALSE)
    }
  }
  ivs <- unique(idvar_of)
  if (core1) {
    # Several SUPP records giving one QNAM for one parent record: 1.0 takes
    # MAX(QVAL), and runs the IDVARs in sorted order, a later one overwriting
    # an earlier where both reach the record (supp.py, _update_query). The
    # first-match lookups below take the largest value once sorted this way.
    # PostgreSQL's MAX follows the database's collation; this is the C order,
    # which agrees for the upper-case values SDTM uses.
    ord <- order(as.character(supp$QVAL), decreasing = TRUE, na.last = TRUE, method = "radix")
    supp <- supp[ord]
    idvar_of <- idvar_of[ord]
    ivs <- sort(ivs, method = "radix")
  }
  for (iv in ivs) {
    pivoted <- pivot_supp_dataset(supp[idvar_of == iv])
    keys <- intersect(intersect(static_keys, names(left)), names(pivoted))
    left_key <- lapply(keys, function(k) key_text(left[[k]]))
    right_key <- lapply(keys, function(k) key_text(pivoted[[k]]))
    if (core1) {
      left_key <- c(left_key, list(key_text(left$DOMAIN)))
      right_key <- c(right_key, list(key_text(pivoted$RDOMAIN)))
    }
    if (nzchar(iv)) {
      # Refused rather than joined on the subject alone: a looser key attaches
      # one record's qualifiers to every record of the subject.
      if (!iv %in% names(left)) {
        stop("Match Datasets: the supplemental dataset's IDVAR names ", iv,
             ", which the parent dataset does not have", call. = FALSE)
      }
      if ("IDVARVAL" %in% names(pivoted)) {
        # 1.0 compares as numbers whenever both sides are, text columns too.
        numeric_key <- is.numeric(left[[iv]]) || core1
        left_key <- c(left_key, list(key_text(left[[iv]], numeric = numeric_key)))
        right_key <- c(right_key, list(key_text(pivoted$IDVARVAL, numeric = numeric_key)))
      }
    }
    if (length(left_key) == 0) {
      next
    }
    left_str <- do.call(paste, c(left_key, sep = "\x1f"))
    right_str <- do.call(paste, c(right_key, sep = "\x1f"))
    # Never a qualifier: an identifier the pivot kept but the key does not use
    # (POOLID beside a 1.0 key of STUDYID and USUBJID) became a parent column.
    qnams <- setdiff(names(pivoted), c(static_keys, "STUDYID", "USUBJID", "APID", "POOLID", "SPDEVID",
                                       "RDOMAIN", "IDVAR", "IDVARVAL"))
    for (q in qnams) {
      # Per qualifier, from the rows that hold it: two pivot rows for one
      # record (differing in SPDEVID, or in how IDVARVAL is written) each carry
      # some of its QNAMs, and taking the first row lost the other's.
      holds <- which(!is.na(pivoted[[q]]))
      if (core1) {
        holds <- holds[order(as.character(pivoted[[q]][holds]), decreasing = TRUE, method = "radix")]
      }
      vals <- pivoted[[q]][holds][match(left_str, right_str[holds])]
      if (q %in% names(left)) {
        vals <- if (core1) ifelse(is.na(vals), left[[q]], vals) else ifelse(is.na(left[[q]]), vals, left[[q]])
      }
      data.table::set(left, j = q, value = vals)
    }
  }
  list(data = left, meta = dataset$meta)
}

# A "Child" join runs the OTHER way round from the ordinary one: the dataset
# being checked is the CHILD (a SUPPxx, CO or RELREC record), and the join
# pulls in the PARENT record that child points at. The parent isn't named by
# the rule - each child row names it itself, in RDOMAIN - so different rows
# of one dataset can join to entirely different domains.
#
# Per the reference's `_merge_rdomain_dataset` / `_merge_standard_then_filter_idvar`
# (dataset_preprocessor.py), each child row is resolved individually:
#   1. narrow the parent to rows matching the standard keys (USUBJID, ...);
#   2. among those, pick the one whose IDVAR-named column equals IDVARVAL
#      (e.g. IDVAR="AESEQ", IDVARVAL="3" -> the parent row with AESEQ == 3);
#   3. with no usable IDVAR/IDVARVAL, take the first candidate;
#   4. with no candidate at all, keep the child row and leave the parent's
#      columns missing.
# The parent's values win on a name collision, matching the reference's own
# `{**child_row, **final_match}` ordering.
#' A join key as text, the way two datasets agree on it
#'
#' IDVARVAL holds a parent record's key as text, and SAS commonly writes a
#' number into a character field right-aligned: CDISC's own pilot submission
#' stores the key 1 as `"       1"`. Compared as-is against the parent's
#' LBSEQ, which reads as `"1"`, nothing matched, the parent columns came back
#' empty, and CORE-000206 reported all 64,403 SUPPLB rows and all 234 RELREC
#' rows as pointing at records that do not exist. CDISC's engine reports none.
#' Surrounding blanks carry no meaning in a key, so they are dropped on both
#' sides of every comparison.
#'
#' Numbers are written out in full, since `as.character(100000)` is "1e+05"
#' and matched no IDVARVAL of "100000".
#'
#' @param x A key column or value.
#' @param numeric Whether the key being matched is numeric, in which case text
#'   holding a number is compared as that number.
#' @return A character vector with surrounding whitespace removed.
#' @noRd
key_text <- function(x, numeric = is.numeric(x)) {
  if (is.numeric(x)) {
    return(number_text(x))
  }
  x <- as.character(x)
  # trimws() is a regex; keys repeat, so trim each distinct value once.
  u <- unique(x)
  t <- trimws(u)
  # Against a numeric key, "1.0" and "1" name the same record, as they do in
  # the reference (custom_str_conversion, utils.py).
  if (numeric) {
    n <- suppressWarnings(as.numeric(t))
    t <- ifelse(is.na(n), t, number_text(n))
  }
  t[match(x, u)]
}

#' Join each child record to the parent record it names via RDOMAIN/IDVAR
#' @param dataset The child dataset being checked (`list(data, meta)`).
#' @param study Full study object.
#' @param keys The spec's `Keys` (IDVAR/IDVARVAL are handled specially).
#' @return `dataset` with the matched parent columns joined in.
#' @noRd
apply_child_match <- function(dataset, study, keys) {
  # NOT copied. Nothing below modifies `child` - the row id that restores the
  # caller's row order is stamped onto each per-group SUBSET, and `child[idx]`
  # already returns a new table. Copying the whole child dataset up front only
  # to add one column meant a full duplicate of, say, an 18 MB SUPPAE for
  # every rule that needed the join.
  child <- dataset$data
  if (nrow(child) == 0) {
    return(dataset)
  }
  standard_keys <- setdiff(keys, c("IDVAR", "IDVARVAL"))
  # CORE 1.0 links a relational child (one with IDVAR and IDVARVAL: SUPP--,
  # SQ--, CO, RELREC) to its parent on STUDYID and USUBJID plus the record
  # IDVAR names, whatever keys the rule lists (child.py,
  # _perform_relational_join). Its CORE-000916 lists USUBJID alone.
  core1 <- engine_is_core1()
  if (core1 && all(c("IDVAR", "IDVARVAL") %in% names(child))) {
    standard_keys <- c("STUDYID", "USUBJID")
  }
  # Unless the rule lists IDVAR as a key, CDISC's child keeps its own columns
  # (_child_merge_datasets): CO's IDVAR replacing RELREC's hid CORE-000916's
  # second finding.
  idvar_keyed <- core1 || any(c("IDVAR", "IDVARVAL") %in% keys)
  rdomain <- child[["RDOMAIN"]]
  if (is.null(rdomain)) {
    return(dataset)
  }

  # Vectorised as a grouped join. This was a loop over every child row that
  # re-scanned the whole parent dataset per row, built a one-row data.table,
  # cbind()ed it, and finally rbindlist()ed n one-row tables. It was 90% of
  # check_study()'s entire runtime and grew faster than linearly: on a
  # CDISCPILOT-shaped study one SUPPAE/AE merge took 3.1s at 1,616 rows and
  # 60.4s at 16,160.
  #
  # What decides a match is constant within a group of child rows sharing
  # (RDOMAIN, IDVAR, whether IDVARVAL is blank): RDOMAIN fixes the parent,
  # IDVAR names the parent column to test, and a blank IDVARVAL means "take
  # the first row matching the standard keys alone". So group on those three
  # and do ONE keyed join per group.
  n <- nrow(child)
  chr <- function(x) if (is.null(x)) rep(NA_character_, n) else as.character(x)
  idvar <- chr(child[["IDVAR"]])
  idvarval <- chr(child[["IDVARVAL"]])
  rd <- toupper(chr(rdomain))
  blank_val <- is_blank(idvarval)

  # Comparisons in the row-wise version were all as.character(), so a numeric
  # parent column matched a character child value. Coercing both sides keeps
  # that, rather than letting data.table's type rules decide.
  row_id <- ".coreval_child_row"

  groups <- split(
    seq_len(n),
    paste(rd, idvar, blank_val, sep = "\x1f")
  )
  # Visited in the order their FIRST child row appears, not hash order.
  # rbindlist() takes its column order from the first element it is given, and
  # the row-wise version fed it row 1 first - so the group holding row 1 has
  # to come first or the output columns come back in a different order. The
  # values were identical either way; six fixtures differed only in order.
  groups <- groups[order(vapply(groups, min, numeric(1)))]

  pieces <- vector("list", length(groups))
  for (gi in seq_along(groups)) {
    idx <- groups[[gi]]
    sub <- child[idx]
    # Safe to modify: the subset above is already a fresh table, so this never
    # reaches the caller's dataset.
    sub[[row_id]] <- idx
    parent <- domain_dataset(study, rd[idx[1]])
    # 1.0's LEFT join onto a parent with no rows still gives the child the
    # parent's columns, empty, so CORE-000206 reports every record of it.
    if (is.null(parent) || (nrow(parent$data) == 0 && !core1)) {
      # No parent to join: the row keeps only its own columns, exactly as
      # before. rbindlist(fill = TRUE) below pads the parent columns.
      pieces[[gi]] <- sub
      next
    }
    p_data <- parent$data
    k <- intersect(standard_keys, intersect(names(p_data), names(sub)))
    iv <- idvar[idx[1]]
    use_iv <- !blank_val[idx[1]] && !is_blank(iv) && iv %in% names(p_data)
    unlinked <- FALSE
    if (core1) {
      # 1.0 matches IDVARVAL only against an IDVAR some row whose RDOMAIN is
      # this parent's name carries, finding that column whatever its case
      # (child.py, _find_idvar_linking_condition). Any other IDVAR links to
      # nothing; taking the subject's first record matched "aeseq" rows by luck.
      listed <- unique(idvar[!is.na(rdomain) & as.character(rdomain) == rd[idx[1]]])
      listed <- listed[!is_blank(listed) & toupper(listed) %in% toupper(names(p_data))]
      if (!blank_val[idx[1]] && !is_blank(iv)) {
        found <- names(p_data)[match(toupper(iv), toupper(names(p_data)))]
        use_iv <- iv %in% listed
        if (use_iv) {
          iv <- found
        }
      }
      # Once any row names a real parent column, the join condition is that
      # CASE on IDVAR, and a row with a blank IDVAR or IDVARVAL satisfies it
      # for no parent record. Here it fell back to the subject's first record,
      # so an orphan check could not see it.
      unlinked <- !use_iv && length(listed) > 0
    }

    left_cols <- k
    right_cols <- k
    if (use_iv) {
      right_cols <- c(right_cols, iv)
      left_cols <- c(left_cols, "IDVARVAL")
    }
    # And RDOMAIN to the parent's DOMAIN, as written (child.py,
    # _perform_relational_join): an RDOMAIN of "ae", or a parent whose DOMAIN
    # is not AE, links to nothing there and was linked here.
    if (core1 && "RDOMAIN" %in% names(sub) && "DOMAIN" %in% names(p_data)) {
      right_cols <- c(right_cols, "DOMAIN")
      left_cols <- c(left_cols, "RDOMAIN")
    }

    # 1.0 compares STUDYID, USUBJID and RDOMAIN with DOMAIN as written
    # (join.py, perform_join): " 01-701-1023" is not "01-701-1023" there.
    # Only the IDVARVAL comparison reads through blanks and number formats.
    as_written <- rep(core1, length(right_cols))
    if (use_iv) {
      as_written[length(k) + 1L] <- FALSE
    }
    # IDVARVAL against a text parent column ("01" vs "1") is compared as
    # numbers where both read as numbers (child.py, numeric_aware_key_sql).
    numeric_iv <- core1 & !as_written
    key_of <- function(x, numeric, exact) {
      if (exact && !is.numeric(x) && !numeric) sub(" +$", "", as.character(x)) else key_text(x, numeric = numeric)
    }

    if (unlinked) {
      pick_idx <- rep(NA_integer_, length(idx))
    } else if (length(right_cols) == 0) {
      # Nothing to match on: every row took the parent's first record.
      pick_idx <- rep(1L, length(idx))
    } else {
      right_key <- data.table::as.data.table(
        lapply(seq_along(right_cols), function(i) {
          x <- p_data[[right_cols[[i]]]]
          key_of(x, is.numeric(x) || numeric_iv[[i]], as_written[[i]])
        })
      )
      data.table::setnames(right_key, paste0("k", seq_along(right_cols)))
      right_key[[".coreval_parent_row"]] <- seq_len(nrow(p_data))
      # IDVARVAL is text; against a numeric parent key it is read as a number.
      left_key <- data.table::as.data.table(
        lapply(seq_along(left_cols), function(i) {
          key_of(sub[[left_cols[[i]]]], is.numeric(p_data[[right_cols[[i]]]]) || numeric_iv[[i]], as_written[[i]])
        })
      )
      data.table::setnames(left_key, paste0("k", seq_along(left_cols)))
      on_cols <- paste0("k", seq_along(right_cols))
      hit <- right_key[left_key, on = on_cols, mult = "first",
                       nomatch = NA][[".coreval_parent_row"]]
      pick_idx <- hit
    }

    # A child row with no match still gets the parent's columns, as NA.
    # data.table returns an all-NA row for an NA index, which is what the
    # row-wise version built by hand. This is not cosmetic: a rule asking
    # whether IDVARVAL really is the value of the parent variable IDVAR
    # names needs that column to EXIST and be empty in order to report the
    # mismatch. Drop it and the violation disappears silently.
    #
    # The parent's value wins where both have a column and a parent was found,
    # as in the reference. Where none was found the child keeps its own: taking
    # the empty parent row there blanked the child's USUBJID on exactly the
    # rows reported as orphans, so the finding named no subject.
    p_part <- p_data[pick_idx]
    if (core1 || !idvar_keyed) {
      # 1.0's join keeps every column of the child as it is and gives the
      # parent's same-named columns a prefix, CO.RDOMAIN (join.py,
      # _join_schemas). CDISC's plain join does the same with a suffix,
      # RDOMAIN.CO. Joined on IDVAR, CDISC's engine lets the parent win, below.
      shared <- setdiff(intersect(names(sub), names(p_data)), k)
      p_part <- p_part[, setdiff(names(p_part), k), with = FALSE]
      if (length(shared) > 0) {
        data.table::setnames(p_part, shared, if (core1) paste0(rd[idx[1]], ".", shared) else
          paste0(shared, ".", rd[idx[1]]))
      }
      pieces[[gi]] <- cbind(sub, p_part)
      next
    }
    keep <- setdiff(names(sub), names(p_data))
    unmatched <- is.na(pick_idx)
    if (any(unmatched)) {
      for (col in intersect(names(sub), names(p_data))) {
        v <- p_part[[col]]
        if (typeof(v) == typeof(sub[[col]])) {
          v[unmatched] <- sub[[col]][unmatched]
          data.table::set(p_part, j = col, value = v)
        }
      }
    }
    pieces[[gi]] <- cbind(sub[, keep, with = FALSE], p_part)
  }

  out <- data.table::rbindlist(pieces, use.names = TRUE, fill = TRUE)
  # Groups are visited in hash order, so restore the child's own row order.
  data.table::setorderv(out, row_id)
  out[[row_id]] <- NULL

  list(data = out, meta = dataset$meta)
}

#' Left-join one Match Datasets spec's columns onto a dataset
#' @param dataset The dataset being checked (`list(data, meta)`).
#' @param spec One Match Datasets spec (`Name`, `Keys`, optional `Child`).
#' @param study Full study object.
#' @param current_domain Domain code of `dataset`, used to resolve `"--"` key names.
#' @param rule The rule being evaluated, used to prefix the matched columns it
#'   references as `"<Name>.<col>"`; `NULL` applies collision-renaming only.
#' @return `dataset` with the matched columns joined in.
#' @noRd
apply_match_dataset <- function(dataset, spec, study, current_domain, rule = NULL) {
  match_name <- spec$Name
  if (identical(match_name, "RELREC") && is.null(spec$Child)) {
    return(apply_relrec_match(dataset, study, current_domain))
  }
  # A "SUPP--"/"SQ--" name is a template for THIS domain's supplemental
  # dataset (SUPP-- against LB means SUPPLB), resolved off the DOMAIN
  # column's value like any other "--" template.
  #
  # Only when the dataset being checked is the PARENT, though. A rule can
  # also be scoped to the SUPP dataset itself, to check its referential
  # integrity (CORE-000206/CORE-000712 read IDVAR/IDVARVAL/RDOMAIN
  # directly) - that is the reference's `_child_merge_datasets` parent
  # join, a genuinely different merge this package doesn't implement.
  # Pivoting there would join a SUPP dataset to itself and quietly answer
  # the wrong question, so fall through to the error and let the rule be
  # reported as unevaluable instead.
  if (grepl("^(SUPP|SQ)", match_name) && !isTRUE(spec$Child) &&
      !grepl("^(SUPP|SQ)", toupper(current_domain))) {
    supp_name <- sub("--$", dataset_wildcard(dataset, current_domain), match_name)
    supp_dataset <- domain_dataset(study, supp_name)
    if (is.null(supp_dataset)) {
      # CORE 1.0 checks the parent as it is when it has no SUPP dataset
      # (_do_supp_merge, `return original`), and its rules ask for that:
      # CORE-002034 reports every AE when SUPPAE, and so AETRTEM, is absent.
      if (engine_is_core1()) {
        return(dataset)
      }
      stop("Match Datasets: needs ", toupper(supp_name), ", which is not in this study",
           call. = FALSE)
    }
    return(apply_supp_match(dataset, supp_dataset))
  }
  # A Child spec names the CHILD dataset - which, for every bundled rule
  # using one, is the dataset being checked. So this joins each row to the
  # parent it names in RDOMAIN rather than to some other named domain.
  if (isTRUE(spec$Child)) {
    return(apply_child_match(dataset, study, spec$Keys))
  }
  if (identical(match_name, "RELREC")) {
    stop("Match Datasets: unsupported join type for '", match_name, "'", call. = FALSE)
  }

  # Upper-cased, because every reader here keys datasets that way and a USDM
  # rule names its entity in mixed case (`Name: Code` against a `CODE` key).
  # The lookup silently missed, the join was skipped, and the rule then
  # compared against a column that was never joined in. SDTM rules name
  # domains in upper case already, so this changes nothing for them.
  #
  # Absent, the rule is refused rather than evaluated unjoined: the joined
  # columns would not exist and the rule would compare against their names.
  #
  # A `Join Type: left` spec keeps every row whether or not it has a partner,
  # and its rules say what an absent partner means (CORE-000816 asks for
  # `epochId not_exists`), so an absent dataset is an input it answers. CORE 1.0
  # refuses whatever the join type (_do_join_merge), and the rule is skipped.
  match_dataset <- domain_dataset(study, match_name)
  if (is.null(match_dataset)) {
    if (is_left_join(spec) && !engine_is_core1()) {
      return(dataset)
    }
    stop("Match Datasets: needs ", toupper(match_name), ", which is not in this study",
         call. = FALSE)
  }

  # A Match Datasets `Keys` list is a COMPLETE composite key (e.g.
  # USUBJID+VISITNUM identifies one specific SV record per subject-visit) -
  # dropping just the keys missing from one side and joining on whatever's
  # left turns "one matching record per row" into an uncontrolled cartesian
  # join (e.g. every SV visit for that subject, if the current domain has
  # no VISITNUM of its own at all). Confirmed against CORE-000270: AE has
  # no native VISITNUM, so joining on USUBJID alone attached SV's VISITNUM
  # from EVERY visit to each AE row, fabricating "VISITNUM not in TV"
  # violations for a domain this rule can't actually evaluate that way. If
  # any key is missing from either side, the whole join is unresolvable for
  # this domain - skip it entirely rather than degrading to a looser one.
  # A key can name one column shared by both sides, or a PAIR of differently
  # named columns: USDM joins an Encounter's `id` to a Code's `parent_id`, and
  # writes that as `- Left: id` / `Right: parent_id`. The two forms mix freely
  # inside one Keys list. Passing the list straight to resolve_var_name() fed
  # startsWith() a list and raised "non-character object(s)", which surfaced as
  # an evaluation failure for 39 rules and said nothing about keys.
  #
  # No tabular rule uses the paired form, so this widens the reader without
  # touching how any of them join.
  key_spec <- match_key_columns(spec$Keys, dataset_wildcard(dataset, current_domain))
  keys <- key_spec$left
  if (!all(key_spec$left %in% names(dataset$data)) ||
        !all(key_spec$right %in% names(match_dataset$data))) {
    # Both engines stop on a join key either side lacks: CORE 1.0 in
    # merges/join.py (missing_match_key_error), CDISC's in pandas' merge
    # (data_processor.py, merge_sdtm_datasets), which raises and leaves the
    # rule SKIPPED. Returned unjoined, the partner's columns were absent and
    # a condition such as "not in TV" held: CORE-000270 on an SV with no
    # VISITNUM reported two AE records CDISC's engine does not.
    gone_left <- setdiff(key_spec$left, names(dataset$data))
    gone_right <- setdiff(key_spec$right, names(match_dataset$data))
    stop("joins on ", paste(unique(c(gone_left, gone_right)), collapse = ", "),
         ", which ", if (length(gone_left)) current_domain else match_name,
         " does not have", call. = FALSE)
  }

  left <- dataset$data
  right <- data.table::copy(match_dataset$data)

  # Prefix the columns the RULE ITSELF references as "<Name>.<col>" first -
  # regardless of whether they collide - then let the collision rule below
  # handle whatever is left, exactly as the reference engine does
  # (dataset_preprocessor.py renames referenced targets, then pandas'
  # suffixes=("", f".{domain}") catches the rest). Doing only the collision
  # half means a referenced column that happens NOT to collide joins in
  # under its bare name, so the rule's own "DM.RFPENDTC" reference finds no
  # such column and resolve_condition_value() degrades it to a literal
  # string comparison - silently always-false (CORE-000952 found nothing)
  # or always-true (CORE-000249 flagged all 4452 LB rows). This is also the
  # principled fix for the bare-wildcard question: it makes the joined
  # column visible ONLY under its prefixed name, so a bare "--VISITDY
  # exists" correctly stays FALSE for a domain with no native VISITDY,
  # without touching exists/not_exists semantics at all.
  rename_referenced_match_columns(right, rule, match_name, keys)

  # A column still colliding after that is one the rule did NOT name, and
  # pandas' own `suffixes=("", f".{domain}")` SUFFIXES those: `parent_rel`
  # from a matched `Code` becomes `parent_rel.Code`, not `Code.parent_rel`.
  # The two halves genuinely use opposite orders, which reads like a mistake
  # in the reference and is what it does.
  #
  # Every dotted target in the tabular rules uses the prefix form
  # handled just above, so this order only shows up in USDM rules, which name
  # joined columns that way (CORE-000856's `parent_rel.Code`). Both names are
  # kept: the same column under two spellings costs one shallow copy and means
  # neither convention resolves to literal text, which is the silent failure
  # this file exists to avoid.
  # Keyed off the RIGHT's own key names, because the keys have not been
  # renamed yet. They cannot be renamed first: a paired key maps the right's
  # `instanceType` onto the left's `parent_entity`, and the right may carry a
  # `parent_entity` of its own. Renaming the key first then collides with it,
  # leaving two columns of one name and a merge that matches nothing.
  # CORE-000870 joins on exactly that pair and came back all missing.
  collide <- intersect(setdiff(names(right), key_spec$right), names(left))
  if (length(collide) > 0) {
    suffixed <- paste0(collide, ".", match_name)
    for (i in seq_along(collide)) {
      right[[suffixed[[i]]]] <- right[[collide[[i]]]]
    }
    data.table::setnames(right, collide, paste0(match_name, ".", collide))
  }

  # A paired key's right-hand column survives the join under its own name too.
  # The reference merges with left_on/right_on, which keeps BOTH key columns
  # and suffixes the right one where it collides, so a rule can go on to group
  # by `id.StudyProtocolDocumentVersion` after joining that entity on its `id`.
  # Renaming the column into the left's key name consumes it, and the rule then
  # groups by a column that does not exist. CORE-000801 does exactly that.
  # Taken BEFORE the rename and put back after it. Where the right's key name
  # does not collide with anything on the left it keeps that very name, so
  # writing the copy first is a no-op and the rename then carries the column
  # away: CORE-000816 joins on `epochId` and the rule's own `epochId exists`
  # went on to answer FALSE for every row.
  differing <- key_spec$right != key_spec$left
  preserved <- list()
  for (i in which(differing)) {
    original <- key_spec$right[[i]]
    kept <- if (original %in% names(left)) paste0(original, ".", match_name) else original
    preserved[[kept]] <- right[[original]]
  }

  # Now that nothing else claims those names, give the key columns the
  # left-hand spelling, so the merge and the blank-key handling below work on
  # one set of names rather than carrying a pair everywhere.
  if (any(differing)) {
    data.table::setnames(right, key_spec$right[differing], key_spec$left[differing])
  }
  for (nm in names(preserved)) {
    if (!(nm %in% names(right))) {
      right[[nm]] <- preserved[[nm]]
    }
  }

  # CORE 1.0 joins only the first DM record of each subject, in file order,
  # when it matches DM on USUBJID (join.py, `unique_right`), so a subject
  # listed twice in DM does not report each record twice. Other joins keep
  # every pair.
  if (engine_is_core1() && identical(toupper(match_name), "DM") && "USUBJID" %in% key_spec$right) {
    right <- right[!duplicated(right, by = keys)]
  }

  # Only stamp row ids on the first join in a chain - a second Match
  # Datasets entry must keep pointing back to the ORIGINAL row, not to the
  # first join's already-exploded rows.
  left_cols <- setdiff(names(left), keys)
  row_id <- NULL
  if (!(".coreval_row_id" %in% names(left))) {
    row_id <- seq_len(nrow(left))
  }

  # A blank/missing key must never match another blank/missing key - unlike
  # base R/data.table merge, which treats NA (and "" as an ordinary string)
  # as an otherwise-matchable value. A blank USUBJID is a data defect, not
  # a legitimate join target; merging it against another row's blank
  # USUBJID would fabricate a match. Rows with a blank key are excluded
  # from the merge and get NA for every joined-in column instead, matching
  # what a left join against a genuinely missing key should produce.
  #
  # CORE 1.0 joins on `l.key = r.key` (merges/join.py), and a blank text value
  # read from a transport file is "" there, so two blank text keys pair; a
  # missing number is NULL and pairs with nothing.
  key_unpaired <- if (engine_is_core1()) function(x) is.na(x) else is_blank
  is_key_blank <- Reduce(`|`, lapply(keys, function(k) key_unpaired(left[[k]])))
  valid <- which(!is_key_blank)

  # The join works out WHICH rows pair up, as two integer vectors, and builds
  # the result once from them. merge() did the same job on full copies: the
  # table, its blank and non-blank halves, the merge, the bind and the
  # reorder, all alive at once. Row order is unchanged: left rows in their own
  # order, and a row with several partners gets them in the partner table's
  # order.
  lookup <- data.table::as.data.table(
    stats::setNames(lapply(keys, function(k) left[[k]][valid]), keys)
  )
  lookup[[".coreval_left"]] <- valid
  right_keys <- right[, keys, with = FALSE]
  right_keys[[".coreval_right"]] <- seq_len(nrow(right))
  hits <- right_keys[lookup, on = keys, allow.cartesian = TRUE]
  l <- c(hits[[".coreval_left"]], which(is_key_blank))
  r <- c(hits[[".coreval_right"]], rep(NA_integer_, sum(is_key_blank)))
  ord <- order(l, method = "radix")
  l <- l[ord]
  r <- r[ord]
  # CORE 1.0 joins INNER unless the spec says otherwise
  # (base_standards_context.py, join_type "INNER"; merges/join.py), so a
  # record with no partner is never evaluated. Kept with blank partner
  # columns, an AE for a subject missing from DM was reported by every rule
  # comparing it with DM's dates (CORE-000177, CORE-000262).
  if (engine_is_core1() && !is_left_join(spec)) {
    paired <- !is.na(r)
    l <- l[paired]
    r <- r[paired]
  }

  # When every row kept exactly one place, the left columns are reused as
  # they are rather than copied. Nothing downstream writes into a checked
  # dataset in place: a rule with no Match Datasets is handed the study's own
  # table already.
  left_part <- if (identical(l, seq_len(nrow(left)))) left else left[l, ]
  right_cols <- setdiff(names(right), keys)
  merged <- c(
    as.list(left_part)[c(keys, left_cols)],
    if (!is.null(row_id)) list(.coreval_row_id = row_id[l]),
    as.list(right[r, right_cols, with = FALSE])
  )
  merged <- data.table::setDT(merged)

  # A spec that DECLARES `Join Type: left` is the one case where the reference
  # keeps unmatched rows on purpose, and it blanks their joined-in columns
  # outright: merge_sdtm_datasets() sets every left_only row's right-hand
  # columns to None (data_processor.py:470-480), and its `empty` counts
  # pd.isna() as empty (dataframe_operators.py:998-1004). That is the whole
  # point of such a rule - CORE-000816 asks which epochs no activity instance
  # points at, CORE-000830 which timings nothing schedules. A blank character
  # value here is "" and never NA, so write this package's blank and leave the
  # `empty` operator alone.
  #
  # The gate is what makes this safe. The reference's default is an INNER join
  # (dataset_preprocessor.py:568-569), no bundled spec declares a type at all,
  # and six FDA.SENDIG rules need an unmatched row to read as populated: that
  # is how they tell "this row has no partner" from "this row's partner has a
  # blank value". Teaching `empty` to read a joined NA as blank breaks those,
  # which is why that was tried and reverted. This cannot reach them.
  #
  # Numeric columns are left alone: `empty` already answers TRUE for a numeric
  # NA, so they need no fill. The key columns are left alone too, and so does
  # the reference, since after `all.x = TRUE` they hold the LEFT row's own
  # value rather than a missing right-hand one.
  #
  # CORE 1.0 does not: its LEFT JOIN leaves them NULL (merges/join.py), and a
  # NULL group key finds no group (distinct.py, `col = $1`). Blanked, the ARM
  # of an SE record whose subject is not in DM matched TA's blank-ARM rows,
  # and CORE-002101 compared it with that arm's elements.
  if (is_left_join(spec) && !engine_is_core1()) {
    for (col in setdiff(names(right), keys)) {
      v <- merged[[col]]
      if (is.character(v) && anyNA(v)) {
        data.table::set(merged, which(is.na(v)), col, "")
      }
    }
  }

  list(data = merged, meta = dataset$meta)
}

#' Left-join a rule's Match Datasets "RELREC" relationship onto a dataset
#'
#' RELREC declares relationships between records in DIFFERENT domains via a
#' shared `RELID` (each side's own row in RELREC gives `RDOMAIN`/`IDVAR`/
#' `IDVARVAL` identifying which record(s) sit on that side). Two sub-patterns
#' coexist in the same table and are handled by one algorithm:
#'   - record-level (`IDVARVAL` populated): pins one exact record per side.
#'   - group-level (`IDVARVAL` blank): pairs rows by IDVAR column VALUE
#'     EQUALITY between the two domains (e.g. `CM.CMGRPID == FA.FAGRPID`).
#' Confirmed against CORE-000757's real fixtures: for a current-domain row
#' `r` and a RELREC row `m` where `RDOMAIN == current_domain`, `r` qualifies
#' when `m$IDVARVAL` is blank (unconstrained) or `r[[m$IDVAR]] == m$IDVARVAL`
#' (record-level pin). For each partner RELREC row `p` sharing `m$RELID`
#' (`RDOMAIN != current_domain`), the match key is `p$IDVARVAL` when
#' populated (a literal, independent of `r`), else `r[[m$IDVAR]]` (group-level
#' value join). Joined columns are always exposed under a literal
#' `"RELREC.<column>"` prefix (never the partner's actual domain name), since
#' which domain ends up on the other side of a RELID varies per rule - unlike
#' the generic join's collision-only renaming.
#' @param dataset The dataset being checked (`list(data, meta)`).
#' @param study Full study object (needs `$datasets$RELREC` and the partner domain).
#' @param current_domain Domain code of `dataset`.
#' @return `dataset` with any matched RELREC-linked columns joined in.
#' @noRd
apply_relrec_match <- function(dataset, study, current_domain) {
  relrec <- study$datasets[["RELREC"]]
  if (is.null(relrec)) {
    stop("Match Datasets: needs RELREC, which is not in this study", call. = FALSE)
  }
  rr <- relrec$data
  left <- data.table::copy(dataset$data)
  if (!(".coreval_row_id" %in% names(left))) {
    left$.coreval_row_id <- seq_len(nrow(left))
  }
  # No relationship names this domain, so no record of it is related to
  # anything and there is nothing to compare: the join is empty, as in the
  # reference (merge_relrec_datasets). Returned unjoined instead, every
  # RELREC.x column was missing and each record was compared against the
  # column's name, so every FA record in a study relating only CM and AE was
  # reported.
  rr_domain <- toupper(trimws(rr$RDOMAIN))
  mine <- rr_domain == toupper(current_domain)
  my_side <- rr[mine, ]
  if (nrow(my_side) == 0) {
    return(list(data = left[0, ], meta = dataset$meta))
  }
  rr_subject <- if ("USUBJID" %in% names(rr)) key_text(rr$USUBJID) else rep("", nrow(rr))
  rr_subject[is.na(rr_subject)] <- ""
  my_subject <- rr_subject[mine]
  # A relationship belongs to one study as well as one subject. Both engines
  # pair RELREC rows on STUDYID and join the two sides' records on it
  # (relrec.py, _filter_relrec_for_domain and _build_union_parts in CORE 1.0;
  # filter_relrec_for_domain and merge_on_relrec_record in CDISC's).
  by_study <- "STUDYID" %in% names(rr) && "STUDYID" %in% names(left)
  rr_study <- if (by_study) key_text(rr$STUDYID) else rep("", nrow(rr))
  rr_study[is.na(rr_study)] <- ""
  my_study <- rr_study[mine]

  # Every lookup below is by index, built once per column. Scanning instead
  # (re-reading a whole key column for each RELREC row) grew with the square
  # of the study: ten times the pilot spent most of its time here.
  index_of <- function(keys) {
    ok <- !is.na(keys)
    split(which(ok), keys[ok])
  }
  rows_for <- function(index, key) {
    at <- if (length(key) == 1 && !is.na(key)) match(key, names(index)) else NA_integer_
    if (is.na(at)) integer(0) else index[[at]]
  }
  # Partners share a RELID, a study and a subject; a missing RELID pairs with
  # nothing.
  partner_index <- index_of(ifelse(is.na(rr$RELID), NA_character_,
                                   paste(rr$RELID, rr_study, rr_subject, sep = "\x1f")))
  left_index <- list()
  right_cache <- list()

  matched <- list()
  for (i in seq_len(nrow(my_side))) {
    m <- my_side[i, ]
    if (!(m$IDVAR %in% names(left))) {
      next
    }
    qualifying_idx <- if (!is_blank(m$IDVARVAL)) {
      if (is.null(left_index[[m$IDVAR]])) {
        left_index[[m$IDVAR]] <- index_of(key_text(left[[m$IDVAR]]))
      }
      rows_for(left_index[[m$IDVAR]],
               key_text(m$IDVARVAL, numeric = is.numeric(left[[m$IDVAR]])))
    } else if (engine_is_core1()) {
      # A record with a blank --GRPID/--LNKID is in no group, so CORE 1.0
      # links it to nothing (relrec.py, _build_union_parts). Blank used to
      # pair with blank, relating every such record to every other one.
      group <- key_text(left[[m$IDVAR]])
      which(!is.na(group) & nzchar(group))
    } else {
      seq_len(nrow(left))
    }
    if (!is_blank(m$USUBJID) && "USUBJID" %in% names(left)) {
      qualifying_idx <- qualifying_idx[which(left$USUBJID[qualifying_idx] == m$USUBJID)]
    }
    # CORE 1.0 also keeps only the records of the study the RELREC row names
    # (relrec.py, _build_union_parts); CDISC's engine does not
    # (merge_on_relrec_record), and CORE-000744's positive/03 relies on that.
    if (by_study && engine_is_core1()) {
      qualifying_idx <- qualifying_idx[which(
        toupper(key_text(left$STUDYID[qualifying_idx])) == toupper(my_study[[i]])
      )]
    }
    if (length(qualifying_idx) == 0) {
      next
    }

    # A RELID identifies a relationship within one subject: the reference
    # pairs RELREC rows on STUDYID, USUBJID and RELID (filter_relrec_for_domain,
    # data_processor.py). Paired on RELID alone, subject 001's record was
    # related to subject 002's whenever the two reused a RELID.
    together <- if (is.na(m$RELID)) integer(0) else
      rows_for(partner_index, paste(m$RELID, my_study[[i]], my_subject[[i]], sep = "\x1f"))
    partners <- rr[together[!mine[together]], ]
    for (j in seq_len(nrow(partners))) {
      p <- partners[j, ]
      partner_domain <- trimws(p$RDOMAIN)
      if (is.null(right_cache[[partner_domain]])) {
        right_cache[[partner_domain]] <- list(ds = domain_dataset(study, partner_domain), keys = list())
      }
      partner_ds <- right_cache[[partner_domain]]$ds
      if (is.null(partner_ds) || !(p$IDVAR %in% names(partner_ds$data))) {
        next
      }
      right <- partner_ds$data

      if (is.null(right_cache[[partner_domain]]$keys[[p$IDVAR]])) {
        right_cache[[partner_domain]]$keys[[p$IDVAR]] <- index_of(key_text(right[[p$IDVAR]]))
      }
      right_index <- right_cache[[partner_domain]]$keys[[p$IDVAR]]
      # CORE 1.0 decides by this side's IDVARVAL alone: set, the partner's
      # IDVARVAL names the related record, and a blank one names none; blank,
      # the two IDVAR columns are joined and the partner's IDVARVAL is not
      # read (relrec.py, _build_union_parts).
      by_value <- !is_blank(m$IDVARVAL)
      if (engine_is_core1() && by_value && is_blank(p$IDVARVAL)) {
        next
      }
      for (ri in qualifying_idx) {
        key_val <- if (!is_blank(p$IDVARVAL) && (by_value || !engine_is_core1())) {
          key_text(p$IDVARVAL, numeric = is.numeric(right[[p$IDVAR]]))
        } else {
          key_text(left[[m$IDVAR]][ri], numeric = is.numeric(right[[p$IDVAR]]))
        }
        right_idx <- rows_for(right_index, key_val)
        # A GROUP-level relationship (both sides' RELREC row leave USUBJID
        # blank, common when IDVAR/IDVARVAL alone are meant to identify the
        # group) still only ever links records of the SAME subject in
        # practice - RELREC's own IDVAR value (e.g. a shared link-group ID)
        # is not guaranteed unique across different subjects. Confirmed
        # against CORE-000744's real fixture: with no subject constraint,
        # an FA row's FALNKGRP matched an AE row sharing that same numeric
        # AELNKID under a COMPLETELY DIFFERENT USUBJID, fabricating a bogus
        # cross-subject relationship. A record-level partner names its own
        # subject, and the partner record must be that subject's: its
        # IDVARVAL ("FASEQ = 1") is only unique within a subject.
        if ("USUBJID" %in% names(right)) {
          subject <- if (!is_blank(p$USUBJID)) {
            p$USUBJID
          } else if ("USUBJID" %in% names(left)) {
            left$USUBJID[ri]
          } else {
            NA_character_
          }
          if (!is_blank(subject)) {
            right_idx <- right_idx[key_text(right$USUBJID[right_idx]) == key_text(subject)]
          }
        }
        if (by_study && "STUDYID" %in% names(right)) {
          right_idx <- right_idx[key_text(right$STUDYID[right_idx]) == key_text(left$STUDYID[ri])]
        }
        for (rj in right_idx) {
          right_row <- right[rj, ]
          data.table::setnames(right_row, names(right_row), paste0("RELREC.", names(right_row)))
          matched[[length(matched) + 1]] <- cbind(left[ri, ], right_row)
        }
      }
    }
  }

  if (length(matched) == 0) {
    return(list(data = left[0, ], meta = dataset$meta))
  }
  # Unlike the generic Keys-based join (which keeps every row, since a real
  # study should have e.g. a DM record for every USUBJID), a RELREC
  # relationship is itself the thing being checked - a row with NO RELREC
  # partner at all has nothing to compare, and a rule's Check typically has
  # no explicit guard for that (unlike e.g. CORE-000757's own defensive
  # `RELREC.FAOBJ non_empty` condition). Confirmed against CORE-000744's
  # real fixtures: FA records with no RELREC entry at all must never be
  # flagged, but a `not_equal_to` comparison against a genuinely blank
  # comparator is a REAL violation per the reference engine's own truth
  # table ("Populated" target vs "" comparator -> True) - so a left join
  # (keeping unmatched rows with blank joined columns) would wrongly flag
  # them. Dropping unmatched rows entirely (an inner join, matching the
  # reference engine's own default for this join type) is the only way to
  # keep them out of consideration; `.coreval_row_id` still lets any
  # surviving row's violation map back to its correct original Record.
  matched_dt <- data.table::rbindlist(matched, fill = TRUE)
  merged <- matched_dt[order(matched_dt$.coreval_row_id)]
  list(data = merged, meta = dataset$meta)
}

#' Apply all of a rule's Match Datasets joins to a dataset
#' @param dataset The dataset being checked (`list(data, meta)`).
#' @param rule A rule record.
#' @param study Full study object.
#' @param current_domain Domain code of `dataset`.
#' @return `dataset` with every matched dataset's columns joined in.
#' @noRd
apply_match_datasets <- function(dataset, rule, study, current_domain) {
  if (is.null(rule$match_datasets)) {
    return(dataset)
  }
  for (spec in rule$match_datasets) {
    dataset <- apply_match_dataset(dataset, spec, study, current_domain, rule)
  }
  dataset
}

#' Does a Match Datasets spec declare a left join?
#' @param spec One Match Datasets spec.
#' @return A single logical.
#' @noRd
is_left_join <- function(spec) {
  identical(tolower(as.character(spec[["Join Type"]] %||% "")), "left")
}
