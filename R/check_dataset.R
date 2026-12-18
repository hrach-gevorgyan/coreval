# Quick check of a SINGLE dataset, for the person writing the code that
# produces it - as opposed to check_study(), which needs the whole folder.
#
# The honest part of this file is assert_referenced_domains_available(). A
# rule that joins another domain, or reads a value out of one, cannot be
# answered from one dataset alone, and evaluating it anyway would compare
# against columns that are simply absent - manufacturing findings out of
# missing input, exactly what read_study()/evaluate_rule()'s other guards
# exist to prevent. Those rules are SKIPPED, with a reason naming the domain
# that would have been needed.

#' Domains a rule needs besides the one being checked
#'
#' Three shapes name another dataset, and they resolve differently:
#'
#' * A `Match Datasets` `Name` such as `"SV"` - that domain, literally.
#' * A `"SUPP--"`/`"SQ--"` template - this domain's supplemental dataset. Note
#'   the `--` is a SUFFIX here, so `apply_match_dataset()` expands it with
#'   `sub("--$", ...)`, not with `resolve_var_name()`, which handles the
#'   leading-`--` variable-name form. Using the wrong one leaves the literal
#'   text `"SUPP--"` looking like a domain of that name.
#' * A `Child: TRUE` spec, which names the CHILD - the dataset being checked -
#'   and joins each row to the parent named in its own `RDOMAIN` column. The
#'   dependency is therefore in the DATA, not the rule, so it is read from
#'   `RDOMAIN` when the dataset is available.
#'
#' An `Operations` block's `domain` is the fourth, and is literal.
#'
#' @param rule A rule record.
#' @param domain The domain being checked, used to expand templates.
#' @param dataset Optional dataset entry, needed only to resolve a `Child`
#'   spec's parent domains from `RDOMAIN`.
#' @param child Whether to include a `Child` spec's parent domains. `TRUE`
#'   when checking one dataset, where every other domain is unsupplied rather
#'   than absent, so a CORE 1.0 `distinct` over one is needed too.
#' @return An upper-case character vector of other domains, possibly empty.
#' @noRd
rule_external_domains <- function(rule, domain, dataset = NULL, child = TRUE) {
  named <- character(0)
  core1 <- identical(rule$source, "core_contributor")
  # "SUPP--" read against a SUPP dataset names that dataset itself, as
  # compute_operation() reads it: CORE-000712 on SUPPAE asked for
  # "SUPPSUPPAE" and was refused for lacking it.
  resolve_template <- function(x) {
    if (!grepl("--", x, fixed = TRUE)) {
      return(x)
    }
    if (grepl(paste0("^", sub("--", ".*", toupper(x), fixed = TRUE), "$"), toupper(domain))) {
      return(domain)
    }
    sub("--$", dataset_wildcard(dataset, domain), x)
  }

  for (spec in rule$match_datasets %||% list()) {
    name <- if (is.null(spec$Name)) NA_character_ else as.character(spec$Name)
    if (isTRUE(spec$Child)) {
      if (!child) {
        next
      }
      rdomain <- if (is.null(dataset)) NULL else dataset$data$RDOMAIN
      named <- c(named, if (is.null(rdomain)) {
        # No data to look in: the parent is genuinely unknown rather than
        # absent, and saying so beats inventing a domain name.
        "the parent domain named in RDOMAIN"
      } else {
        unique(rdomain[!is.na(rdomain) & nzchar(rdomain)])
      })
      next
    }
    # A left join's partner is optional: its rules say what an absent one
    # means. So, for a CORE 1.0 rule, is a SUPP-- join: 1.0 checks the parent
    # as it is without one (see apply_match_dataset()).
    if (is.na(name) || is_left_join(spec) || (core1 && grepl("^(SUPP|SQ)", toupper(name)))) {
      next
    }
    named <- c(named, resolve_template(name))
  }

  for (op in rule$operations %||% list()) {
    # Exact: `op$domain` also matched `domain_class` (CORE-002056).
    op_domain <- op[["domain", exact = TRUE]]
    if (is.null(op_domain)) {
      next
    }
    # One of 1.0's own reference tables, bundled or refused at evaluation
    # with its own reason; and, in a whole study, a 1.0 `distinct` over a
    # missing domain is an empty set, not a missing input (see
    # compute_operation()). Checking one dataset, the domain was not
    # supplied rather than absent: answered with an empty set, CORE-000172
    # reported every record of a lone AE for a STUDYID "not in DM".
    if (tolower(op_domain) %in% c(names(.coreval_env$core1_reference), core1_static_tables) ||
        (core1 && identical(op$operator, "distinct") && !child)) {
      next
    }
    named <- c(named, resolve_template(as.character(op_domain)))
  }

  named <- named[!is.na(named) & nzchar(named)]
  if (length(named) == 0) {
    return(character(0))
  }
  setdiff(unique(toupper(named)), toupper(domain))
}

#' The domains a rule needs that the study does not contain
#'
#' A rule that joins another dataset, or computes a value over one, cannot be
#' answered without it. Evaluated anyway, the joined columns do not exist and
#' the rule compares against their names as text: CORE-000034, with no DM,
#' reported both death records in DS for not matching the word "DTHDTC". An
#' Operations block over a missing TV answered "no violation" for every row.
#' The reference skips such a rule ("operation domain not found", or the
#' column it needed was not found), and so does this package, with a reason.
#'
#' For a single dataset every cross-domain rule is refused this way, including
#' a `Child` join whose parent is named in the data. For a whole study the
#' `Child` parent is left out (`child = FALSE`): a SUPP or RELREC row pointing
#' at a dataset the study lacks is exactly what CORE-000206 exists to report.
#'
#' A split dataset (LB1, LB2) counts as its domain (LB).
#'
#' @param rule A rule record.
#' @param study The study object.
#' @param domain The domain being checked.
#' @param child Whether a `Child` join's parent domains are required.
#' @return The domains the rule needs that `study` does not have, possibly empty.
#' @noRd
missing_referenced_domains <- function(rule, study, domain, child = TRUE) {
  needed <- rule_external_domains(rule, domain, study$datasets[[domain]], child = child)
  have <- toupper(names(study$datasets))
  have <- c(have, vapply(names(study$datasets), function(k) {
    dataset_unsplit_name(study$datasets[[k]], k)
  }, character(1), USE.NAMES = FALSE))
  setdiff(needed, have)
}

#' Read a single dataset file into the internal representation
#' @param path Path to one `.xpt`, `.sas7bdat` or `.csv` file.
#' @return `list(data, meta, label)`, see [read_study()].
#' @noRd
read_one_dataset_file <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("xpt", "sas7bdat")) {
    return(build_dataset_from_data_frame(read_sas_file(path)))
  }
  if (ext == "csv") {
    # A bare CSV declares no types, unlike an XPT (which carries its own) or a
    # CORE test case (which ships `_variables.csv`). Inference is the only
    # option here. A value with a leading zero ("007") is kept as text: read
    # as the number 7 it lost its zeros, and CORE-001082 then reported SUBJID
    # as numeric where the data is not. A column of plain numbers still reads
    # as numeric, so an identifier written "1001" is a number here. Prefer
    # .xpt when the distinction matters.
    return(build_dataset_from_data_frame(read_csv_dataset(path)))
  }
  stop(
    "don't know how to read '", basename(path),
    "': expected a .xpt, .sas7bdat or .csv file",
    call. = FALSE
  )
}

#' Read one bare CSV dataset, refusing one that could not be read whole
#'
#' Ways a CSV went wrong without stopping the check:
#'
#' - An empty file became a dataset with no columns, and rules ran against it.
#' - A row with too few values made `fread` stop there with only a warning, so
#'   the rows after it were never checked.
#' - A numeric column written by `write.csv()` holds the text `NA` for a
#'   missing value, and was read as a text column.
#' - `fread` turns ISO 8601 dates into R dates. Rules compare the text an SDTM
#'   date is written as, and read back as a date that text changes
#'   (`2014-01-02T10:00` loses its `T`), so the same DM gave several times the
#'   findings from a CSV that it gave from the data frame it was written from.
#'   Such columns are read again as the text in the file.
#'
#' The result goes through the same clean-up as every other reader, which the
#' CSV path used to skip, so text in the Windows encoding is repaired here too.
#'
#' @param path A `.csv` file.
#' @return A data.table.
#' @noRd
read_csv_dataset <- function(path) {
  name <- basename(path)
  # A file of nothing but blank lines is empty too; fread's own message for
  # it did not name the file.
  if (isTRUE(file.size(path) == 0) ||
      !any(grepl("[^ \t\r]", readLines(path, n = 50L, warn = FALSE), useBytes = TRUE))) {
    stop("'", name, "' is empty, so there is no dataset in it to check.",
         call. = FALSE)
  }
  # Protections build_dataset_from_csv() also has, which explains them:
  # header = TRUE stops a row with an extra field turning the header into
  # data, and a comma in the header line fixes the separator, since trailing
  # spaces inside fields can make fread choose whitespace. A file without one
  # (semicolons, as some spreadsheets write) is still detected. Unlike a test
  # case, a row with the wrong number of values is refused rather than padded:
  # there is no telling which value is missing.
  header_line <- readLines(path, n = 1L, warn = FALSE)
  # A tab in the header means a tab-separated file, whatever else it holds.
  sep <- if (length(header_line) == 1 && grepl(",", header_line, fixed = TRUE, useBytes = TRUE) &&
             !grepl("\t", header_line, fixed = TRUE, useBytes = TRUE)) "," else "auto"
  # A header with no separator at all is a single column. Left to fread, the
  # spaces in "HEAD ACHE" made it choose a space, and the header and the first
  # record were lost.
  if (length(header_line) == 1 && !grepl("[,;\t|]", header_line, useBytes = TRUE)) {
    sep <- ","
  }
  read <- function(...) {
    # Noted and raised once fread has returned: stopping inside its warning
    # leaves fread's own state half torn down for the next call.
    stopped <- NULL
    dt <- withCallingHandlers(
      data.table::fread(path, na.strings = character(0), strip.white = FALSE,
                        header = TRUE, sep = sep, keepLeadingZeros = TRUE, ...),
      warning = function(w) {
        # "Discarded single-line footer" is a short LAST row, dropped without
        # an error: a record lost as quietly as a short row anywhere else.
        if (grepl("Stopped early|Discarded single-line footer", conditionMessage(w))) {
          stopped <<- sub("[.] Consider.*$", "", conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      }
    )
    if (!is.null(stopped)) {
      stop("could not read all of '", name, "': a row has a different number ",
           "of values from the header (", stopped, "). Nothing was checked.",
           call. = FALSE)
    }
    dt
  }
  dt <- read()
  # A column fread read as numbers stays text when any value carries a space
  # around it: " 5" is text in a study, and CORE-000867 is the rule that looks
  # for exactly that. data.table 1.18.6 kept a quoted " 5" as text but read an
  # unquoted one as 5; its next release reads both as 5.
  numeric_cols <- names(dt)[vapply(dt, is.numeric, logical(1))]
  if (length(numeric_cols) > 0) {
    text <- read(select = numeric_cols, colClasses = "character")
    for (v in numeric_cols) {
      x <- text[[v]]
      if (any(!is.na(x) & x != trimws(x))) {
        data.table::set(dt, j = v, value = x)
      }
    }
  }
  # More values on every row than the header names: fread invents a name for
  # the extra column rather than stopping, but the values belong to no
  # variable, and which variable each was meant for cannot be known.
  # Counted by separators, not by strsplit(), which drops an empty last
  # field: a header ending in a comma, as some spreadsheets write, names one
  # more (empty) column than strsplit() reports.
  header_fields <- lengths(gregexpr(",", header_line, fixed = TRUE, useBytes = TRUE)) + 1L
  if (sep == "," && ncol(dt) > header_fields) {
    stop("could not read all of '", name, "': some rows have more values than the header ",
         "names (", header_fields, "), so there is no telling which variable each ",
         "belongs to. Nothing was checked.", call. = FALSE)
  }
  repair_doubled_quotes(dt, path)
  # A stray space in the header is not part of the name; see
  # build_dataset_from_csv().
  trimmed <- trimws(names(dt))
  if (!identical(trimmed, names(dt)) && !anyDuplicated(trimmed)) {
    data.table::setnames(dt, trimmed)
  }
  dated <- names(dt)[vapply(dt, function(col) {
    inherits(col, c("Date", "POSIXt", "ITime"))
  }, logical(1))]
  if (length(dated) > 0) {
    text <- read(select = dated, colClasses = "character")
    for (v in dated) {
      data.table::set(dt, j = v, value = text[[v]])
    }
  }
  # R's write.csv() writes a missing number as the text NA, and reading
  # "NA" as a value (rightly, for text: it can be real data) turned a numeric
  # column with gaps into text. A blank DMDY then read as filled in, and
  # CORE-000354 reported every such record. A column holding nothing but
  # numbers, blanks and NA is a numeric column with missing values.
  for (v in names(dt)[vapply(dt, is.character, logical(1))]) {
    x <- dt[[v]]
    gap <- x %in% c("", "NA")
    if (all(gap)) next
    # Plain decimal numbers only. as.numeric() also takes " 5", "0x1A" and
    # "Inf": a text value with a leading space read as the number 5, and the
    # rule about leading spaces (CORE-000867) never saw it.
    plain <- grepl("^[-+]?([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][-+]?[0-9]+)?$", x[!gap], useBytes = TRUE)
    # And not "007": fread kept that as text (keepLeadingZeros), and turning
    # it into 7 here would lose the zeros it kept.
    zeros <- any(grepl("^[-+]?0[0-9]", x[!gap], useBytes = TRUE))
    num <- if (all(plain) && !zeros) suppressWarnings(as.numeric(x[!gap])) else NA_real_
    if (!anyNA(num)) {
      out <- rep(NA_real_, length(x))
      out[!gap] <- num
      data.table::set(dt, j = v, value = out)
    }
  }
  dt
}

#' Work out which domain a dataset is
#' @param dataset A dataset entry.
#' @param path Optional source path, used when there is no usable `DOMAIN` column.
#' @return A two-or-more character domain code, or `NULL` if undeterminable.
#' @noRd
infer_domain <- function(dataset, path = NULL) {
  # The DOMAIN column is the authority, not the file name: a split dataset
  # lives in ae1.xpt / ae2.xpt but still carries DOMAIN == "AE", and that is
  # the code the rules are written against.
  # Found whatever its case: a DOMAIN column named `domain`, as dplyr pipelines
  # and name repair leave it, was "no single DOMAIN value".
  domain_col <- names(dataset$data)[toupper(names(dataset$data)) == "DOMAIN"]
  col <- if (length(domain_col) == 1) dataset$data[[domain_col]] else NULL
  has_domain_column <- !is.null(col)
  if (has_domain_column) {
    # Trailing blanks are everywhere in SAS-derived data, and an untrimmed
    # "AE " is not the domain "AE": it silently scoped to a domain of that
    # name, ran a different set of rules, and reported a different number of
    # findings with no warning at all.
    values <- trimws(as.character(col))
    values <- unique(values[!is.na(values) & nzchar(values)])
    if (length(values) == 1) {
      return(toupper(values))
    }
    if (length(values) > 1) {
      stop(
        "DOMAIN holds more than one value (", paste(sort(values), collapse = ", "),
        ") - pass domain= to say which one to check, or split the data first",
        call. = FALSE
      )
    }
  }
  if (!is.null(path)) {
    return(toupper(tools::file_path_sans_ext(basename(path))))
  }
  # Say which of the two situations this actually is. "no single DOMAIN value"
  # reads as "your DOMAIN column is inconsistent" to someone whose column is
  # simply empty, or whose dataset has no rows yet.
  if (has_domain_column) {
    stop(
      if (nrow(dataset$data) == 0) {
        "this dataset has no rows, so the DOMAIN column is empty - "
      } else {
        "every value in the DOMAIN column is blank - "
      },
      "pass domain= to say what this is, e.g. domain = \"AE\"",
      call. = FALSE
    )
  }
  NULL
}

#' Check one dataset, without needing a study folder
#'
#' For when you are writing the code that builds a domain and want to know
#' what is wrong with it right now. Give it the data frame you already have
#' open, or the path to a single file.
#'
#' @section What it cannot check on its own:
#' Plenty of CDISC rules compare one dataset against another - an adverse event
#' date against the subject's reference dates in `DM`, a visit against the trial
#' design. Hand over a single dataset and those questions cannot be answered.
#'
#' coreval does not guess. Those rules are skipped, and `$skipped` names the
#' dataset each one wanted. Running them anyway would compare your data against
#' columns that are not there and report problems that do not exist.
#'
#' Most rules still run on a single dataset. But the ones that cannot are the
#' cross-dataset checks, which are often the ones that matter.
#'
#' **So a short `$findings` table here does not mean the data is clean.** It is
#' a quick first pass, not a verdict. Run [check_study()] on the whole folder
#' before drawing conclusions.
#'
#' @param x A data frame (or [data.table::data.table()]), or the path to one
#'   `.xpt`, `.sas7bdat` or `.csv` file. A CSV file records no types, so each
#'   column's is guessed: one of plain numbers is read as numeric, and a value
#'   with a leading zero such as `"007"` stays text. An identifier written as
#'   a plain number can then be reported as the wrong type; an `.xpt` file
#'   carries the types it was written with.
#' @param domain Two-letter domain code, e.g. `"AE"`. Left as `NULL`, coreval
#'   takes it from your `DOMAIN` column, or the file name if there isn't one.
#'   For one file of a split dataset with no `DOMAIN` column, such as
#'   `ae1.xpt`, set it yourself.
#' @param standard Required. The standard the data follows, e.g. `"SDTMIG"`,
#'   `"SENDIG"` or `"TIG"`. Only that standard's rules run: a SENDIG rule has
#'   nothing to say about an SDTM study. The report says how many rules were
#'   set aside.
#' @param version The standard's version, e.g. `"3-4"`. A version older than
#'   any the rules are written for is checked against the oldest that has
#'   rules, and the report says so.
#' @param substandard For `standard = "TIG"` only, and required there:
#'   whether the tobacco study is `"SDTM"` (clinical), `"SEND"` (nonclinical)
#'   or `"ADaM"`. A TIG rule's use case covers different datasets in each, so
#'   CDISC's engine will not check a TIG study without it, and neither will
#'   coreval.
#' @param use_case Optional use case (e.g. `"INDH"`), as in [list_rules()].
#' @param max_records Most records to keep per rule, default 1000. A rule that
#'   flags every row of a large dataset would otherwise produce more findings
#'   than anyone can read or Excel can hold. The true count is kept in
#'   `truncated`. Use `Inf` for every record.
#' @param ct_package Which CDISC Controlled Terminology package the study
#'   follows, e.g. `"sdtmct-2026-03-27"`. Rules that ask whether a value is a
#'   legal term need this, and are skipped with a reason without it - coreval
#'   will not pick a version for you, because terminology changes between
#'   releases and judging a study against one it never declared would both
#'   invent violations and hide real ones. Every package CDISC's engine carries,
#'   from 2014 on, is bundled; `list_ct_packages()` shows them.
#' @param include_deprecated Also run retired rules: those CDISC has
#'   deprecated, and, for an SDTM study, CDISC's SDTM rules that CORE 1.0 no
#'   longer carries. `FALSE` by default: a retired rule has a current
#'   replacement, so running both can report the same defect twice.
#' @return An object of class `coreval_result`: a list of the three tables
#'   `findings`, `skipped` and `truncated`, the same shape [check_study()]
#'   returns, so [write_findings()] and [filter_findings()] work on it
#'   unchanged. Because it has a class, typing the result's name prints a
#'   readable report rather than dumping the list.
#'
#'   `skipped` carries a `reason` for every rule that did not run - a dataset
#'   you did not supply, a missing Define-XML, or, for the rules that ask
#'   whether a value is an allowed term, CDISC's controlled terminology if
#'   you did not say which package the study follows - see `ct_package`. Nothing skipped is ever counted as a pass.
#'
#'   Provenance rides along as attributes: `checks_run` (how many rules were
#'   evaluated), `domains`, and `excluded_by_standard` (how many rules the
#'   `standard`/`version` filter set aside). [write_findings()] writes these
#'   into the file it saves.
#' @examples
#' ae <- data.frame(
#'   STUDYID = "S1", DOMAIN = "AE", USUBJID = c("01", "01"),
#'   AESEQ = c(1, 2), AETERM = c("Headache", "Rash"),
#'   AESTDTC = c("2024-01-10", "2024-02-30") # 30 February is not a date
#' )
#' result <- check_dataset(ae, standard = "SDTMIG")
#' result$findings[result$findings$Value == "2024-02-30", ]
#'
#' # Always look at what could not run:
#' nrow(result$skipped)
#' @seealso [check_study()] to check a whole study folder.
#' @export
check_dataset <- function(x, domain = NULL, standard = NULL, version = NULL,
                          use_case = NULL, max_records = 1000,
                          include_deprecated = FALSE, ct_package = NULL,
                          substandard = NULL) {
  refuse_standard_as_domain(domain)
  substandard <- validate_substandard(standard, substandard)
  old_sub <- .coreval_env$substandard
  .coreval_env$substandard <- substandard
  on.exit(.coreval_env$substandard <- old_sub, add = TRUE)
  older <- older_version(standard, version)
  if (!is.null(older)) version <- older$version
  validate_check_args(standard, version, domain, max_records,
                      use_case = use_case, include_deprecated = include_deprecated)
  require_standard(standard)
  path <- NULL
  if (is.character(x)) {
    if (length(x) != 1) {
      stop("x must be a single file path, or a data frame", call. = FALSE)
    }
    if (!file.exists(x)) {
      stop("file not found: ", x, call. = FALSE)
    }
    if (dir.exists(x)) {
      stop(
        # check_study() takes the folder directly now; telling people to call
        # read_study() first is advice from before that simplification.
        "'", x, "' is a folder - use check_study() for a whole study",
        call. = FALSE
      )
    }
    path <- x
    dataset <- read_one_dataset_file(x)
  } else if (is.data.frame(x)) {
    # With no columns every check "ran" on nothing, and it looked checked.
    if (ncol(x) == 0) {
      stop("x has no columns, so there is nothing to check", call. = FALSE)
    }
    # Lower-case names are how an R pipeline often leaves them. The value rules
    # read them whatever their case, but the variable-name rules called every
    # one of them "not allowed". In a data frame the casing is checked once,
    # here, and the content checked as the upper-case names a submission uses.
    # A file's names are what was submitted, and are left as they are.
    lower <- names(x) != toupper(names(x))
    if (any(lower) && !anyDuplicated(toupper(names(x)))) {
      warning(sum(lower), " column name", if (sum(lower) > 1) "s are" else " is",
              " not upper case (", paste(utils::head(names(x)[lower], 4), collapse = ", "),
              if (sum(lower) > 4) ", ..." else "", "); checked as upper case. ",
              "A submission needs them upper case.", call. = FALSE)
      x <- as.data.frame(x)
      names(x) <- toupper(names(x))
    }
    dataset <- build_dataset_from_data_frame(x)
  } else {
    stop("x must be a data frame, or a path to one dataset file", call. = FALSE)
  }

  if (is.null(domain)) {
    domain <- infer_domain(dataset, path)
  }
  if (is.null(domain) || !nzchar(domain)) {
    stop(
      "can't tell which domain this is: the data has no single DOMAIN value ",
      "and there is no file name to fall back on - pass domain=, e.g. domain = \"AE\"",
      call. = FALSE
    )
  }
  domain <- toupper(domain)
  # A domain that contradicts the data's own DOMAIN column ran AE's rules over
  # a DM and none of DM's, without a word. Refused: there is no telling which
  # of the two is right. A split part (LB1, LBCH) starts with its domain.
  declared <- unique(dataset$data$DOMAIN)
  declared <- toupper(declared[!is.na(declared) & nzchar(declared)])
  if (length(declared) == 1 && !startsWith(domain, declared) && !startsWith(declared, domain)) {
    stop("domain = \"", domain, "\" but the DOMAIN column says ", declared,
         ". Leave domain unset, or correct the data.", call. = FALSE)
  }

  study <- list(
    datasets = stats::setNames(list(dataset), domain),
    define = NULL,
    ct = NULL,
    ct_package = if (is.null(ct_package)) NULL else validate_ct_package(ct_package, standard, substandard),
    standard = list(
      product = if (is.null(standard)) NA_character_ else toupper(standard),
      version = if (is.null(version)) NA_character_ else version
    ),
    version_note = older$note
  )
  # A domain the standard does not define, and which is not a sponsor's own
  # (X-, Y-, Z-), a supplemental qualifier or an associated-persons dataset,
  # is most likely a typo: "DMX" ran only the rules for every domain, quietly.
  family <- library_rows(.coreval_env$library_variables, study)$domain
  known <- toupper(unique(c(family, .coreval_env$domain_classes$domain)))
  base <- sub("[0-9]+$", "", domain)
  if (length(family) > 0 && !base %in% known && !substr(base, 1, 2) %in% known &&
      !grepl("^(X|Y|Z|SUPP|SQ|AP)", base)) {
    warning("'", domain, "' is not a domain of ", study$standard$product,
            "; only the rules that apply to every domain ran. Check the name.",
            call. = FALSE)
  }
  if (is.null(study$ct_package) && identical(domain, "TS")) {
    study$ct_package <- ct_package_from_ts(study)
  }
  run_checks(
    study,
    use_case = use_case, require_referenced_domains = TRUE,
    max_records = max_records, include_deprecated = include_deprecated
  )
}
