#' Normalize a value for a `type_insensitive` comparison (numeric strings
#' compare by value, not by formatting - "200.00" and "200" are equal)
#' @param x A vector.
#' @return A character vector, canonical-numeric where `x` parses as numeric.
#' @noRd
canonicalize_numeric_string <- function(x) {
  x_chr <- trimws(as.character(x))
  num <- suppressWarnings(as.numeric(x_chr))
  # as.character() on a numeric formats each element independently ("200"
  # stays "200", "200.01" stays "200.01") - format() was tried first but
  # rejected: format() aligns decimal places across the WHOLE vector, so
  # c(200, 200.01) becomes c("200.00", "200.01") instead of c("200", "200.01").
  ifelse(is.na(num) | x_chr == "", x_chr, as.character(num))
}

#' Is this operand a set per row (the shape a grouped Operations binding has)?
#' @param x An operand.
#' @return `TRUE` for a list column.
#' @noRd
is_set_valued <- function(x) is.list(x) && !is.data.frame(x)

#' Compare set-valued operands row by row
#'
#' A grouped Operations binding resolves to one SET per row, not one value, so
#' `==` on it raises "comparison of these types is not implemented" and the
#' whole rule stops running. The reference has no such problem: `equal_to` and
#' `not_equal_to` are `apply(axis=1)` over `_check_equality`/`_check_inequality`
#' (dataframe_operators.py:307-395), where a cell holding a Python list is
#' compared with plain `==`, which is ordered element-wise equality. Grouped
#' `distinct` sorts and deduplicates every group (distinct.py's
#' `_apply_dropna_list` is `sorted(x.dropna())` over `drop_duplicates`), so on
#' the operands that actually occur, ordered equality and set equality agree.
#' Ordered is what is written here, because that is what the reference does.
#'
#' Both sides null or empty is FALSE for equality and inequality alike, which
#' is the reference's own truth table (`both_null -> return False` in both
#' helpers), and `pd.isna()` on an empty list is vacuously all-true so an empty
#' set counts as null. The aggregate-provenance exception in the scalar path
#' below is deliberately NOT applied here: it exists for a scalar aggregate
#' that resolved to nothing (CORE-000454) and was measured there.
#'
#' @param eq `TRUE` for equality, `FALSE` for inequality.
#' @return A function of `(target, value, n)` returning a logical vector.
#' @noRd
set_compare <- function(eq) {
  function(target, value, n) {
    as_rows <- function(x) if (is_set_valued(x)) rep_len(x, n) else as.list(rep_len(x, n))
    t_rows <- as_rows(target)
    v_rows <- as_rows(value)
    vapply(seq_len(n), function(i) {
      a <- t_rows[[i]]
      b <- v_rows[[i]]
      a_null <- length(a) == 0 || all(is_blank(a))
      b_null <- length(b) == 0 || all(is_blank(b))
      if (a_null && b_null) {
        return(FALSE)
      }
      same <- identical(as.character(a), as.character(b))
      if (eq) same else !same
    }, logical(1))
  }
}

#' Does a condition compare with a column rather than a literal?
#' @param ctx The operator context.
#' @return A single logical.
#' @noRd
value_is_column <- function(ctx) {
  raw <- ctx$condition$value
  is.character(raw) && length(raw) == 1 && !isTRUE(ctx$condition$value_is_literal) &&
    resolve_var_name(raw, ctx$wildcard) %in% names(ctx$dataset$data)
}

#' Text to compare as 1.0's `type_insensitive: numeric` does
#'
#' `_safe_numeric_cast_sql()` turns what is no number into NULL and compares with
#' `IS DISTINCT FROM`, so two such values are the same: "NEG" equals "POS".
#'
#' @param x An operand.
#' @return A character vector; a blank stays blank.
#' @noRd
numeric_or_null <- function(x) {
  out <- canonicalize_numeric_string(x)
  out[is.na(suppressWarnings(as.numeric(out))) & !is_blank(x)] <- "not a number"
  out
}

#' Write two operands as 1.0's numeric_aware_equals_sql compares them
#'
#' Where both sides of a row are numbers (as its NUMERIC_LITERAL_PATTERN reads
#' them, after trimming), both are written as the same canonical number, so
#' "1.0", " 1" and "01" meet 1. Any other row is left as written and compared
#' as text, untrimmed.
#'
#' @param a,b Character vectors of one length.
#' @return `list(a, b)`.
#' @noRd
numeric_aware_pair <- function(a, b) {
  pattern <- "^[-+]?([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][-+]?[0-9]+)?$"
  as_number <- function(x) {
    t <- trimws(x)
    ifelse(!is.na(t) & grepl(pattern, t), suppressWarnings(as.numeric(t)), NA_real_)
  }
  na <- as_number(a)
  nb <- as_number(b)
  both <- !is.na(na) & !is.na(nb)
  a[both] <- number_text(na[both])
  b[both] <- number_text(nb[both])
  list(a, b)
}

#' Build a scalar/vector comparison operator from a two-argument comparator
#' @param fn Function of `(target, value)` returning a logical vector.
#' @param set_fn Row-wise comparator used when either operand is set-valued.
#' @return An operator function of `ctx`.
#' @noRd
compare_op <- function(fn, set_fn = NULL) {
  function(ctx) {
    if (!ctx$exists || is.null(ctx$value)) {
      return(rep(NA, ctx$n))
    }
    target <- ctx$target
    value <- ctx$value
    if (is_set_valued(target) || is_set_valued(value)) {
      if (is.null(set_fn)) {
        stop("comparison of set-valued operands is not implemented for ",
             ctx$condition$operator, call. = FALSE)
      }
      return(set_fn(target, value, ctx$n))
    }
    # `type_insensitive` means numeric-looking values compare by VALUE, not
    # by formatting - "200.00" and "200" (or the number 200) are equal.
    # Confirmed against CORE-000542's real fixtures: LBSTRESC="200.00"
    # (character) vs LBSTRESN=200 (numeric) must NOT be flagged as
    # not_equal_to, even though they differ as raw strings.
    #
    # CORE 1.0 does this for a text column against a numeric one even when
    # type_insensitive is false: its own CORE-000542 results report "-1.234"
    # against 1 as different, yet leave "1.00" against 1 and "-1.234" against
    # -1.234 unreported. So for a 1.0 rule, a mixed pair compares by value.
    #
    # CORE 1.0 reads the flag differently (equal_to_operator.py): `numeric`
    # casts both sides to numbers, but `true` casts both to TEXT, so "01"
    # differs from 1. Against the column each row names it reads numbers as
    # numbers (below).
    # CDISC's engine has taken `numeric` too, since its 1.0.0
    # (_check_equality): numbers where both sides are, as-is otherwise.
    core1 <- engine_is_core1()
    type_insensitive <- ctx$condition$type_insensitive
    types_differ <- xor(is.numeric(target), is.numeric(value))
    mixed <- core1 && types_differ
    equality <- ctx$condition$operator %in% c("equal_to", "not_equal_to", "equal_to_case_insensitive",
                                              "not_equal_to_case_insensitive")
    no_flag <- !isTRUE(type_insensitive) && !identical(type_insensitive, "numeric")
    # PostgreSQL has no `=` between text and a number, so 1.0 fails on two
    # columns of different types. A literal it coerces, and that compares by value.
    # A text side with no value at all is a column of no known type (a data
    # frame's all-NA column, read in as blank text), not text: refusing it
    # skipped CORE-000362. A transport file's all-blank Char column looks the
    # same by then, and is compared too, where 1.0 would stop.
    text_side <- if (is.numeric(target)) value else target
    if (mixed && equality && no_flag && value_is_column(ctx) && !all(is_blank(text_side))) {
      stop("compares a text column with a numeric one, which CORE 1.0 cannot do", call. = FALSE)
    }
    if (core1 && isTRUE(type_insensitive)) {
      as_text <- function(x) if (is.numeric(x)) target_text(x) else as.character(x)
      target <- as_text(target)
      value <- as_text(value)
      # Against the column each row names, 1.0 compares as numbers where both
      # sides read as one and as text otherwise (numeric_aware_equals_sql in
      # _check_equality_reference, since its December 2026 fixes), so an
      # IDVARVAL of "1.0" or "01" is the parent's AESEQ of 1 there.
      if (isTRUE(ctx$condition$value_is_reference)) {
        both <- numeric_aware_pair(target, value)
        target <- both[[1]]
        value <- both[[2]]
      }
    } else if (core1 && identical(type_insensitive, "numeric")) {
      target <- numeric_or_null(target)
      value <- numeric_or_null(value)
    } else if (isTRUE(type_insensitive) || mixed || identical(type_insensitive, "numeric")) {
      target <- canonicalize_numeric_string(target)
      value <- canonicalize_numeric_string(value)
    }
    result <- fn(target, value)
    # In Python "200" == 200.0 is False, whatever the text says.
    if (!core1 && types_differ && equality && no_flag) {
      result[!is.na(result)] <- fn(0, 1)
    }
    # Clinical-data equality convention, straight from the reference
    # engine's `_check_equality`/`_check_inequality`
    # (check_operators/dataframe_operators.py). Both compute
    # `both_null = is_null_or_empty(comparison) & is_null_or_empty(target)`,
    # return FALSE when that holds, and otherwise fall through to a plain
    # `==` / `!=`. So:
    #
    #   equal_to      either side blank  -> FALSE (never equal)
    #   not_equal_to  both sides blank   -> FALSE (not a difference)
    #   not_equal_to  exactly one blank  -> TRUE  (a real difference)
    #
    # ...with one necessary distinction the truth table doesn't make. A
    # blank COMPARATOR means two different things depending on where it came
    # from:
    #
    #   * a real per-row COLUMN that happens to be blank on this row - a
    #     genuine "populated vs missing" difference, which the reference
    #     flags (CORE-001082: a variable defined in neither the IG nor the
    #     SDTM Model has no library_variable_data_type to compare against,
    #     and the reference reports that as a mismatch).
    #   * an Operations AGGREGATE that resolved to nothing - e.g.
    #     CORE-000454's `$max_ex_exendtc`, a `max_date` over an all-blank
    #     column. Its fixture expects NO violation there: "the aggregate
    #     could not be computed" is not a difference between two values.
    #
    # `is_blank()` cannot tell those apart, so resolve_condition_value()
    # marks the comparator's PROVENANCE as it resolves it, and the
    # comparator half of the truth table is applied only to genuinely
    # per-row comparators. Length was tried as the discriminator first and
    # is wrong: on a single-row dataset a scalar aggregate and a per-row
    # column are both length 1, which silently disabled the rule for exactly
    # the one-row CO/SUPP datasets that need it (CORE-000206).
    #
    # The target half needs no such qualification - CORE-000552/553 pin it:
    # not_equal_to must be TRUE when the target (--STDY/--ENDY) is a genuine
    # per-row blank and the comparator is populated.
    target_blank <- is_blank(ctx$target)
    value_blank <- is_blank(ctx$value)
    value_is_per_row <- isTRUE(attr(ctx$value, "coreval_per_row"))
    is_negation <- startsWith(ctx$condition$operator, "not_")
    if (is_negation) {
      result[target_blank & !value_blank] <- TRUE
      if (value_is_per_row) {
        result[!target_blank & value_blank] <- TRUE
        result[target_blank & value_blank] <- FALSE
      }
    } else {
      result[target_blank] <- FALSE
      if (value_is_per_row) {
        result[value_blank] <- FALSE
      }
    }
    # CORE 1.0's comparison against the column each row names
    # (_check_equality_reference, equal_to_operator.py) has its own table: a
    # row naming no column is FALSE either way, and for not_equal_to a blank
    # target counts as different only from a blank column (its SQL: WHEN the
    # target is empty THEN the column is empty), whatever its docstring says.
    if (core1 && isTRUE(ctx$condition$value_is_reference) &&
        ctx$condition$operator %in% c("equal_to", "not_equal_to")) {
      if (is_negation) {
        result[target_blank] <- value_blank[target_blank]
      }
      no_column <- attr(ctx$value, "coreval_no_column")
      if (!is.null(no_column)) {
        result[no_column] <- FALSE
      }
    }
    result
  }
}

#' Answer "unknown" for a comparison with a column the dataset lacks
#'
#' Unknown, not refused on the spot: CORE-000708 compares --STDY with --ENDY
#' after checking --ENDY is filled in, so on a DS with no DSENDY every row is
#' already out and the rule has a clean answer. Refusing there skipped a rule
#' the reference runs. Where the unknown does decide a row, the rule is
#' refused once it is evaluated (run_rule_on_domain()), and skipped with this
#' reason, rather than letting NA read as "no violation".
#'
#' @param ctx Operator context.
#' @param message Why the comparison cannot be made.
#' @return `rep(NA, ctx$n)`.
#' @noRd
unresolved_comparator <- function(ctx, message) {
  if (is.null(.coreval_env$unresolved)) {
    stop(message, call. = FALSE)
  }
  .coreval_env$unresolved <- c(.coreval_env$unresolved, message)
  rep(NA, ctx$n)
}

#' Build an ordinal (`<`/`<=`/`>`/`>=`) comparison operator
#'
#' Both sides are compared as NUMBERS, always, as the reference compares them
#' (`pd.to_numeric(errors = "coerce")`, dataframe_operators.py): a value that
#' is not a number is not less than anything, so that row is FALSE.
#'
#' This used to fall back to comparing as text whenever one value in the column
#' was not a number, and both directions of that were wrong. One "BLQ" in
#' PCORRES turned every comparison in the column into a text comparison, where
#' "9" < "10" is FALSE, so CORE-000722 lost every real finding. And text rows
#' were compared as text, so "150" < "LOW" came out TRUE and CORE-000698
#' reported a target below a minimum that was not a number.
#'
#' A single text literal that is not a number is refused, not compared: it is
#' the name of a column the dataset does not have (CORE-000722 on a PC without
#' PCLLOQ compared each result with the word "PCLLOQ"), and the reference fails
#' on it the same way.
#'
#' @param fn Function of `(target, value)` returning a logical vector.
#' @return An operator function of `ctx`.
#' @noRd
ordinal_compare_op <- function(fn) {
  function(ctx) {
    if (!ctx$exists || is.null(ctx$value)) {
      return(rep(NA, ctx$n))
    }
    target <- ctx$target
    value <- ctx$value
    # An ordinal comparison against a SET has no meaning, and R will not say
    # so: `list(c("1","2"), c("3")) < "2"` does not raise, it deparses each
    # element and compares `c("1", "2")` as a string, answering FALSE FALSE.
    # That is an answer nobody can tell from a correct one. Refuse instead,
    # which check_study() records as a SKIPPED row naming the operator.
    if (is_set_valued(target) || is_set_valued(value)) {
      stop("comparison of set-valued operands is not implemented for ",
           ctx$condition$operator, call. = FALSE)
    }
    as_number <- function(x) {
      if (is.numeric(x)) as.double(x) else suppressWarnings(as.numeric(trimws(as.character(x))))
    }
    target_num <- as_number(target)
    value_num <- as_number(value)
    if (length(value) == 1L && is.character(value) && !is_blank(value) && is.na(value_num)) {
      return(unresolved_comparator(ctx, paste0(
        ctx$condition$operator, " compares with '", value, "', which is neither a ",
        "number nor a column of this dataset"
      )))
    }
    result <- rep_len(fn(target_num, value_num), ctx$n)
    result[is.na(result)] <- FALSE
    result
  }
}

# Operators: equal_to / not_equal_to / less_than / less_than_or_equal_to /
# greater_than / greater_than_or_equal_to, and case-insensitive equality variants
register_operator("equal_to", compare_op(function(t, v) t == v, set_compare(TRUE)))
register_operator("not_equal_to", compare_op(function(t, v) t != v, set_compare(FALSE)))
register_operator("less_than", ordinal_compare_op(function(t, v) t < v))
register_operator("less_than_or_equal_to", ordinal_compare_op(function(t, v) t <= v))
register_operator("greater_than", ordinal_compare_op(function(t, v) t > v))
register_operator("greater_than_or_equal_to", ordinal_compare_op(function(t, v) t >= v))
register_operator("equal_to_case_insensitive", compare_op(function(t, v) toupper(t) == toupper(v)))
register_operator("not_equal_to_case_insensitive", compare_op(function(t, v) toupper(t) != toupper(v)))
# Which of these ever meets a set, across the 1054-rule build: `not_equal_to`
# on exactly one rule (CORE-000877, two grouped `distinct` operations compared
# against each other), and `equal_to`, the case-insensitive pair and every
# ordinal operator on none. So `set_compare(TRUE)` is not exercised by any rule
# today; it is here because the reference computes equality and inequality from
# one shared helper pair, inverting a single line
# (dataframe_operators.py:189-303), and splitting them would be the invention.
# The ordinal and case-insensitive operators get no set_fn: there is nothing to
# measure a semantics for them against, and guessing one is how a check comes
# to quietly answer something plausible. They refuse.
