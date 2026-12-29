# Made by data-raw/tables.mjs from Substance's src/lib/rTables.ts. Don't edit.
local({
  MARK <- "\035"
  MAX_COLS <- 20L
  MAX_CHARS <- 40000L
  "%||%" <- function(x, y) if (is.null(x)) y else x

  # --- JSON -------------------------------------------------------------------

  escape <- function(s) {
    s <- iconv(enc2utf8(as.character(s)), "UTF-8", "UTF-8", sub = "?")
    s[is.na(s)] <- ""
    s <- gsub("\\", "\\\\", s, fixed = TRUE)
    s <- gsub("\"", "\\\"", s, fixed = TRUE)
    s <- gsub("\n", "\\n", s, fixed = TRUE)
    # Plain ASCII, so that no locale can change it on the way.
    odd <- grepl("[^ -~]", s, useBytes = TRUE)
    s[odd] <- vapply(s[odd], function(one) {
      code <- utf8ToInt(one)
      big <- code > 0xFFFF
      out <- ifelse(code < 32 | code == 127, " ",
        ifelse(code < 127, vapply(code, function(k) if (k > 0 && k < 128) intToUtf8(k) else "", ""),
          sprintf("\\u%04x", as.integer(code))))
      if (any(big)) {
        k <- code[big] - 0x10000
        out[big] <- sprintf("\\u%04x\\u%04x", as.integer(0xD800 + k %/% 1024), as.integer(0xDC00 + k %% 1024))
      }
      paste(out, collapse = "")
    }, "", USE.NAMES = FALSE)
    paste0("\"", s, "\"")
  }
  json <- function(x) {
    if (is.list(x)) {
      parts <- vapply(x, json, "")
      if (is.null(names(x))) paste0("[", paste(parts, collapse = ","), "]")
      else paste0("{", paste0(escape(names(x)), ":", parts, collapse = ","), "}")
    } else if (is.logical(x)) (if (isTRUE(x)) "true" else "false")
    else if (is.numeric(x)) format(x, scientific = FALSE)
    else escape(x)
  }
  # NULLs out of a list, so optional parts can be written inline.
  some <- function(...) Filter(Negate(is.null), list(...))

  emit <- function(table) {
    rows <- table$rows
    total <- length(rows)
    repeat {
      line <- json(table)
      if (nchar(line) <= MAX_CHARS || length(table$rows) <= 1) break
      keep <- max(1L, floor(length(table$rows) * min(0.9, MAX_CHARS / nchar(line))))
      table$rows <- rows[seq_len(keep)]
      table$more <- sprintf("The first %d rows: the rest is too much to show.", keep)
    }
    if (nchar(line) > MAX_CHARS) return(FALSE)
    cat(MARK, line, "\n", sep = "")
    TRUE
  }

  # --- Numbers ----------------------------------------------------------------

  commas <- function(x, digits) {
    big <- if (any(abs(x) >= 10000, na.rm = TRUE)) "," else ""
    formatC(x, format = "f", digits = digits, big.mark = big)
  }
  plain_zero <- function(s) sub("^-(0(\\.0+)?)$", "\\1", s)

  # One number on its own, to three significant digits.
  number <- function(x) {
    if (length(x) != 1 || is.na(x)) return("NA")
    if (!is.finite(x)) return(as.character(x))
    a <- abs(x)
    if (a == 0) return("0")
    if (a >= 1e15 || a < 1e-4) return(formatC(x, format = "e", digits = 2))
    if (x == round(x)) return(commas(x, 0))
    commas(x, max(0, 2 - floor(log10(a))))
  }
  p_value <- function(p) {
    out <- formatC(p, format = "f", digits = 3)
    out[!is.na(p) & p < 0.001] <- "<0.001"
    out[is.na(p)] <- ""
    out
  }
  p_equals <- function(p) if (is.na(p)) "" else if (p < 0.001) "p < 0.001" else paste("p =", p_value(p))

  # A column of numbers: one number of decimals, enough for three significant
  # digits of the larger ones and no more than the values have.
  number_column <- function(x, id = FALSE, digits = NULL) {
    ok <- is.finite(x)
    if (!any(ok)) return(as.character(x))
    v <- x[ok]
    top <- max(abs(v))
    small <- min(abs(v[v != 0]), Inf)
    if (top >= 1e15 || (top > 0 && top < 1e-4)) {
      out <- formatC(x, format = "e", digits = 2)
    } else {
      sig <- if (is.null(digits)) 3 else digits
      want <- if (top == 0) 0 else max(0, sig - 1 - floor(log10(top)))
      if (is.null(digits) && top < 10000) want <- max(want, 1)
      if (is.null(digits) && small < 1 && top < 1000) want <- max(want, 2)
      if (is.null(digits) && is.finite(small) && top < 1) want <- max(want, min(4, 1 - floor(log10(small))))
      d <- 0
      while (d < want && any(abs(v - round(v, d)) > 1e-9 * pmax(1, abs(v)))) d <- d + 1
      out <- if (id) formatC(x, format = "f", digits = d) else commas(x, d)
      out <- plain_zero(out)
      # Values too small for the column's decimals.
      lost <- ok & x != 0 & round(x, d) == 0
      out[lost] <- vapply(signif(x[lost], 2), function(k)
        if (abs(k) < 1e-4) formatC(k, format = "e", digits = 1) else format(k, scientific = FALSE), "")
    }
    out[is.nan(x)] <- "NaN"
    out[!is.na(x) & is.infinite(x)] <- as.character(x[!is.na(x) & is.infinite(x)])
    out
  }

  P_NAME <- "^(p|p[._ ]?val(ue)?s?|p[._]adj(usted)?|adj[._]p[._]val(ue)?|padj|q[._]?value|Pr\\(.*\\))$"
  ID_NAME <- "(^|[._ ])(id|year|code|zip|postcode|key)s?$"

  # Numbers that a package already wrote as text, such as " 26.7" or "<0.001".
  numerals <- function(s, name = "") {
    s <- trimws(s[!is.na(s)]); s <- s[nzchar(s)]
    length(s) > 0 && !grepl(ID_NAME, name, ignore.case = TRUE) &&
      all(s %in% c("NA", "NaN", "Inf", "-Inf") | grepl("^([-+<>=]|\u2212)? ?(\\.?[0-9])[0-9.,]*(e[-+]?[0-9]+)?%?$|^\\[[-0-9., ]+\\]$", s)) && any(grepl("[0-9]", s))
  }

  column <- function(v, name, digits = NULL) {
    align <- "l"
    missing <- rep(FALSE, length(v))
    if (is.list(v)) {
      out <- vapply(v, function(e) {
        if (is.null(e)) "" else if (is.atomic(e) && length(e) <= 5) paste(trimws(format(e)), collapse = ", ")
        else if (!is.null(dim(e))) sprintf("<%s, %s>", class(e)[1], paste(dim(e), collapse = " \u00d7 "))
        else sprintf("<%s, %d>", class(e)[1], length(e))
      }, "")
    } else {
      missing <- is.na(v) & !(is.numeric(v) & is.nan(v))
      if (is.numeric(v) && !is.object(v)) {
        align <- "r"
        x <- as.numeric(v)
        ps <- x[!is.na(x)]
        out <- if (grepl(P_NAME, name, ignore.case = TRUE) && all(ps >= 0 & ps <= 1)) p_value(x)
          else number_column(x, grepl(ID_NAME, name, ignore.case = TRUE), digits)
      } else if (is.character(v) || is.factor(v)) {
        out <- as.character(v)
        if (is.character(v) && numerals(v, name)) { out <- trimws(out); align <- "r" }
      } else if (is.logical(v)) {
        out <- ifelse(v, "TRUE", "FALSE")
      } else {
        out <- trimws(format(v))
        if (inherits(v, c("Date", "POSIXt", "difftime", "units", "integer64", "hms"))) align <- "r"
      }
    }
    out[missing] <- "NA"
    long <- !is.na(out) & nchar(out, allowNA = TRUE) > 300
    long[is.na(long)] <- FALSE
    out[long] <- paste0(substr(out[long], 1, 299), "\u2026")
    list(text = out, align = align, missing = missing)
  }

  # --- Tables -----------------------------------------------------------------

  # Columns (from column()) and their labels as a table.
  build <- function(cols, labels, title = NULL, subtitle = NULL, notes = NULL, more = NULL,
                    above = NULL, total = integer()) {
    n <- if (length(cols)) length(cols[[1]]$text) else 0L
    rows <- lapply(seq_len(n), function(i) {
      row <- list(c = lapply(cols, function(col)
        if (col$missing[i]) list(t = col$text[i], m = TRUE) else col$text[i]))
      if (i %in% total) row$k <- "total"
      names(row$c) <- NULL
      row
    })
    head <- list(as.list(unname(labels)))
    if (!is.null(above)) head <- c(list(above), head)
    some(title = title, subtitle = subtitle,
      align = paste(vapply(cols, function(col) col$align, ""), collapse = ""),
      head = head, rows = rows,
      notes = if (length(notes)) as.list(unname(notes)), more = more)
  }
  text_column <- function(x, align = "l") list(text = as.character(x), align = align, missing = rep(FALSE, length(x)))

  # The names broom uses, as people write them.
  BROOM <- c(term = "Term", contrast = "Contrast", group1 = "Group 1", group2 = "Group 2",
    null.value = "Null value", estimate = "Estimate", estimate1 = "Estimate 1", estimate2 = "Estimate 2",
    std.error = "Std. error", statistic = "Statistic", p.value = "p", adj.p.value = "Adjusted p",
    parameter = "df", method = "Method", alternative = "Alternative", conf.low = "CI low", conf.high = "CI high",
    r.squared = "R\u00b2", adj.r.squared = "Adjusted R\u00b2", sigma = "Residual SD", df = "df",
    logLik = "Log-likelihood", AIC = "AIC", BIC = "BIC", deviance = "Deviance", df.residual = "Residual df",
    nobs = "n", null.deviance = "Null deviance", df.null = "Null df", num.df = "Num. df", den.df = "Den. df",
    sumsq = "Sum of squares", meansq = "Mean square", effect = "Effect", group = "Group", component = "Component")
  is_broom <- function(names) {
    extra <- setdiff(names, names(BROOM))
    any(c("estimate", "r.squared", "logLik", "sumsq") %in% names) &&
      any(c("term", "std.error", "p.value", "AIC") %in% names) && length(extra) <= 2
  }

  tibble_like <- function(x) inherits(x, c("tbl", "tbl_df", "tbl_lazy"))

  data_frame <- function(x, n = NULL, digits = NULL, row.names = TRUE, title = NULL, ...) {
    notes <- NULL
    lazy <- inherits(x, c("tbl_lazy", "duckplyr_df", "arrow_dplyr_query", "ArrowTabular"))
    groups <- if (inherits(x, "grouped_df")) setdiff(names(attr(x, "groups")), ".rows")
    if (lazy) {
      # Reads the first rows only, so a large file isn't loaded to be shown.
      show <- if (is.numeric(n)) n else 10
      # duckplyr says so in the console when it falls back to dplyr.
      first <- suppressMessages(as.data.frame(utils::head(x, show + 1)))
      rows <- NA
      if (nrow(first) <= show) rows <- nrow(first)
      x <- first
    } else {
      rows <- nrow(x)
      show <- if (is.numeric(n)) n else if (tibble_like(x)) { if (rows > 20) 10 else rows } else if (rows > 50) 20 else rows
    }
    show <- min(show, 500)
    if (length(x) == 0) return(NULL)
    names <- names(x)
    # Only names: numbers are the places the rows had before a filter.
    row_labels <- attr(x, "row.names")
    if (lazy || !isTRUE(row.names) || tibble_like(x) || !is.character(row_labels)) row_labels <- NULL
    attr(x, "groups") <- NULL
    x <- unclass(x)
    at <- seq_len(min(show, if (is.na(rows)) show else rows))
    cut_cols <- length(x) > MAX_COLS
    left_out <- if (cut_cols) names[-seq_len(MAX_COLS)]
    if (cut_cols) { x <- x[seq_len(MAX_COLS)]; names <- names[seq_len(MAX_COLS)] }
    cols <- list(); above <- list(); label <- character()
    for (i in seq_along(x)) {
      v <- x[[i]]
      if (length(dim(v)) == 2) {
        # A column that is a matrix or data frame itself.
        inner <- colnames(v)
        if (is.null(inner)) inner <- seq_len(ncol(v))
        for (j in seq_len(ncol(v))) {
          cols[[length(cols) + 1]] <- column((if (is.data.frame(v)) v[[j]] else v[, j])[at], as.character(inner[j]), digits)
          label <- c(label, paste0(names[i], "$", inner[j]))
        }
      } else {
        cols[[length(cols) + 1]] <- column(v[at], names[i], digits)
        label <- c(label, names[i])
      }
    }
    if (is_broom(label)) {
      ci <- match(c("conf.low", "conf.high"), label)
      if (!anyNA(ci)) {
        low <- cols[[ci[1]]]; high <- cols[[ci[2]]]
        merged <- ifelse(low$missing | high$missing, "", paste(low$text, "to", high$text))
        cols[[ci[1]]] <- text_column(merged, "r")
        cols[[ci[2]]] <- NULL
        label <- label[-ci[2]]
        label[ci[1]] <- "conf.int"
      }
      known <- c(BROOM, conf.int = "Confidence interval")[label]
      label <- ifelse(is.na(known), label, known)
    }
    if (!is.null(row_labels)) {
      cols <- c(list(text_column(row_labels[at])), cols)
      label <- c("", label)
    }
    more <- if (is.na(rows)) sprintf("The first %d rows.", length(at))
      else if (rows > length(at)) sprintf("%s of %s rows", length(at), commas(rows, 0))
    if (length(left_out)) {
      named <- paste(utils::head(left_out, 10), collapse = ", ")
      if (length(left_out) > 10) named <- paste0(named, ", \u2026")
      notes <- c(notes, sprintf("%d more column%s: %s", length(left_out), if (length(left_out) == 1) "" else "s", named))
    }
    if (length(groups)) notes <- c(notes, paste("Grouped by", paste(groups, collapse = ", ")))
    if (!length(at)) more <- "No rows"
    build(cols, label, title = title, notes = notes, more = more)
  }

  matrix_table <- function(x, digits = NULL, ...) {
    # Without names it is a mathematical object: R's own print shows it best.
    if (is.null(colnames(x)) || !is.atomic(x) || is.complex(x) || nrow(x) == 0 || ncol(x) > MAX_COLS || nrow(x) > 200) return(NULL)
    if (is.object(x) && !inherits(x, "table")) return(NULL)
    rows <- rownames(x)
    x <- unclass(x)
    # One number of decimals for the whole matrix, such as a correlation matrix.
    if (is.numeric(x)) {
      all <- number_column(as.numeric(x), digits = digits)
      gone <- is.na(x) & !is.nan(x)
      all[gone] <- "NA"
      cols <- lapply(seq_len(ncol(x)), function(j) {
        k <- (j - 1) * nrow(x) + seq_len(nrow(x))
        list(text = all[k], align = "r", missing = gone[k])
      })
    } else cols <- lapply(seq_len(ncol(x)), function(j) column(x[, j], colnames(x)[j]))
    labels <- colnames(x)
    if (!is.null(rows) && any(nzchar(trimws(rows)))) { cols <- c(list(text_column(rows)), cols); labels <- c("", labels) }
    build(cols, labels)
  }

  count_table <- function(x, digits = NULL, ...) {
    d <- length(dim(x))
    if (d == 1) {
      if (length(x) > 200) return(NULL)
      name <- names(dimnames(x))
      values <- as.vector(unclass(x))
      return(build(list(text_column(names(x)), column(values, "", digits)),
        c(if (length(name) && nzchar(name)) name else "", if (is.integer(values)) "n" else "Value")))
    }
    if (d != 2) return(NULL)
    if (is.character(x)) return(summary_table(x))
    out <- matrix_table(x, digits)
    if (is.null(out)) return(NULL)
    vars <- names(dimnames(x))
    if (length(vars) == 2) {
      if (nzchar(vars[1])) out$head[[1]][[1]] <- vars[1]
      if (nzchar(vars[2])) out$head <- c(list(list("", list(t = vars[2], s = ncol(x), a = "c"))), out$head)
    }
    out
  }

  # summary() of a data frame: text cells like "Min.   :10.40  ".
  summary_table <- function(x) {
    x <- unclass(x)
    names <- trimws(colnames(x))
    if (ncol(x) > MAX_COLS) return(NULL)
    cell <- ifelse(is.na(x), "", trimws(gsub("[ \t]+", " ", x)))
    part <- function(i) trimws(sub(if (i == 1) ":.*$" else "^[^:]*:", "", cell))
    keys <- matrix(part(1), nrow(x)); vals <- matrix(part(2), nrow(x))
    # Numeric variables become rows, with a column for each statistic.
    STATS <- c("Min.", "1st Qu.", "Median", "Mean", "3rd Qu.", "Max.")
    numeric <- vapply(seq_along(names), function(j) all(STATS %in% keys[, j]), NA)
    tables <- list()
    if (any(numeric)) {
      js <- which(numeric)
      stats <- c(STATS, if (any(grepl("^NA's", keys[, js]))) "NA's")
      cols <- lapply(stats, function(s) text_column(vapply(js, function(j) {
        k <- match(s, keys[, j]); if (is.na(k)) "" else vals[k, j] }, ""), "r"))
      tables <- list(build(c(list(text_column(names[js])), cols), c("Variable", sub("NA's", "Missing", stats))))
    }
    for (j in which(!numeric)) {
      ok <- nzchar(cell[, j])
      if (!any(ok)) next
      paired <- all(grepl(":", cell[ok, j], fixed = TRUE))
      tables[[length(tables) + 1]] <- if (paired) build(list(text_column(keys[ok, j]), text_column(vals[ok, j], "r")), c(names[j], ""))
        else build(list(text_column(cell[ok, j])), names[j])
    }
    structure(tables, several = TRUE)
  }

  # --- Models -----------------------------------------------------------------

  formula_text <- function(f) {
    out <- tryCatch(paste(trimws(deparse(f, width.cutoff = 200)), collapse = " "), error = function(e) "")
    if (nzchar(out) && nchar(out) < 500) out
  }
  dot <- function(...) {
    parts <- c(...)
    parts <- parts[nzchar(parts)]
    if (length(parts)) paste(parts, collapse = " \u00b7 ")
  }

  # "speciesChinstrap" as "species: Chinstrap", for factors and text.
  term_names <- function(terms, model_terms) {
    classes <- attr(model_terms, "dataClasses")
    vars <- names(classes)[classes %in% c("factor", "character", "logical")]
    vars <- vars[order(-nchar(vars))]
    one <- function(part) {
      for (v in vars) if (startsWith(part, v) && nchar(part) > nchar(v)) return(paste0(v, ": ", substring(part, nchar(v) + 1)))
      part
    }
    vapply(terms, function(t) {
      if (t == "(Intercept)") return("Intercept")
      # A level can hold a colon itself; then the name stays as it is.
      parts <- strsplit(t, ":", fixed = TRUE)[[1]]
      if (length(parts) > max(1, attr(model_terms, "order"))) return(t)
      paste(vapply(parts, one, ""), collapse = " \u00d7 ")
    }, "", USE.NAMES = FALSE)
  }

  # Decimals that suit an estimate: two significant digits of its error.
  decimals <- function(se) ifelse(is.finite(se) & se > 0, pmin(8, pmax(0, 1 - floor(log10(se)))), 2)
  rounded <- function(x, d) plain_zero(mapply(function(v, k) if (is.na(v)) "" else commas(v, k), x, d))
  interval <- function(low, high, d) ifelse(is.na(low) | is.na(high), "", paste(rounded(low, d), "to", rounded(high, d)))

  # m: estimate, error, statistic and, when there is one, p.
  coefficients <- function(m, terms, df, extra = NULL, stat = if (is.finite(df)) "t" else "z") {
    est <- m[, 1]; se <- m[, 2]; d <- decimals(se)
    q <- if (is.finite(df)) stats::qt(0.975, df) else stats::qnorm(0.975)
    cols <- list(text_column(term_names(rownames(m), terms)),
      text_column(rounded(est, d), "r"), text_column(interval(est - q * se, est + q * se, d), "r"),
      text_column(rounded(se, d), "r"), text_column(rounded(m[, 3], 2), "r"))
    labels <- c("Term", "Estimate", "95% CI", "Std. error", stat)
    if (ncol(m) > 3) { cols[[6]] <- text_column(p_value(m[, 4]), "r"); labels <- c(labels, "p") }
    if (!is.null(extra)) {
      ratio <- function(x) vapply(exp(x), number, "")
      cols[[7]] <- text_column(paste0(ratio(est), " (", ratio(est - q * se), " to ", ratio(est + q * se), ")"), "r")
      # An intercept has no ratio.
      cols[[7]]$text[rownames(m) == "(Intercept)"] <- ""
      labels <- c(labels, paste(extra, "(95% CI)"))
    }
    list(cols = cols, labels = labels)
  }
  not_estimated <- function(s) {
    n <- sum(s$aliased)
    if (n) sprintf("%d coefficient%s left out: it can't be told apart from the others.", n, if (n == 1) "" else "s")
  }
  dropped <- function(s) {
    n <- length(s$na.action)
    if (n) sprintf("%s row%s with missing values left out", commas(n, 0), if (n == 1) "" else "s") else ""
  }

  linear <- function(x) {
    if (inherits(x, "mlm") || is.null(x$terms)) return(NULL)
    s <- if (inherits(x, "summary.lm")) x else tryCatch(suppressWarnings(summary(x)), error = function(e) NULL)
    if (is.null(s) || NCOL(s$coefficients) != 4 || !NROW(s$coefficients)) return(NULL)
    df <- s$df[2]
    k <- coefficients(s$coefficients, s$terms, df)
    f <- s$fstatistic
    fit <- dot(paste("R\u00b2", rounded(s$r.squared, 2)), paste("adjusted R\u00b2", rounded(s$adj.r.squared, 2)),
      paste("residual SD", number(s$sigma)),
      if (length(f) == 3) sprintf("F(%s, %s) = %s, %s", number(f[[2]]), number(f[[3]]), number(f[[1]]),
        p_equals(stats::pf(f[[1]], f[[2]], f[[3]], lower.tail = FALSE))),
      paste("n =", commas(sum(s$df[1:2]), 0)), dropped(s))
    build(k$cols, k$labels, title = "Linear regression", subtitle = formula_text(stats::formula(s$terms)),
      notes = c(fit, not_estimated(s)))
  }

  generalised <- function(x) {
    if (is.null(x$terms)) return(NULL)
    s <- if (inherits(x, "summary.glm")) x else tryCatch(suppressWarnings(summary(x)), error = function(e) NULL)
    if (is.null(s) || NCOL(s$coefficients) != 4 || !NROW(s$coefficients)) return(NULL)
    family <- s$family$family; link <- s$family$link
    title <- if (grepl("binomial", family) && link == "logit") "Logistic regression"
      else if (grepl("poisson", family) && link == "log") "Poisson regression"
      else sprintf("Generalised linear model (%s, %s link)", family, link)
    extra <- if (grepl("binomial", family) && link == "logit") "Odds ratio" else if (grepl("poisson", family) && link == "log") "Rate ratio"
    df <- if (colnames(s$coefficients)[3] == "t value") s$df.residual else Inf
    k <- coefficients(s$coefficients, s$terms, df, extra)
    fit <- dot(sprintf("deviance %s on %s df (null %s on %s)", number(s$deviance), commas(s$df.residual, 0), number(s$null.deviance), commas(s$df.null, 0)),
      if (is.finite(s$aic)) paste("AIC", number(s$aic)), paste("n =", commas(s$df.null + 1, 0)), dropped(s))
    build(k$cols, k$labels, title = title, subtitle = formula_text(stats::formula(s$terms)),
      notes = c(fit, not_estimated(s),
        if (!inherits(x, "summary.glm") && isFALSE(x$converged)) "The fit did not converge, so don't rely on these numbers."))
  }

  test <- function(x) {
    if (is.null(x$method)) return(NULL)
    cols <- list(); labels <- character()
    add <- function(label, text) { cols[[length(cols) + 1]] <<- text_column(text, "r"); labels <<- c(labels, label) }
    upper <- function(s) paste0(toupper(substr(s, 1, 1)), substring(s, 2))
    est <- x$estimate
    # The standard error, where the test gives it, says how many decimals count.
    se <- x$stderr
    value <- function(v) if (length(se) == 1 && is.finite(se)) rounded(v, decimals(se)) else number(v)
    if (length(est) && length(est) <= 6) for (i in seq_along(est)) add(upper(names(est)[i] %||% "estimate"), value(est[[i]]))
    # The question a t test answers is about the difference.
    if (length(est) == 2 && all(startsWith(names(est), "mean "))) add("Difference", value(est[[1]] - est[[2]]))
    if (length(x$conf.int) == 2) {
      level <- attr(x$conf.int, "conf.level") %||% 0.95
      add(sprintf("%s%% CI", format(100 * level)), paste(value(x$conf.int[1]), "to", value(x$conf.int[2])))
    }
    if (length(x$statistic)) add(names(x$statistic)[1] %||% "Statistic", number(x$statistic[[1]]))
    for (i in seq_along(x$parameter)) add(names(x$parameter)[i] %||% "df", number(x$parameter[[i]]))
    if (length(x$p.value) == 1) add("p", p_value(x$p.value))
    if (!length(cols)) return(NULL)
    note <- if (length(x$alternative) == 1) {
      if (length(x$null.value) == 1) sprintf("Alternative: %s is %s %s", names(x$null.value) %||% "the value",
        switch(x$alternative, two.sided = "not equal to", less = "less than", greater = "greater than", x$alternative), number(x$null.value[[1]]))
      else paste("Alternative:", x$alternative)
    }
    data <- paste(x$data.name, collapse = " ")
    build(cols, labels, title = trimws(gsub("\\s+", " ", paste(x$method, collapse = " "))),
      subtitle = if (nzchar(data) && nchar(data) < 300) data, notes = note)
  }

  ANOVA <- c(Df = "df", "Sum Sq" = "Sum of squares", "Mean Sq" = "Mean square", "F value" = "F", "Pr(>F)" = "p",
    "Pr(>Chi)" = "p", "Pr(>Chisq)" = "p", Resid.Df = "Residual df", RSS = "Residual sum of squares",
    "Sum of Sq" = "Sum of squares", "Resid. Df" = "Residual df", "Resid. Dev" = "Residual deviance")
  anova_table <- function(x, title = NULL, ...) {
    head <- trimws(unlist(strsplit(as.character(attr(x, "heading")), "\n", fixed = TRUE)))
    head <- head[nzchar(head)]
    d <- as.data.frame(unclass(x), row.names = trimws(attr(x, "row.names")), optional = TRUE)
    cols <- lapply(names(d), function(n) { k <- column(d[[n]], n); k$text[k$missing] <- ""; k$missing[] <- FALSE; k })
    # A test statistic isn't measured in the units of the sums of squares.
    known <- ANOVA[names(d)]
    build(c(list(text_column(trimws(attr(x, "row.names")))), cols), c("", ifelse(is.na(known), names(d), known)),
      title = if (is.null(title)) (if (length(head)) head[1] else "Analysis of variance") else title,
      notes = if (length(head) > 1) head[-1])
  }
  aov_tables <- function(x) {
    parts <- if (inherits(x, "summary.aov") || inherits(x, "summary.aovlist")) x else summary(x)
    if (inherits(parts, "summary.aovlist")) {
      out <- lapply(names(parts), function(n) { one <- parts[[n]][[1]]; anova_table(one, sub("^Error: ", "Stratum: ", n)) })
      return(structure(out, several = TRUE))
    }
    if (length(parts) != 1) return(NULL)
    out <- anova_table(parts[[1]], "Analysis of variance")
    f <- if (inherits(x, "aov")) formula_text(stats::formula(x))
    if (!is.null(f)) out$subtitle <- f
    out
  }
  tukey <- function(x) structure(lapply(names(x), function(n) {
    m <- x[[n]]
    d <- 2 - pmin(2, floor(log10(pmax(1e-6, max(abs(m[, 1:3]))))))
    build(list(text_column(rownames(m)), text_column(rounded(m[, 1], d), "r"),
      text_column(interval(m[, 2], m[, 3], d), "r"), text_column(p_value(m[, 4]), "r")),
      c("Comparison", "Difference", sprintf("%s%% CI", format(100 * (attr(x, "conf.level") %||% 0.95))), "Adjusted p"),
      title = paste("Tukey's comparisons of", n))
  }), several = TRUE)

  # Cox, additive and mixed models have parts that broom leaves out. The model
  # and its summary show the same.
  cox <- function(x) {
    s <- if (inherits(x, "summary.coxph")) x else summary(x)
    m <- s$coefficients
    if (is.null(m) || !NROW(m)) return(NULL)
    error <- if ("robust se" %in% colnames(m)) "robust se" else "se(coef)"
    k <- coefficients(m[, c("coef", error, "z", "Pr(>|z|)"), drop = FALSE], NULL, Inf, "Hazard ratio")
    build(k$cols, k$labels, title = "Cox proportional hazards model",
      subtitle = tryCatch(formula_text(stats::formula(eval(s$call$formula))), error = function(e) NULL),
      notes = dot(paste("n =", commas(s$n, 0)), if (length(s$nevent)) paste(commas(s$nevent, 0), "events"),
        if (length(s$concordance)) paste("concordance", rounded(s$concordance[[1]], 2)),
        if (length(s$logtest) == 3) paste("likelihood ratio test", p_equals(s$logtest[[3]])), dropped(s)))
  }

  additive <- function(x) {
    s <- if (inherits(x, "summary.gam")) x else summary(x)
    p <- s$p.table; smooth <- s$s.table
    title <- if (s$family$family == "gaussian") "Additive model" else sprintf("Additive model (%s, %s link)", s$family$family, s$family$link)
    about <- if (is.list(s$formula)) NULL else formula_text(s$formula)
    fit <- dot(if (length(s$r.sq)) paste("adjusted R\u00b2", rounded(s$r.sq, 2)),
      if (length(s$dev.expl)) sprintf("%s%% of the deviance explained", rounded(100 * s$dev.expl, 1)), paste("n =", commas(s$n, 0)))
    k <- if (NROW(p)) coefficients(p, s$pTerms, if (colnames(p)[3] == "t value") s$residual.df else Inf)
    structure(list(
      if (!is.null(k)) build(k$cols, k$labels, title = title, subtitle = about, notes = if (!NROW(smooth)) fit),
      if (NROW(smooth)) build(list(text_column(rownames(smooth)), text_column(rounded(smooth[, 1], 2), "r"),
        text_column(rounded(smooth[, 3], 2), "r"), text_column(p_value(smooth[, 4]), "r")),
        c("Smooth term", "Effective df", if (grepl("F", colnames(smooth)[3])) "F" else "Chi-squared", "p"),
        title = if (is.null(k)) title, subtitle = if (is.null(k)) about, notes = fit)), several = TRUE)
  }

  mixed <- function(x) {
    s <- if (inherits(x, "summary.merMod")) x else summary(x)
    m <- s$coefficients
    if (is.null(m) || !NROW(m)) return(NULL)
    p <- grep("^Pr\\(", colnames(m))
    family <- s$family; link <- s$link
    logit <- identical(family, "binomial") && identical(link, "logit"); counts <- identical(family, "poisson") && identical(link, "log")
    k <- coefficients(m[, c(1, 2, grep("value$", colnames(m))[1], p), drop = FALSE], NULL, Inf,
      if (logit) "Odds ratio" else if (counts) "Rate ratio", stat = if (any(colnames(m) == "z value")) "z" else "t")
    v <- as.data.frame(s$varcor)
    v <- v[is.na(v$var2), , drop = FALSE]
    groups <- s$ngrps
    list_of <- function(g) if (g %in% names(groups)) commas(groups[[g]], 0) else ""
    structure(list(
      build(k$cols, k$labels, title = if (logit) "Mixed logistic regression" else if (counts) "Mixed Poisson regression"
          else if (is.null(family)) "Linear mixed model" else sprintf("Generalised linear mixed model (%s, %s link)", family, link),
        subtitle = tryCatch(formula_text(stats::formula(s$call$formula)), error = function(e) NULL),
        notes = if (is.null(family) && !length(p)) "Intervals are estimate \u00b1 1.96 standard errors."),
      build(list(text_column(v$grp), text_column(ifelse(is.na(v$var1), "", v$var1)), text_column(number_column(v$sdcor), "r"),
          text_column(vapply(v$grp, list_of, ""), "r")), c("Random effect", "Term", "SD", "Groups"),
        notes = paste("n =", commas(s$devcomp$dims[["n"]], 0)))), several = TRUE)
  }

  # Other models, through broom when it is installed (always on a document's
  # computer). Never installs it: that takes a while in a browser.
  installed <- function(package) nzchar(system.file(package = package))
  OTHER <- c("nls", "polr", "multinom", "rlm", "glmmTMB",
    "betareg", "lme", "gls", "loglm", "survreg", "clm", "ivreg", "fixest", "rq", "lm_robust", "felm", "plm", "Arima", "negbin")
  other_model <- function(x) {
    from <- if (inherits(x, c("glmmTMB", "lme"))) "broom.mixed" else "broom"
    if (!installed(from)) return(NULL)
    # Loading it registers its methods.
    loadNamespace(from)
    tidy <- getExportedValue("generics", "tidy"); glance <- getExportedValue("generics", "glance")
    quiet <- function(e) tryCatch(suppressWarnings(suppressMessages(e)), error = function(e) NULL)
    d <- quiet(tidy(x, conf.int = TRUE))
    if (is.null(d)) d <- quiet(tidy(x))
    if (is.null(d) || !NROW(d)) return(NULL)
    d <- as.data.frame(d)
    if (all(c("estimate", "std.error") %in% names(d))) {
      k <- decimals(d$std.error)
      if (all(c("conf.low", "conf.high") %in% names(d))) d$conf.low <- interval(d$conf.low, d$conf.high, k)
      d$conf.high <- NULL
      d$estimate <- rounded(d$estimate, k); d$std.error <- rounded(d$std.error, k)
    }
    if (is.character(d$effect)) d$effect <- unname(c(fixed = "Fixed", ran_pars = "Random")[d$effect])
    if (is.character(d$term)) d$term <- sub("^sd_+Observation$", "SD", sub("^sd_+(.*[^n])$", "SD of \\1", d$term))
    order <- intersect(c("effect", "group", "component", "y.level", "coef.type", "term", "estimate", "conf.low", "std.error", "statistic", "df", "p.value"), names(d))
    d <- d[c(order, setdiff(names(d), order))]
    cols <- lapply(names(d), function(n) {
      k <- column(d[[n]], n)
      if (n %in% c("estimate", "conf.low", "std.error")) k$align <- "r"
      k$text[k$missing] <- ""; k$missing[] <- FALSE; k
    })
    known <- c(BROOM[names(BROOM) != "conf.low"], conf.low = "95% CI", y.level = "Outcome", coef.type = "Part", effect = "Part", group = "Group", component = "Component")[names(d)]
    g <- quiet(glance(x))
    fit <- NULL
    if (!is.null(g) && NROW(g) == 1) {
      g <- as.list(as.data.frame(g))
      keep <- intersect(c("r.squared", "adj.r.squared", "sigma", "concordance", "logLik", "AIC", "BIC", "deviance", "nobs"), names(g))
      keep <- keep[vapply(keep, function(k) is.numeric(g[[k]]) && !is.na(g[[k]]), NA)]
      fit <- dot(vapply(keep, function(k) paste(if (is.na(BROOM[k])) k else BROOM[k], number(as.numeric(g[[k]]))), ""))
    }
    TITLES <- c(nls = "Nonlinear regression", polr = "Ordinal logistic regression",
      multinom = "Multinomial logistic regression", rlm = "Robust regression",
      negbin = "Negative binomial regression", survreg = "Parametric survival model")
    title <- TITLES[intersect(class(x), names(TITLES))[1]]
    build(cols, ifelse(is.na(known), names(d), known), title = if (is.na(title)) paste("Model:", class(x)[1]) else title,
      subtitle = tryCatch(formula_text(stats::formula(x)), error = function(e) NULL), notes = fit)
  }

  # --- Tables made with gt, kable, tinytable, flextable, ... ---------------------

  # kable(format = "pipe") or "markdown", which R Markdown files often ask for.
  pipe_html <- function(lines) {
    lines <- unlist(strsplit(lines, "\n", fixed = TRUE))
    rule <- grep("^\\|[-:| ]*-[-:| ]*\\|$", lines)
    if (!length(rule) || rule[1] < 2) return(NULL)
    # Several tables side by side stay as R prints them.
    if (sum(grepl("^\\|:?-+:?\\|", lines)) > 1) return(NULL)
    cells <- function(line) trimws(strsplit(sub("\\|$", "", sub("^\\|", "", line)), "|", fixed = TRUE)[[1]])
    marks <- cells(lines[rule[1]])
    side <- ifelse(grepl("^:.*:$", marks), "center", ifelse(grepl(":$", marks), "right", "left"))
    row <- function(line, tag) {
      text <- gsub("<(?!br\\b)", "&lt;", cells(line), perl = TRUE)
      length(text) <- length(side)
      text[is.na(text)] <- ""
      paste0("<tr>", paste0("<", tag, " align='", side, "'>", text, "</", tag, ">", collapse = ""), "</tr>")
    }
    title <- grep("^Table: ", lines[seq_len(rule[1] - 1)], value = TRUE)
    body <- lines[-seq_len(rule[1])]
    paste0("<table>", if (length(title)) paste0("<caption>", gsub("<", "&lt;", sub("^Table: ", "", title[1]), fixed = TRUE), "</caption>"),
      "<thead>", row(lines[rule[1] - 1], "th"), "</thead><tbody>",
      paste(vapply(body[startsWith(body, "|")], row, "", tag = "td"), collapse = ""), "</tbody></table>")
  }

  package_html <- function(x) {
    ns <- function(package, name) getExportedValue(package, name)
    if (inherits(x, "gtsummary")) x <- ns("gtsummary", "as_gt")(x)
    if (inherits(x, "gt_tbl")) return(ns("gt", "as_raw_html")(x, inline_css = FALSE))
    if (inherits(x, "tinytable")) return(ns("tinytable", "save_tt")(x, output = "html"))
    if (inherits(x, "flextable")) return(as.character(ns("officer", "to_html")(x)))
    if (inherits(x, "huxtable")) return(ns("huxtable", "to_html")(x))
    if (inherits(x, "knitr_kable") && identical(attr(x, "format"), "pipe")) return(pipe_html(as.character(x)))
    if (inherits(x, c("kableExtra", "knitr_kable", "htmlTable"))) {
      html <- paste(as.character(x), collapse = "\n")
      if (grepl("<table", html, fixed = TRUE)) return(html)
    }
    NULL
  }
  PACKAGE <- c("gt_tbl", "gtsummary", "tinytable", "flextable", "huxtable", "kableExtra", "knitr_kable", "htmlTable")

  hex <- function(value) {
    value <- trimws(tolower(value))
    if (grepl("^#[0-9a-f]{6}([0-9a-f]{2})?$", value)) return(substr(value, 1, 7))
    if (grepl("^#[0-9a-f]{3}$", value)) return(paste0("#", paste(rep(strsplit(substring(value, 2), "")[[1]], each = 2), collapse = "")))
    if (grepl("^rgba?\\(", value)) {
      k <- suppressWarnings(as.numeric(strsplit(gsub("[^0-9.,]", "", value), ",")[[1]]))
      if (length(k) < 3 || anyNA(k) || (length(k) > 3 && k[4] < 0.05)) return(NULL)
      return(sprintf("#%02x%02x%02x", as.integer(min(k[1], 255)), as.integer(min(k[2], 255)), as.integer(min(k[3], 255))))
    }
    if (grepl("^[a-z]+$", value) && value %in% grDevices::colors()) {
      k <- grDevices::col2rgb(value)
      return(sprintf("#%02x%02x%02x", k[1], k[2], k[3]))
    }
    NULL
  }
  squish <- function(s) {
    s <- gsub("[ \t\r\n\u00a0]+", " ", s)
    trimws(gsub(" ?\u2028 ?", "\n", s))
  }
  # Footnote marks as characters, since cells are plain text.
  SUPER <- c("\u2070", "\u00b9", "\u00b2", "\u00b3", "\u2074", "\u2075", "\u2076", "\u2077", "\u2078", "\u2079")

  html_tables <- function(html) {
    html <- enc2utf8(paste(html, collapse = "\n"))
    html <- gsub("(?is)<(style|script)\\b.*?</\\1>", "", html, perl = TRUE)
    html <- gsub("(?i)<br\\s*/?>", "\u2028", html, perl = TRUE)
    for (i in 0:9) html <- gsub(sprintf("<sup>%d</sup>", i), SUPER[i + 1], html, fixed = TRUE)
    doc <- xml2::read_html(html, encoding = "UTF-8")
    # Tables side by side, kable(list(a, b)), come in the cells of another one.
    found <- xml2::xml_find_all(doc, "//table[contains(@class, 'kable_wrapper')]//table")
    if (!length(found)) found <- xml2::xml_find_all(doc, "//table[not(ancestor::table)]")
    if (!length(found)) return(NULL)
    structure(lapply(found, html_table), several = TRUE)
  }
  html_table <- function(node) {
    attr_of <- function(n, name) { v <- xml2::xml_attr(n, name); if (is.na(v)) "" else v }
    title <- subtitle <- NULL; head <- rows <- list(); notes <- character()
    caption <- xml2::xml_find_first(node, "./caption")
    if (!is.na(caption)) title <- squish(xml2::xml_text(caption))
    trs <- xml2::xml_find_all(node, ".//tr")
    cell <- function(n, header, base = NULL) {
      style <- attr_of(n, "style"); class <- attr_of(n, "class")
      css <- function(name) {
        k <- regmatches(style, regexec(sprintf("(?:^|;)\\s*%s\\s*:\\s*([^;!]+)", name), style, perl = TRUE))[[1]]
        if (length(k) == 2) trimws(k[2]) else ""
      }
      # Some packages style the text inside the cell instead of the cell.
      inner <- xml2::xml_find_first(n, "./*[self::span or self::p or self::div or self::strong or self::em]")
      inner_style <- if (is.na(inner)) "" else {
        whole <- identical(squish(xml2::xml_text(inner)), squish(xml2::xml_text(n)))
        if (whole) paste(attr_of(inner, "style"),
          if (xml2::xml_name(inner) == "strong") "font-weight:bold" else if (xml2::xml_name(inner) == "em") "font-style:italic") else ""
      }
      style <- paste(style, inner_style, sep = ";")
      text <- squish(xml2::xml_text(n))
      bg <- hex(css("background-color")); if (is.null(bg)) bg <- hex(css("background"))
      fg <- hex(css("color"))
      # White paper and black ink are the default: leave those to the page.
      if (identical(bg, "#ffffff")) bg <- NULL
      if (identical(fg, "#000000") || identical(fg, "#333333")) fg <- NULL
      span <- suppressWarnings(as.integer(attr_of(n, "colspan"))); down <- suppressWarnings(as.integer(attr_of(n, "rowspan")))
      where <- if (grepl("gt_right", class)) "r" else if (grepl("gt_center", class)) "c" else if (grepl("gt_left", class)) "l"
        else switch(tolower(css("text-align")), right = "r", center = "c", left = "l",
          switch(tolower(attr_of(n, "align")), right = "r", center = "c", left = "l", ""))
      indent <- max(0, suppressWarnings(as.numeric(gsub("[^0-9.]", "", css("text-indent")))), na.rm = TRUE) > 0 ||
        grepl("gt_indent_[1-9]", class) || nzchar(attr_of(n, "indentlevel")) ||
        max(0, suppressWarnings(as.numeric(sub("^([0-9.]+)(pt|px).*$", "\\1", css("padding-left")))), na.rm = TRUE) > 12
      out <- some(t = text, s = if (isTRUE(span > 1)) span, r = if (isTRUE(down > 1)) down,
        b = if (!header && grepl("^(bold|[6-9]00)", css("font-weight"))) TRUE,
        i = if (grepl("^italic", css("font-style"))) TRUE,
        bg = bg, fg = fg, n = if (indent) TRUE)
      attr(out, "align") <- where
      out
    }
    small <- function(k) { a <- attr(k, "align"); if (length(k) == 1) k$t else { attr(k, "align") <- NULL; k } }
    votes <- list()
    for (tr in as.list(trs)) {
      part <- xml2::xml_name(xml2::xml_parent(tr))
      class <- attr_of(tr, "class")
      cells <- as.list(xml2::xml_find_all(tr, "./th|./td"))
      if (!length(cells)) next
      made <- lapply(cells, cell, header = part == "thead")
      text <- vapply(made, function(k) k$t, "")
      cell_class <- vapply(cells, attr_of, "", name = "class")
      if (part == "tfoot" || any(grepl("gt_sourcenote|gt_footnote", cell_class))) { notes <- c(notes, text[nzchar(text)]); next }
      if (grepl("gt_heading", class) || any(grepl("gt_title|gt_subtitle", cell_class))) {
        one <- paste(text, collapse = " ")
        if (any(grepl("gt_subtitle", cell_class))) subtitle <- one else title <- one
        next
      }
      if (part == "thead") {
        plain <- lapply(seq_along(made), function(i) {
          k <- made[[i]]; a <- attr(k, "align"); attr(k, "align") <- NULL
          k$bg <- NULL; k$fg <- NULL
          if (!is.null(k$s)) k$a <- "c"
          if (length(k) == 1) k$t else k
        })
        head[[length(head) + 1]] <- plain
        next
      }
      kind <- if (grepl("gt_group_heading", class) || any(grepl("gt_group_heading", cell_class))) "group"
        else if (any(grepl("gt_(grand_)?summary_row", cell_class))) "total"
        else if (length(made) == 1 && length(rows) + length(head) > 0 && isTRUE(made[[1]]$s > 1)) "group"
      if (is.null(kind) && is.null(unlist(lapply(made, function(k) k$s))) && is.null(unlist(lapply(made, function(k) k$r))))
        votes[[length(votes) + 1]] <- vapply(made, function(k) attr(k, "align"), "")
      rows[[length(rows) + 1]] <- some(k = kind, c = lapply(made, small))
    }
    if (!length(rows)) return(NULL)
    width <- max(vapply(c(head, lapply(rows, function(r) r$c)), function(cells)
      sum(vapply(cells, function(k) if (is.list(k) && !is.null(k$s)) as.numeric(k$s) else 1, 0)), 0))
    votes <- Filter(function(k) length(k) == width, votes)
    align <- vapply(seq_len(width), function(i) {
      k <- vapply(votes, function(one) one[i], ""); k <- k[nzchar(k)]
      if (length(k)) return(names(sort(table(k), decreasing = TRUE))[1])
      # Not said: numbers go right.
      text <- unlist(lapply(rows, function(r) if (length(r$c) == width) { one <- r$c[[i]]; if (is.list(one)) one$t else one }))
      text <- text[nzchar(text)]
      if (length(text) && all(grepl("^[-+<(\u2212$]*[0-9][0-9.,]*[%*)+]*$", text))) "r" else "l"
    }, "")
    some(title = if (length(title) && nzchar(title)) title, subtitle = if (length(subtitle) && nzchar(subtitle)) subtitle,
      align = paste(align, collapse = ""), head = head, rows = rows, notes = if (length(notes)) as.list(notes))
  }

  # --- What gets a table -------------------------------------------------------

  make <- function(x, ...) {
    if (inherits(x, PACKAGE)) {
      html <- package_html(x)
      return(if (!is.null(html) && requireNamespace("xml2", quietly = TRUE)) html_tables(html))
    }
    if (inherits(x, c("anova")) && is.data.frame(x)) return(anova_table(x))
    if (inherits(x, c("summary.aov", "summary.aovlist", "aov", "aovlist"))) return(aov_tables(x))
    if (inherits(x, "TukeyHSD")) return(tukey(x))
    if (inherits(x, c("coxph", "summary.coxph")) && !inherits(x, "coxph.null")) return(cox(x))
    if (inherits(x, c("gam", "summary.gam"))) return(additive(x))
    if (inherits(x, c("lmerMod", "glmerMod", "lmerModLmerTest", "summary.merMod"))) return(mixed(x))
    if (inherits(x, c("parameters_model", "performance_model", "compare_performance", "compare_parameters")) && installed("insight"))
      return(data_frame(as.data.frame(lapply(getExportedValue("insight", "format_table")(x), as.vector), check.names = FALSE), n = 100))
    if (inherits(x, OTHER)) return(other_model(x))
    if (class(x)[1] %in% c("glm", "summary.glm")) return(generalised(x))
    if (class(x)[1] %in% c("lm", "summary.lm")) return(linear(x))
    if (inherits(x, "htest")) return(test(x))
    if (inherits(x, "summaryDefault") && is.numeric(x) && !is.null(names(x)) && class(x)[2] == "table") {
      v <- as.numeric(x); text <- number_column(v)
      return(build(lapply(seq_along(v), function(i) text_column(text[i], "r")), sub("NA's", "Missing", names(x))))
    }
    if (inherits(x, "table")) return(count_table(x, ...))
    if (is.data.frame(x) || inherits(x, c("tbl_lazy", "arrow_dplyr_query", "ArrowTabular"))) {
      # A package with a data frame class of its own knows best how to show it,
      # except for those that only add to a data frame.
      own <- setdiff(class(x), c("data.frame", "tbl", "tbl_df", "grouped_df", "rowwise_df", "duckplyr_df", "prudent_duckplyr_df",
        "tbl_lazy", "tbl_sql", "tbl_dbi", "tbl_duckdb_connection", "arrow_dplyr_query", "ArrowTabular", "ArrowObject", "Table", "R6",
        "data.table", "spec_tbl_df", "sf", "tidytable", "tsibble", "tbl_ts"))
      if (length(own) && any(vapply(own, function(k) !is.null(utils::getS3method("print", k, optional = TRUE)), NA))) return(NULL)
      return(data_frame(x, ...))
    }
    if (is.matrix(x)) return(matrix_table(x, ...))
    NULL
  }

  options(substance.print = function(x, ...) {
    if (!isTRUE(getOption("substance.tables")) || is.null(x) || is.function(x)) return(FALSE)
    if (is.null(dim(x)) && !is.object(x)) return(FALSE)
    if (sink.number() > getOption("substance.sinks", 0L)) return(FALSE)
    # Printing one runs it here, and R would wait for it forever.
    if (inherits(x, "shiny.appobj")) {
      message("This is a Shiny app. It runs in a block of its own: type /app.")
      return(TRUE)
    }
    # Any trouble: print it the way R does.
    # A plotly chart, or a ggplot that is to be one (src/lib/rCharts.ts).
    if (is.function(chart <- getOption("substance.chart")) && chart(x)) return(TRUE)
    # A widget: a table to sort and search, a map (src/lib/rWidgets.ts). The
    # rows of a table follow it, for where nothing can move and for the AI.
    if (is.function(widget <- getOption("substance.widget")) && widget(x)) {
      tryCatch({
        rows <- getOption("substance.rows")(x)
        made <- if (!is.null(rows)) make(rows)
        several <- isTRUE(attr(made, "several"))
        for (one in if (several) Filter(Negate(is.null), made) else list(made))
          if (!is.null(one)) emit(c(one, list(live = TRUE)))
      }, error = function(e) if (isTRUE(getOption("substance.debug"))) message("rows: ", conditionMessage(e)))
      return(TRUE)
    }
    tryCatch({
      made <- make(x, ...)
      if (is.null(made)) {
        # R would open it in a browser, which isn't here. A widget that
        # couldn't be shown has said why: a table still shows its rows.
        lost <- inherits(x, "htmlwidget")
        if (lost) {
          rows <- tryCatch(getOption("substance.rows")(x), error = function(e) NULL)
          still <- if (!is.null(rows)) make(rows)
          if (!is.null(still) && !isTRUE(attr(still, "several"))) emit(still)
          else if (!is.function(widget)) message("Substance can't show this widget (", class(x)[1], ").")
        }
        lost
      }
      else if (isTRUE(attr(made, "several"))) {
        made <- Filter(Negate(is.null), made)
        length(made) > 0 && all(vapply(made, emit, NA))
      } else emit(made)
    }, error = function(e) {
      if (isTRUE(getOption("substance.debug"))) message("table: ", conditionMessage(e))
      FALSE
    })
  })

  # kable() makes HTML, which html_tables() reads.
  if (is.null(getOption("knitr.table.format"))) options(knitr.table.format = function() if (isTRUE(getOption("substance.tables"))) "html" else "pipe")

  # It stays in base's namespace, where registering a print method looks.
  if (!isTRUE(attr(base::print, "substance"))) {
    wrapped <- structure(function(x, ...) {
      draw <- getOption("substance.print")
      if (is.function(draw) && draw(x, ...)) return(invisible(x))
      UseMethod("print")
    }, substance = TRUE)
    environment(wrapped) <- .BaseNamespaceEnv
    unlockBinding("print", baseenv())
    assign("print", wrapped, envir = baseenv())
    lockBinding("print", baseenv())
  }

  # Two packages go around base's print. Matrix (which lme4 attaches) brings a
  # print() of its own, and lme4 shows a model without calling print().
  replace <- function(name, env, value) {
    unlockBinding(name, env)
    assign(name, value, envir = env)
    lockBinding(name, env)
  }
  # One that is there already gets it now: the AI analyst shares this session,
  # and may have attached Matrix before the document set up its tables.
  hook <- function(event, there, then) {
    safely <- function(...) tryCatch(then(), error = function(e) NULL)
    setHook(event, safely)
    if (there) safely()
  }
  hook(packageEvent("Matrix", "attach"), "package:Matrix" %in% search(), function() {
    theirs <- getExportedValue("Matrix", "print")
    replace("print", as.environment("package:Matrix"), function(x, ...) if (isS4(x)) theirs(x, ...) else base::print(x, ...))
  })
  hook(packageEvent("lme4", "onLoad"), "lme4" %in% loadedNamespaces(), function() {
    ns <- asNamespace("lme4")
    theirs <- get("print.merMod", envir = ns)
    # Every tab sets up tables: once is enough.
    if (isTRUE(attr(theirs, "substance"))) return()
    replace("print.merMod", ns, structure(function(x, ...)
      if (getOption("substance.print")(x, ...)) invisible(x) else theirs(x, ...), substance = TRUE))
  })
}, envir = new.env(parent = baseenv()))
local({
  MARK <- "\034"
  MAX <- 6000000
  "%||%" <- function(x, y) if (is.null(x)) y else x

  # Plain ASCII, so that no locale can change it on the way.
  ascii <- function(s) {
    s <- enc2utf8(s)
    if (!grepl("[^\\x01-\\x7f]", s, perl = TRUE)) return(s)
    codes <- utf8ToInt(s)
    odd <- which(codes > 127)
    parts <- vapply(codes[odd], function(k) {
      if (k > 0xFFFF) {
        k <- k - 0x10000
        sprintf("\\u%04x\\u%04x", as.integer(0xD800 + k %/% 1024), as.integer(0xDC00 + k %% 1024))
      } else sprintf("\\u%04x", as.integer(k))
    }, "")
    # The text between them, in as few pieces as there are odd characters.
    from <- c(1L, odd + 1L); to <- c(odd - 1L, length(codes))
    plain <- vapply(seq_along(from), function(i)
      if (from[i] > to[i]) "" else intToUtf8(codes[from[i]:to[i]]), "")
    paste0(c(rbind(plain, c(parts, ""))), collapse = "")
  }
  json <- function(x) ascii(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null")))

  # --- The widget as one page ---------------------------------------------------

  read <- function(file) {
    size <- file.info(file)$size
    if (is.na(size)) return(NULL)
    text <- readChar(file, size, useBytes = TRUE)
    Encoding(text) <- "UTF-8"
    text
  }
  TYPES <- c(png = "image/png", gif = "image/gif", jpg = "image/jpeg", jpeg = "image/jpeg",
    svg = "image/svg+xml", woff = "font/woff", woff2 = "font/woff2", ttf = "font/ttf")
  # What a stylesheet points at (a marker's picture, an icon font) goes inside it.
  with_files <- function(css, dir) {
    found <- gregexpr("url\\(\\s*['\"]?[^)'\"]+['\"]?\\s*\\)", css, perl = TRUE)
    urls <- regmatches(css, found)[[1]]
    if (!length(urls)) return(css)
    regmatches(css, found)[[1]] <- vapply(urls, function(url) {
      path <- sub("^url\\(\\s*['\"]?", "", sub("['\"]?\\s*\\)$", "", url))
      if (grepl("^(data:|https?:|//|#)", path)) return(url)
      file <- file.path(dir, sub("[?#].*$", "", path))
      type <- TYPES[tolower(tools::file_ext(file))]
      size <- file.info(file)$size
      # A font is large, and the page has its own.
      if (is.na(type) || is.na(size) || size > 200000 || startsWith(type, "font/")) return("url(data:,)")
      paste0("url(data:", type, ";base64,", jsonlite::base64_enc(readBin(file, "raw", size)), ")")
    }, "", USE.NAMES = FALSE)
    css
  }
  files_of <- function(x) vapply(as.list(x), function(one) if (is.list(one)) one$src %||% "" else as.character(one), "")
  part <- function(dep) {
    # ggiraph brings fonts of several megabytes: the frame gets the page's.
    if (grepl("^liberation-", dep$name)) return("")
    dir <- dep$src$file
    if (!is.null(dir) && !is.null(dep$package)) dir <- system.file(dir, package = dep$package)
    out <- character()
    if (!is.null(dir) && nzchar(dir)) {
      for (name in files_of(dep$stylesheet)) {
        css <- read(file.path(dir, name))
        if (!is.null(css)) out <- c(out, paste0("<style>", with_files(css, dirname(file.path(dir, name))), "</style>"))
      }
      for (name in files_of(dep$script)) {
        js <- read(file.path(dir, name))
        if (!is.null(js)) out <- c(out, paste0("<script>", gsub("</(script)", "<\\\\/\\1", js, ignore.case = TRUE), "</script>"))
      }
    } else if (!is.null(dep$src$href) && grepl("^https://", dep$src$href)) {
      for (name in files_of(dep$stylesheet)) out <- c(out, sprintf("<link rel=\"stylesheet\" href=\"%s/%s\">", dep$src$href, name))
      for (name in files_of(dep$script)) out <- c(out, sprintf("<script src=\"%s/%s\"></script>", dep$src$href, name))
    }
    paste(c(out, if (is.character(dep$head)) dep$head), collapse = "\n")
  }
  page <- function(x) {
    made <- htmltools::renderTags(htmltools::as.tags(x, standalone = TRUE))
    deps <- htmltools::resolveDependencies(made$dependencies)
    paste0("<!doctype html><html><head><meta charset=\"utf-8\">",
      "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">",
      paste(vapply(deps, part, ""), collapse = "\n"), made$head,
      "</head><body>", made$html, "</body></html>")
  }

  # --- What it is ---------------------------------------------------------------

  interactive_gt <- function(x) {
    if (!inherits(x, "gt_tbl")) return(FALSE)
    options <- x[["_options"]]
    isTRUE(tryCatch(options$value[options$parameter == "ihtml_active"][[1]], error = function(e) FALSE))
  }
  KINDS <- c(datatables = "table", reactable = "table", leaflet = "map", mapview = "map",
    maplibregl = "map", mapboxgl = "map", girafe = "plot")
  kind_of <- function(x) if (inherits(x, "gt_tbl")) "table" else unname(KINDS[class(x)[1]]) %||% NA

  # The rows behind a table, for where nothing can move and for the AI.
  rows_of <- function(x) tryCatch({
    if (inherits(x, "gt_tbl")) {
      options <- x[["_options"]]
      options$value[options$parameter == "ihtml_active"] <- list(FALSE)
      x[["_options"]] <- options
      return(x)
    }
    if (inherits(x, "datatables")) {
      data <- x$x$data
      if (!is.data.frame(data)) return(NULL)
      # Its headings are in the table's own HTML.
      found <- regmatches(x$x$container, gregexpr("<th[^>]*>[^<]*</th>", x$x$container))[[1]]
      heads <- trimws(gsub("<[^>]+>", "", found))
      if (length(heads) == ncol(data)) names(data) <- heads
      if (ncol(data) > 1 && identical(names(data)[1], "")) names(data)[1] <- " "
      return(data)
    }
    if (inherits(x, "reactable")) {
      props <- x$x$tag$attribs
      data <- as.data.frame(jsonlite::fromJSON(as.character(props$data)), check.names = FALSE, stringsAsFactors = FALSE)
      ids <- vapply(props$columns, function(col) col$id %||% "", "")
      names <- vapply(props$columns, function(col) as.character(col$name %||% col$id %||% "")[1], "")
      shown <- !vapply(props$columns, function(col) isFALSE(col$show), NA) & ids %in% names(data)
      data <- data[ids[shown]]
      names(data) <- names[shown]
      return(data)
    }
    NULL
  }, error = function(e) NULL)

  # Its size on the page, in CSS pixels.
  pixels <- function(value, usual) {
    n <- suppressWarnings(as.numeric(sub("px$", "", as.character(value %||% ""))))
    if (length(n) == 1 && is.finite(n) && n >= 50) min(n, 2000) else usual
  }

  options(substance.rows = rows_of)
  options(substance.widget = function(x, extra = NULL) {
    table <- interactive_gt(x)
    if (!table && !inherits(x, "htmlwidget")) return(FALSE)
    name <- if (table) "gt" else class(x)[1]
    too_much <- function(bytes) {
      message("This ", name, " widget holds too much data to show (", format(bytes / 1e6, digits = 2),
        " MB). Summarise or sample the data first, for example with count() or slice_sample().")
      FALSE
    }
    # Before the page is made: R in the browser has little memory, and making
    # a page of this size can stop it.
    held <- as.numeric(utils::object.size(if (table) x[["_data"]] else x$x))
    if (held > MAX) return(too_much(held))
    html <- tryCatch(page(x), error = function(e) {
      message("This ", name, " widget can't be shown: ", conditionMessage(e))
      NULL
    })
    if (is.null(html)) return(FALSE)
    if (nchar(html, "bytes") > MAX) return(too_much(nchar(html, "bytes")))
    kind <- kind_of(x)
    line <- json(c(list(widget = c(list(
      html = html, kind = if (is.na(kind)) "other" else kind, name = name,
      height = pixels(if (table) NULL else x$height, if (identical(kind, "map")) 400 else 0)
    ), extra))))
    if (nchar(line) > MAX) return(too_much(nchar(line)))
    cat(MARK, line, "\n", sep = "")
    TRUE
  })

  # --- ggplot2 with ggiraph -----------------------------------------------------

  # Geoms that draw one shape for many rows: they say which group it is.
  SHAPES <- c("GeomLine", "GeomPath", "GeomStep", "GeomArea", "GeomRibbon", "GeomSmooth",
    "GeomDensity", "GeomPolygon", "GeomViolin")
  GROUPS <- c("colour", "fill", "linetype", "shape", "group")
  MAX_ROWS <- 40000
  SKIP <- c("tooltip", "data_id", "onclick", "label", "hover_css", "tooltip_fill")

  shown <- function(x) {
    if (is.numeric(x)) {
      out <- ifelse(is.na(x), "NA", ifelse(x == round(x) & abs(x) < 1e15,
        formatC(x, format = "f", digits = 0, big.mark = ","), formatC(signif(x, 4), format = "fg", big.mark = ",")))
      trimws(out)
    } else as.character(x)
  }
  # "name: value" for each of these, one to a line.
  lines_of <- function(labels, values) {
    parts <- Map(function(label, value) paste0(label, ": ", shown(value)), labels, values)
    do.call(paste, c(parts, sep = "\n"))
  }

  # What a layer is told to show: NULL when it has nothing to say.
  told <- function(layer, plot) {
    mapping <- c(if (!isFALSE(layer$inherit.aes)) unclass(plot$mapping), unclass(layer$mapping))
    mapping <- mapping[!duplicated(names(mapping), fromLast = TRUE)]
    mapping <- mapping[setdiff(names(mapping), SKIP)]
    # Only what is read from the data: not after_stat(), not a fixed value.
    plain <- vapply(mapping, function(q) {
      expr <- rlang::quo_get_expr(q)
      !rlang::quo_is_null(q) && length(all.vars(expr)) > 0 &&
        !any(c("after_stat", "after_scale", "stage", "stat") %in% all.names(expr))
    }, NA)
    mapping <- mapping[plain]
    stat <- class(layer$stat)[1]
    geom <- class(layer$geom)[1]
    labels <- function(m) vapply(names(m), function(name) {
      text <- rlang::as_label(m[[name]])
      plot$labels[[name]] %||% text
    }, "")
    if (stat == "StatIdentity" || stat == "StatUnique" || stat == "StatSf") {
      if (geom %in% SHAPES) mapping <- mapping[intersect(names(mapping), GROUPS)]
      if (!length(mapping)) return(NULL)
      values <- unname(mapping)
      tip <- rlang::quo(lines_of(!!unname(labels(mapping)), list(!!!values)))
      id <- if (geom %in% SHAPES) rlang::quo(paste(!!!values)) else rlang::quo(seq_along(!!values[[1]]))
      return(list(tooltip = tip, data_id = id))
    }
    # Counted or summarised: the numbers the stat made, with the groups' names.
    groups <- mapping[intersect(names(mapping), GROUPS)]
    named <- rlang::syms(names(groups))
    made <- switch(stat,
      StatCount = list(c("count"), "count"),
      StatBin = list(c("from", "to", "count"), c("xmin", "xmax", "count")),
      StatSum = list(c("count"), "n"),
      StatBoxplot = list(c("highest", "upper quartile", "median", "lower quartile", "lowest"),
        c("ymax", "upper", "middle", "lower", "ymin")),
      NULL)
    if (is.null(made)) return(NULL)
    values <- c(named, rlang::syms(made[[2]]))
    tip <- rlang::expr(after_stat(lines_of(!!c(unname(labels(groups)), made[[1]]), list(!!!values))))
    id <- rlang::expr(after_stat(seq_along(!!rlang::sym(made[[2]][1]))))
    env <- environment()
    list(tooltip = rlang::new_quosure(tip, env), data_id = rlang::new_quosure(id, env))
  }

  with_ggiraph <- function(plot) {
    space <- asNamespace("ggiraph")
    ipar <- get("IPAR_NAMES", envir = space)
    done <- 0L
    # Every row becomes a shape of its own in the page.
    rows <- sum(vapply(c(list(plot$data), lapply(plot$layers, function(layer) layer$data)),
      function(data) if (is.data.frame(data)) nrow(data) else 0L, 0))
    if (rows > MAX_ROWS) return(NULL)
    plot$layers <- lapply(plot$layers, function(layer) {
      name <- class(layer$geom)[1]
      # The author's own interactive layers stay as they are.
      if (startsWith(name, "GeomInteractive")) {
        done <<- done + 1L
        return(layer)
      }
      geom <- get0(sub("^Geom", "GeomInteractive", name), envir = space, inherits = FALSE)
      if (!inherits(geom, "Geom")) return(layer)
      extra <- tryCatch(told(layer, plot), error = function(e) NULL)
      if (is.null(extra)) return(layer)
      mapping <- c(unclass(layer$mapping), extra)
      class(mapping) <- "uneval"
      # ggproto() looks its parent up later, so it needs a name of its own.
      parent <- geom
      own <- ggplot2::ggproto(NULL, parent)
      lacking <- setdiff(ipar, names(own$default_aes))
      if (length(lacking)) {
        defaults <- c(unclass(own$default_aes), stats::setNames(vector("list", length(lacking)), lacking))
        class(defaults) <- "uneval"
        own$default_aes <- defaults
      }
      done <<- done + 1L
      before <- layer
      ggplot2::ggproto(NULL, before, geom = own, mapping = mapping,
        geom_params = c(layer$geom_params, list(.ipar = ipar)))
    })
    if (done) plot else NULL
  }

  # The plot's fonts by names ggiraph has: it measures text with its own.
  plain_fonts <- function(plot) {
    family <- function(name) if (grepl("serif", name) && !grepl("sans", name)) "serif" else "sans"
    theme <- ggplot2::theme_get() + plot$theme
    for (name in names(theme)) {
      part <- theme[[name]]
      if (inherits(part, "element_text") && length(part$family) == 1 && nzchar(part$family))
        theme[[name]]$family <- family(part$family)
    }
    plot + theme
  }

  options(substance.ggiraph = function(plot, size = NULL) {
    if (!requireNamespace("ggiraph", quietly = TRUE)) return(FALSE)
    # girafe() prints the plot, which would bring it here again.
    old <- options(substance.interactive = FALSE)
    on.exit(options(old))
    made <- tryCatch({
      live <- with_ggiraph(plot)
      if (is.null(live)) NULL else {
        if (length(size) != 2 || any(!is.finite(size)) || any(size < 1)) size <- c(10, 20 / 3)
        ggiraph::girafe(ggobj = plain_fonts(live), width_svg = size[1], height_svg = size[2],
          options = list(
            ggiraph::opts_sizing(rescale = TRUE, width = 1),
            ggiraph::opts_tooltip(css = "", opacity = 1, offx = 12, offy = 12, delay_mouseover = 80, delay_mouseout = 120),
            ggiraph::opts_hover(css = "stroke-width:1.5px;"),
            ggiraph::opts_hover_inv(css = "opacity:0.3;"),
            ggiraph::opts_selection(type = "none"),
            ggiraph::opts_toolbar(saveaspng = FALSE, hidden = c("selection", "zoom", "misc"))
          ))
      }
    }, error = function(e) {
      if (isTRUE(getOption("substance.debug"))) message("ggiraph: ", conditionMessage(e))
      NULL
    })
    if (is.null(made)) return(FALSE)
    getOption("substance.widget")(made, list(svg = made$x$html, ratio = made$x$ratio))
  })
})
local({
  MARK <- "\034"
  MAX <- 3000000

  # Plain ASCII, so that no locale can change it on the way.
  ascii <- function(s) {
    s <- enc2utf8(s)
    odd <- unique(regmatches(s, gregexpr("[^\\x01-\\x7f]", s, perl = TRUE))[[1]])
    for (one in odd) {
      k <- utf8ToInt(one)
      code <- if (k > 0xFFFF) {
        k <- k - 0x10000
        sprintf("\\u%04x\\u%04x", as.integer(0xD800 + k %/% 1024), as.integer(0xDC00 + k %% 1024))
      } else sprintf("\\u%04x", as.integer(k))
      s <- gsub(one, code, s, fixed = TRUE)
    }
    s
  }

  # plotly's own settings, but for the digits: 17 of them make 0.3 long.
  json <- function(x) ascii(as.character(jsonlite::toJSON(x, digits = I(14), auto_unbox = TRUE,
    force = TRUE, null = "null", na = "null", time_format = "%Y-%m-%d %H:%M:%OS6")))

  # The document's colours, for a chart that doesn't bring its own.
  coloured <- function(x) {
    palette <- getOption("substance.palette")
    if (!length(palette)) return(x)
    x$x$layoutAttrs <- c(list(list(colorway = palette)), x$x$layoutAttrs)
    for (i in seq_along(x$x$attrs)) {
      trace <- x$x$attrs[[i]]
      if (is.null(trace$color) || !is.null(trace$colors)) next
      by <- trace$color
      if (inherits(by, "formula")) by <- tryCatch(
        eval(by[[2]], as.list(plotly::plotly_data(x, names(x$x$attrs)[i])), environment(by)),
        error = function(e) NULL)
      if (is.numeric(by)) x$x$attrs[[i]]$colors <- getOption("substance.steps")
      else if (!is.null(by) && length(unique(by)) <= length(palette))
        x$x$attrs[[i]]$colors <- palette[seq_along(unique(by))]
    }
    x
  }

  # ggplot2 takes the document's colours from its theme, which ggplotly()
  # skips: for each layer, what isn't mapped or set, and then the scales.
  from_theme <- function(plot) {
    theme <- ggplot2::complete_theme(plot$theme)
    # Plots are drawn at 72 points to the inch, and plotly counts 96.
    plot <- plot + ggplot2::theme(text = ggplot2::element_text(size = 0.75 * theme$text$size))
    plot$layers <- lapply(plot$layers, function(layer) {
      own <- c(names(layer$mapping), if (!isFALSE(layer$inherit.aes)) names(plot$mapping),
        names(layer$aes_params), names(layer$stat$default_aes))
      drawn <- layer$geom$use_defaults(data.frame(PANEL = 1L), theme = theme)
      add <- setdiff(intersect(c("colour", "fill"), names(drawn)), own)
      add <- add[!vapply(add, function(k) is.null(drawn[[k]]) || anyNA(drawn[[k]]), NA)]
      if (length(add)) ggplot2::ggproto(NULL, layer, aes_params = c(layer$aes_params, as.list(drawn[add]))) else layer
    })
    plot
  }
  as_plotly <- function(plot, draw = plotly::ggplotly) {
    plot <- tryCatch(from_theme(plot), error = function(e) plot)
    palette <- getOption("substance.palette"); ramp <- getOption("substance.sequential")
    steps <- getOption("substance.steps")
    if (length(palette)) {
      old <- options(ggplot2.discrete.colour = palette, ggplot2.discrete.fill = palette,
        ggplot2.continuous.colour = function(...) ggplot2::scale_colour_gradientn(..., colours = steps),
        ggplot2.continuous.fill = function(...) ggplot2::scale_fill_gradientn(..., colours = ramp))
      on.exit(options(old))
    }
    out <- draw(plot)
    # ggplotly() leaves the subtitle out.
    subtitle <- plot$labels$subtitle
    if (is.character(subtitle) && length(subtitle) == 1 && nzchar(subtitle)) {
      small <- paste0("<span style=\"font-size: 80%\">", gsub("\n", "<br>", subtitle, fixed = TRUE), "</span>")
      out$x$layout$title$text <- paste(c(out$x$layout$title$text, small), collapse = "<br>")
    }
    out
  }

  chart_line <- function(x) {
    # It explains its choice of trace at every chart.
    built <- suppressMessages(plotly::plotly_build(coloured(x))$x)
    parts <- built[c("data", "layout", "frames")]
    parts$data <- unname(parts$data)
    json(parts[!vapply(parts, is.null, NA)])
  }

  # plotly measures text on a plotting device. One of its own keeps the
  # block's device, and its count of plots, as they were.
  aside <- function(code) {
    before <- grDevices::dev.cur()
    hooks <- list(plot.new = getHook("plot.new"), grid.newpage = getHook("grid.newpage"))
    for (name in names(hooks)) setHook(name, NULL, "replace")
    grDevices::pdf(NULL)
    own <- grDevices::dev.cur()
    on.exit({
      if (own %in% grDevices::dev.list()) grDevices::dev.off(own)
      if (before > 1 && before %in% grDevices::dev.list()) grDevices::dev.set(before)
      for (name in names(hooks)) setHook(name, hooks[[name]], "replace")
    })
    force(code)
  }

  # plotly for R, also in the browser, where a package is fetched when asked for.
  has_plotly <- function() {
    if (requireNamespace("plotly", quietly = TRUE)) return(TRUE)
    if (!nzchar(system.file(package = "webr"))) return(FALSE)
    tryCatch({
      getExportedValue("webr", "install")("plotly", quiet = TRUE)
      requireNamespace("plotly", quietly = TRUE)
    }, error = function(e) FALSE)
  }

  options(substance.chart = function(x) {
    from_ggplot <- inherits(x, "ggplot")
    if (from_ggplot) {
      if (!isTRUE(getOption("substance.interactive"))) return(FALSE)
      # ggiraph first: it keeps the plot as ggplot2 draws it. plotly takes
      # the plots that ggiraph has nothing to point at in.
      if (is.function(live <- getOption("substance.ggiraph"))) {
        size <- if (grDevices::dev.cur() > 1) grDevices::dev.size("in")
        if (aside(live(x, size))) return(TRUE)
      }
      if (!has_plotly()) {
        message("This plot isn't interactive yet: the ggiraph and plotly packages aren't installed.")
        return(FALSE)
      }
    } else if (!inherits(x, c("plotly", "plotly_subplot"))) return(FALSE)
    line <- tryCatch(
      aside(chart_line(if (from_ggplot) as_plotly(x) else x)),
      error = function(e) {
        if (!from_ggplot) stop(e)
        message("This plot can't be made interactive: ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(line)) return(FALSE)
    if (nchar(line) > MAX) {
      message("This chart holds too much data to be interactive (", format(nchar(line) / 1e6, digits = 2),
        " MB). Summarise or sample the data first, for example with count() or slice_sample().")
      return(!from_ggplot)
    }
    cat(MARK, line, "\n", sep = "")
    TRUE
  })
})
options(substance.sinks = 1L, substance.tables = TRUE)
invisible(NULL)
