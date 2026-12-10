out_node <- function(type, ...) {
    node <- list(...)
    class(node) <- c(paste0("out_", type), "out_node")
    node
}

#' format method for nodes
#' @param x a node object to be formatted
#' @param format the desired output format ("plain" or "html" at present)
#' @param width the width of the output
#' @param ... additional arguments
#'
#' @export
format.out_node <- function(x, format = c("plain", "html"), width = 100L, ...) {
    format <- match.arg(format)
    switch(format,
        plain = format_plain(x, width = width),
        html = format_html(x, width = width)
    )
}

#' @keywords internal
format_plain <- function(x, ...) {
    UseMethod("format_plain")
}

format_html <- function(x, ...) {
    paste0("<pre>", paste(format_plain(x, ...), collapse = "\n"), "</pre>")
}

# --- out_table ---------------------------------------------------------------

out_table <- function(mat,
                      col_headers = NULL,
                      row_headers = NULL,
                      digits = 4L,
                      scientific = FALSE,
                      na_replace = "",
                      nan_replace = "|",
                      indent = 3L,
                      col_sep = "   ",
                      justify = "right",
                      separator_after = NULL,
                      caption = NULL,
                      .col_keys = NULL,
                      .row_keys = NULL) {
    stopifnot(is.matrix(mat) || is.data.frame(mat))
    ## Keep data.frames so mixed numeric/character columns survive for the wire
    ## (e.g. estimates as numbers + format_pval strings). Matrices stay matrices.
    if (!is.data.frame(mat)) {
        mat <- as.matrix(mat)
    }
    out_node("table",
        mat = mat,
        col_headers = col_headers,
        row_headers = row_headers,
        digits = as.integer(digits),
        scientific = scientific,
        na_replace = na_replace,
        nan_replace = nan_replace,
        indent = as.integer(indent),
        col_sep = col_sep,
        justify = justify,
        separator_after = as.integer(separator_after %||% integer(0)),
        caption = caption,
        ## Translation keys parallel to col_headers / row_headers: NA where
        ## the header is data (a level or variable name), not fixed text.
        .col_keys = .col_keys,
        .row_keys = .row_keys
    )
}

#' @exportS3Method format_plain out_table
format_plain.out_table <- function(x, ...) {
    mat <- x$mat

    format_col <- function(col) {
        if (is.numeric(col)) {
            fmt_args <- list(col, scientific = x$scientific)
            if (x$digits > 0L) {
                fmt_args$digits <- x$digits
            } else {
                fmt_args$nsmall <- 0L
                fmt_args$big.mark <- ""
            }
            formatted <- do.call(format, fmt_args)
            ## is.na(NaN) is TRUE — keep NaN for nan_replace, only blank true NA
            na_only <- is.na(col)
            if (is.double(col)) na_only <- na_only & !is.nan(col)
            formatted[na_only] <- x$na_replace
            if (!is.null(x$nan_replace)) {
                formatted <- gsub("NaN", x$nan_replace, formatted)
            }
            formatted[grep("NA", formatted)] <- x$na_replace
            formatted
        } else {
            formatted <- as.character(col)
            formatted[is.na(formatted)] <- x$na_replace
            if (!is.null(x$nan_replace)) {
                formatted <- gsub("NaN", x$nan_replace, formatted)
            }
            formatted[grep("NA", formatted)] <- x$na_replace
            formatted
        }
    }

    ## Format a fully-numeric matrix in one pass so digit widths match
    ## across columns (e.g. 5.710 not 5.71 beside 5.843 / 5.977).
    if (is.matrix(mat) && is.numeric(mat)) {
        formatted <- format_col(mat)
        dim(formatted) <- dim(mat)
        mat <- formatted
    } else {
        n_row <- nrow(mat)
        n_col <- ncol(mat)
        is_df <- is.data.frame(mat)
        mat <- matrix(
            vapply(seq_len(n_col), function(j) {
                col <- if (is_df) mat[[j]] else mat[, j]
                format_col(col)
            }, character(n_row)),
            nrow = n_row
        )
    }

    if (!is.null(x$col_headers)) {
        mat <- rbind(x$col_headers, mat)
    }

    if (!is.null(x$row_headers)) {
        corner <- if (!is.null(x$col_headers)) "" else character(0)
        rh <- c(corner, x$row_headers)
        mat <- cbind(rh, mat)
    }

    justify <- x$justify
    if (length(justify) == 1L) justify <- rep(justify, ncol(mat))

    mat <- matrix(
        mapply(
            function(col, j) format(col, justify = j),
            as.data.frame(mat, stringsAsFactors = FALSE),
            justify,
            SIMPLIFY = TRUE
        ),
        nrow = nrow(mat)
    )

    lines <- apply(mat, 1L, function(row) {
        paste0(strrep(" ", x$indent), paste(row, collapse = x$col_sep))
    })

    if (length(x$separator_after) > 0L) {
        total_width <- nchar(lines[1])
        sep_line <- paste0(
            strrep(" ", x$indent),
            strrep("-", total_width - x$indent)
        )
        offset <- 0L
        for (idx in sort(x$separator_after)) {
            pos <- idx + offset + if (!is.null(x$col_headers)) 1L else 0L
            lines <- append(lines, sep_line, after = pos)
            offset <- offset + 1L
        }
    }

    lines
}

# --- text primitives ---------------------------------------------------------

out_with_i18n <- function(node, key = NULL, values = NULL) {
    if (!is.null(key)) node$.i18n_key <- key
    if (!is.null(values)) node$.i18n_values <- values
    node
}

## A translation key and its named values: i18n_ref("a.b", n = "3").
## Used by the .i18n arguments of out_kv(), out_test() and friends.
i18n_ref <- function(key, ...) {
    values <- list(...)
    list(key = key, values = if (length(values) > 0L) values else NULL)
}

## One item of a list value (like "details" in the missing-value header):
## the English text, plus the key and values that translate it.
i18n_item <- function(text, key, ...) {
    c(list(text = text), i18n_ref(key, ...))
}

## English text of plain strings and i18n_item()s alike
i18n_text <- function(items) {
    vapply(items, function(item) {
        if (is.list(item)) item$text else item
    }, character(1L), USE.NAMES = FALSE)
}

out_text <- function(..., .bold = FALSE, .italic = FALSE,
                     .colour = NULL, .css_class = NULL,
                     .key = NULL, .values = NULL) {
    text <- paste0(..., collapse = "")
    out_with_i18n(
        out_node("text",
            text = text,
            .bold = .bold,
            .italic = .italic,
            .colour = .colour,
            .css_class = .css_class
        ),
        .key,
        .values
    )
}

#' @exportS3Method format_plain out_text
format_plain.out_text <- function(x, ...) {
    x$text
}

out_blank <- function(n = 1L) {
    out_node("blank", n = as.integer(n))
}

#' @exportS3Method format_plain out_blank
format_plain.out_blank <- function(x, ...) {
    rep("", x$n)
}

out_bullet <- function(items, indent = 2L, bullet = "* ") {
    out_node("bullet",
        items = items,
        indent = as.integer(indent),
        bullet = bullet
    )
}

#' @exportS3Method format_plain out_bullet
format_plain.out_bullet <- function(x, ...) {
    paste0(strrep(" ", x$indent), x$bullet, x$items)
}

out_indent <- function(node, n = 3L) {
    out_node("indent", node = node, n = as.integer(n))
}

#' @exportS3Method format_plain out_indent
format_plain.out_indent <- function(x, ...) {
    lines <- format_plain(x$node, ...)
    paste0(strrep(" ", x$n), lines)
}

# --- structural primitives ---------------------------------------------------

out_h1 <- function(text, width = 100L, .key = NULL, .values = NULL) {
    out_with_i18n(
        out_node("h1", text = text, width = as.integer(width)),
        .key,
        .values
    )
}

#' @exportS3Method format_plain out_h1
format_plain.out_h1 <- function(x, ...) {
    pad <- floor((x$width - nchar(x$text)) / 2)
    c(
        strrep("=", x$width),
        paste0(strrep(" ", pad), x$text),
        strrep("-", x$width)
    )
}

out_h2 <- function(text, .key = NULL, .values = NULL) {
    out_with_i18n(out_node("h2", text = text), .key, .values)
}

#' @exportS3Method format_plain out_h2
format_plain.out_h2 <- function(x, ...) {
    c(x$text, strrep("-", nchar(x$text)))
}

out_rule <- function(char = "=", width = 100L) {
    stopifnot(nchar(char) == 1L)
    out_node("rule", char = char, width = as.integer(width))
}

#' @exportS3Method format_plain out_rule
format_plain.out_rule <- function(x, ...) {
    strrep(x$char, x$width)
}

out_group <- function(...) {
    nodes <- list(...)
    nodes <- nodes[!vapply(nodes, is.null, logical(1))]
    out_node("group", nodes = nodes)
}

#' @exportS3Method format_plain out_group
format_plain.out_group <- function(x, ...) {
    unlist(lapply(x$nodes, function(node) {
        if (is.character(node)) {
            return(node)
        }
        format_plain(node, ...)
    }))
}

out_doc <- function(..., width = 100L) {
    nodes <- list(...)
    nodes <- nodes[!vapply(nodes, is.null, logical(1))]
    out_node("doc", nodes = nodes, width = as.integer(width))
}

#' @exportS3Method format_plain out_doc
format_plain.out_doc <- function(x, ...) {
    unlist(lapply(x$nodes, function(node) {
        if (is.character(node)) {
            return(node)
        }
        format_plain(node, width = x$width)
    }))
}

out_kv <- function(..., indent = 3L, .i18n = NULL) {
    args <- list(...)
    if (length(args) == 1L && is.list(args[[1]])) {
        pairs <- args[[1]]
    } else {
        pairs <- args
    }
    if (!is.null(.i18n)) stopifnot(length(.i18n) == length(pairs))
    node <- out_node("kv", pairs = pairs, indent = as.integer(indent))
    ## list(label = key, value = i18n_ref(...) or NULL) per pair
    if (!is.null(.i18n)) node$.i18n <- unname(.i18n)
    node
}

#' @exportS3Method format_plain out_kv
format_plain.out_kv <- function(x, ...) {
    keys <- format(paste0(names(x$pairs), ": "), justify = "right")
    paste0(strrep(" ", x$indent), keys, x$pairs)
}

## .i18n: list(name =, null_hyp =, alt_hyp =) of i18n_ref()s.
## extras: plain strings or i18n_item()s (English text plus key).
out_test <- function(name, statistic, parameter, p_value,
                     null_hyp, alt_hyp, extras = NULL, opts = NULL,
                     .i18n = NULL) {
    node <- out_node("test",
        name = name,
        statistic = statistic,
        parameter = parameter,
        p_value = p_value,
        null_hyp = null_hyp,
        alt_hyp = alt_hyp,
        extras = extras,
        opts = opts
    )
    if (!is.null(.i18n)) node$.i18n <- .i18n
    node
}

#' @exportS3Method format_plain out_test
format_plain.out_test <- function(x, ...) {
    stat_parts <- paste0(
        names(x$statistic), " = ",
        format(x$statistic, digits = 5)
    )
    ## Collapse multi-value params that share a name as "df = 2 and 147"
    if (length(x$parameter) == 0L) {
        param_parts <- character(0)
    } else if (length(unique(names(x$parameter))) == 1L &&
        length(x$parameter) > 1L) {
        param_parts <- paste0(
            names(x$parameter)[1L], " = ",
            paste(
                format(unname(x$parameter), digits = 5, trim = TRUE),
                collapse = " and "
            )
        )
    } else {
        param_parts <- paste0(
            names(x$parameter), " = ",
            format(x$parameter, digits = 5)
        )
    }
    pval <- format_pval(x$p_value, x$opts %||% list(min_pval = 2.2e-16))
    pval_prefix <- if (startsWith(pval, "<")) "" else "= "

    stat_line <- paste0(
        "   ",
        paste(c(stat_parts, param_parts), collapse = ", "),
        ", p-value ", pval_prefix, pval
    )

    c(
        x$name,
        "",
        stat_line,
        "",
        paste0("          Null Hypothesis: ", x$null_hyp),
        paste0("   Alternative Hypothesis: ", x$alt_hyp),
        if (!is.null(x$extras)) c("", i18n_text(x$extras))
    )
}

out_table_tri <- function(mat, names, digits = 3L) {
    stopifnot(is.matrix(mat), nrow(mat) == ncol(mat))
    out_node("table_tri",
        mat = mat,
        names = names,
        digits = as.integer(digits)
    )
}

#' @exportS3Method format_plain out_table_tri
format_plain.out_table_tri <- function(x, ...) {
    mat <- x$mat
    mat[!lower.tri(mat)] <- NA
    mat <- mat[-1, , drop = FALSE]
    mat <- format(mat, digits = x$digits)
    mat[grep("NA", mat)] <- ""
    mat[grep("NaN", mat)] <- ""

    full <- cbind(c("", x$names[-1]), rbind(x$names, mat))
    full <- full[, -ncol(full)]
    full <- matrix(
        apply(full, 2, function(col) format(col, justify = "right")),
        nrow = nrow(full)
    )

    apply(full, 1, function(row) paste0("   ", paste(row, collapse = "   ")))
}

out_table_pairwise <- function(mat, levels = NULL, digits = 4L, indent = 1L) {
    stopifnot(is.matrix(mat) || is.data.frame(mat))
    mat <- as.matrix(mat)
    out_node("table_pairwise",
        mat = mat,
        levels = levels,
        digits = as.integer(digits),
        indent = as.integer(indent)
    )
}

#' @exportS3Method format_plain out_table_pairwise
format_plain.out_table_pairwise <- function(x, ...) {
    mat <- x$mat

    mat_fmt <- matrix(
        apply(mat, 2, function(col) format(col, justify = "right")),
        nrow = nrow(mat)
    )

    lines <- apply(mat_fmt, 1, function(row) paste(row, collapse = "   "))
    sep_line <- strrep("-", nchar(lines[1]))

    # Insert separator after header
    lines <- c(lines[1], sep_line, lines[-1])

    # Insert group breaks
    if (!is.null(x$levels) && length(x$levels) > 2L) {
        rl <- (length(x$levels) - 1L):1L
        rl <- cumsum(rl) + 2L # +2 for header + separator
        for (i in rev(rl)) {
            if (i <= length(lines)) {
                lines[i] <- paste0(lines[i], "\n")
            }
        }
    }

    paste0(strrep(" ", x$indent), lines)
}

# --- bridge utilities --------------------------------------------------------

flatten_node <- function(x, width = 100L) {
    if (is.character(x)) {
        return(x)
    }
    format_plain(x, width = width)
}
