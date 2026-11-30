#' Plot a measure over time for chosen authorities
#'
#' Draws one line per local authority from any table returned by this
#' package, and returns a `ggplot` object that you can add to in the usual
#' way.
#'
#' @param data A table returned by this package.
#' @param la Local authorities to show, by name or ONS code.
#' @param region Regions to show; every authority in them gets a line. See
#'   [sh_regions()].
#' @param county,combined_authority Counties or combined authorities to
#'   show; every authority in them gets a line. See [sh_counties()].
#' @param measure Which measure to plot. For a long table, one or more
#'   values of its `measure` or `code` column. For a wide table, one or
#'   more column names. Several measures are drawn in separate panels.
#' @param years Financial years to show, by starting year.
#' @param value The column that holds the figures. Use `"value_real"`
#'   after [sh_deflate()] or `"per_person"` after [sh_per_person()].
#'
#' @details
#' If the table has several rows for an authority in one period, for
#' example sales split by scheme, they are added together and a message
#' says so. Filter the table first to plot one category.
#'
#' With more than eight authorities the lines are drawn in one colour and
#' the legend is left out.
#'
#' @return A `ggplot` object.
#' @seealso [sh_map()] for a map of one year; [sh_compare()] for the same
#'   comparison as a table.
#' @export
#' @examples
#' sales <- data.frame(
#'   la_code = rep(c("E09000012", "E09000019"), each = 3),
#'   la_name = rep(c("Hackney", "Islington"), each = 3),
#'   year = rep(2000:2002, 2),
#'   value = c(410, 520, 610, 380, 450, 500)
#' )
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   sh_plot(sales, la = c("Hackney", "Islington"), years = 2000:2002) +
#'     ggplot2::labs(y = "Right to Buy sales")
#' }
sh_plot <- function(data, la = NULL, region = NULL, measure = NULL,
                    years = NULL, value = "value", county = NULL,
                    combined_authority = NULL) {
  rlang::check_installed("ggplot2", reason = "to draw plots.")
  d <- tidy_for_chart(data, la, region, measure, years, value, county, combined_authority)
  x <- d$data
  n_la <- length(unique(x$la_name))
  many <- n_la > 8L

  p <- ggplot2::ggplot(x, ggplot2::aes(x = .data$x, y = .data$value, group = .data$la_name))
  if (many) {
    p <- p + ggplot2::geom_line(colour = "#4D4D4D", alpha = 0.5, linewidth = 0.4, na.rm = TRUE)
    cli::cli_inform(c("i" = "{n_la} authorities: lines share one colour and the legend is left out."))
  } else {
    p <- p +
      ggplot2::geom_line(ggplot2::aes(colour = .data$la_name), linewidth = 0.8, na.rm = TRUE) +
      ggplot2::geom_point(ggplot2::aes(colour = .data$la_name), size = 1.6, na.rm = TRUE) +
      ggplot2::scale_colour_manual(values = chart_colours(n_la)) +
      ggplot2::labs(colour = NULL)
  }
  if (d$dated) {
    p <- p + ggplot2::scale_x_date() + ggplot2::labs(x = NULL)
  } else {
    yrs <- sort(unique(x$x))
    brk <- yrs[yrs %in% pretty(yrs, n = min(length(yrs), 8L))]
    if (!length(brk)) brk <- yrs
    p <- p + ggplot2::scale_x_continuous(breaks = brk, labels = year_label(brk)) +
      ggplot2::labs(x = "Financial year")
  }
  p <- p +
    ggplot2::scale_y_continuous(labels = chart_number) +
    ggplot2::labs(y = d$ylab, caption = d$caption) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank(),
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA),
                   plot.caption = ggplot2::element_text(hjust = 0, colour = "#4D4D4D"))
  if (length(unique(x$measure)) > 1L) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$measure), scales = "free_y",
                                 labeller = ggplot2::label_wrap_gen(width = 45))
  }
  p
}

# Colours that stay distinct for readers with colour-blindness (Okabe-Ito).
chart_colours <- function(n) {
  c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#000000", "#F0E442")[seq_len(n)]
}

# "council_stock" -> "Council stock", keeping common abbreviations upper case.
chart_title <- function(x) {
  x <- gsub("_", " ", x, fixed = TRUE)
  x <- sub("^ha ", "housing association ", x)
  for (a in c("rtb", "hra", "epc", "gf", "ta", "la", "lsvt", "gbp")) {
    x <- gsub(paste0("\\b", a, "\\b"), toupper(a), x)
  }
  paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
}

chart_wrap <- function(x, width) {
  vapply(x, function(s) paste(strwrap(s, width), collapse = "\n"), character(1), USE.NAMES = FALSE)
}

chart_number <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

# Shared by sh_plot() and sh_map(): filter, pick the measure, and leave one
# row per authority, period and measure.
tidy_for_chart <- function(data, la, region, measure, years, value,
                           county = NULL, combined_authority = NULL,
                           call = rlang::caller_env()) {
  check_frame(data, call)
  src <- attr(data, "sh_source")
  notes <- tryCatch(sh_notes(data), error = function(e) NULL)
  original <- data
  measure <- measure_as_named(check_names(measure, "measure", call), data)
  years <- check_years(years, call = call)
  if (!is.character(value) || length(value) != 1L || is.na(value)) {
    cli::cli_abort("{.arg value} must be the name of one column.",
                   class = "socialhousingR_bad_argument", call = call)
  }
  data <- as.data.frame(data, stringsAsFactors = FALSE)
  data <- sh_areas(data, la, region, county, combined_authority)

  long <- value %in% names(data)
  if (long) {
    keys <- intersect(c("measure", "code"), names(data))
    if (!is.null(measure)) {
      if (!length(keys)) {
        cli::cli_abort("This table has no {.field measure} column to choose {.arg measure} from.",
                       class = "socialhousingR_bad_argument", call = call)
      }
      hit <- Reduce(`|`, lapply(keys, function(k) tolower(data[[k]]) %in% tolower(measure)))
      if (!any(hit)) {
        have <- unique(unlist(lapply(keys, function(k) data[[k]])))
        near <- near_matches(measure, have)
        cli::cli_abort(c(
          "{.val {measure}} is not a measure in this table.",
          "i" = if (length(near)) "Did you mean {.val {near}}?" else
            "It holds {.val {utils::head(have, 6)}}."
        ), class = "socialhousingR_bad_argument", call = call)
      }
      data <- data[hit, , drop = FALSE]
    }
    data$.measure <- if (length(keys)) as.character(data[[keys[1]]]) else value
    data$.value <- data[[value]]
  } else {
    if (!identical(value, "value")) {
      cli::cli_abort("Column {.val {value}} is not in the table.",
                     class = "socialhousingR_bad_argument", call = call)
    }
    # A table holding one measure needs no telling which to draw.
    known <- intersect(attr(data, "sh_notes")$name, names(data))
    # Nor does one holding a few: each gets its own panel.
    if (is.null(measure) && length(known) >= 1L && length(known) <= 6L) measure <- known
    if (is.null(measure)) {
      cli::cli_abort(c(
        "For a wide table, name the column or columns to use with {.arg measure}.",
        "i" = "For example {.code measure = \"a1a\"}."
      ), class = "socialhousingR_bad_argument", call = call)
    }
    cols <- names(data)[match(tolower(measure), tolower(names(data)))]
    if (anyNA(cols)) {
      cli::cli_abort("Column {.val {measure[is.na(cols)]}} is not in the table.",
                     class = "socialhousingR_bad_argument", call = call)
    }
    id <- data[setdiff(names(data), cols)]
    data <- do.call(rbind, lapply(cols, function(cc) {
      cbind(id, .measure = cc, .value = data[[cc]], stringsAsFactors = FALSE)
    }))
  }
  if (!is.numeric(data$.value)) {
    cli::cli_abort("The figures to plot are not numbers.",
                   class = "socialhousingR_bad_argument", call = call)
  }

  if (!is.null(years)) {
    check_years_found(years, data$year, "plot", call)
    data <- data[data$year %in% years, , drop = FALSE]
  }

  # Quarterly tables are plotted by date; annual ones by financial year.
  dated <- "period_start" %in% names(data) && "frequency" %in% names(data) &&
    any(data$frequency %in% c("quarterly", "monthly"))
  data$.x <- if (dated) as.Date(data$period_start) else data$year

  grp <- interaction(data$la_name, data$.x, data$.measure, drop = TRUE, lex.order = TRUE)
  if (anyDuplicated(grp)) {
    first <- !duplicated(grp)
    total <- tapply(data$.value, grp, sum)
    differ <- setdiff(names(data), c(".value", value, "raw", "flag"))
    differ <- differ[vapply(differ, function(k) {
      any(tapply(as.character(data[[k]]), grp, function(v) length(unique(v)) > 1L))
    }, logical(1))]
    cli::cli_inform(c(
      "i" = "Rows were added together to give one figure per authority and period.",
      "i" = if (length(differ)) "They differ by {.field {differ}}. Filter first to plot one category."
    ))
    data <- data[first, , drop = FALSE]
    data$.value <- as.numeric(total[as.character(grp[first])])
  }

  out <- data.frame(la_code = data$la_code, la_name = data$la_name, year = data$year,
                    x = data$.x, measure = data$.measure, value = data$.value,
                    stringsAsFactors = FALSE)
  out <- out[order(out$measure, out$la_name, out$x), , drop = FALSE]
  # Do not stretch the axis over years with nothing to show.
  if (any(!is.na(out$value))) {
    span <- range(out$x[!is.na(out$value)])
    out <- out[out$x >= span[1] & out$x <= span[2], , drop = FALSE]
  }
  rownames(out) <- NULL
  if (!nrow(out) || all(is.na(out$value))) {
    cli::cli_abort("There are no figures to plot for this choice.",
                   class = "socialhousingR_no_data", call = call)
  }
  # Say what each measure means, with the publisher's code in brackets.
  from <- source_line(original, unique(out$measure))
  # Axis and panel titles use the plain name; the caption says what each
  # measure means, with the publisher's code in brackets.
  meaning <- NULL
  if (!is.null(notes)) {
    used <- notes[notes$name %in% unique(out$measure), , drop = FALSE]
    used <- used[used$note != used$name, , drop = FALSE]
    if (nrow(used)) {
      meaning <- chart_wrap(paste0(chart_title(used$name), ": ", used$note), 100)
    }
  }
  out$measure <- chart_title(out$measure)
  ms <- unique(out$measure)
  ylab <- if (length(ms) == 1L && !identical(ms, "Value")) ms else NULL
  if (identical(value, "value_real")) ylab <- paste(c(ylab, "(real terms)"), collapse = " ")
  if (identical(value, "per_person")) ylab <- paste(c(ylab, "per person"), collapse = " ")
  if (!is.null(from)) cli::cli_inform(c("i" = "Source: {from}"))
  list(data = out, dated = dated, ylab = ylab,
       caption = if (!is.null(from) || !is.null(meaning)) {
         paste(c(meaning, if (!is.null(from)) paste("Source:", from)), collapse = "\n")
       })
}
