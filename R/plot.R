#' Plot a measure over time for chosen authorities
#'
#' Draws one line per local authority from any table returned by this
#' package, and returns a `ggplot` object that you can add to in the usual
#' way.
#'
#' @param data A table returned by this package.
#' @param la Local authorities to show, by name or ONS code. A minus
#'   sign in front leaves them out: `la = -c("Hackney", "Islington")`.
#' @param region Regions to show; every authority in them gets a line.
#'   `sh_areas()` lists them.
#' @param county,combined_authority Counties or combined authorities to
#'   show; every authority in them gets a line. `sh_areas()` lists them.
#' @param variable Which figures to plot: the name of a column, such as
#'   `"waiting_list"`, or of several. Tables from [sh_load()] have a
#'   column for each set of figures, and a table with many columns needs
#'   this. (A reader's table with one figure to a row has a `measure`
#'   column instead, and this picks from its values.) Several are drawn in
#'   separate panels.
#' @param measure The earlier name of `variable`. Still accepted.
#' @param years Financial years to show, by starting year.
#' @param value The column that holds the figures. Use `"value_real"`
#'   after [sh_deflate()] or `"per_person"` after [sh_per_person()].
#' @param smooth `TRUE` draws each line as a smooth curve through its
#'   figures, without the points. The curve passes through every figure
#'   and does not overshoot between them.
#' @param summarise What to do with the years, when you want one figure
#'   for each place and not a line over time: `"total"` adds the years
#'   together, `"average"` gives the yearly average and `"change"` gives
#'   the percentage change from the first year to the last. The chart is
#'   then a bar for each place. Councils that have since merged are counted
#'   together. A total needs a figure for every year, an average uses the
#'   years there are, and a change needs the first year and the last. A
#'   rent or a rate can be averaged but not added. The change in a figure
#'   that is itself a percentage is given in percentage points.
#' @param rank `TRUE` draws one year as a dot for each place, in order
#'   from the lowest figure to the highest, with the three highest named.
#'   It shows how far the ends are from the middle. The year is the one
#'   given in `years`, or the latest in the table. With 30 places or
#'   fewer, every place is named.
#' @param min_base With `rank = TRUE`, leaves out places whose figure
#'   rests on very little: one named number, the name being a column of
#'   `data` and the number the least it may be, such as
#'   `min_base = c(council_stock = 1000)`.
#' @param cite `TRUE` (the default) puts the source under the chart, with
#'   what the figure measures. `FALSE` leaves the caption off, for when
#'   you want to write your own with `+ ggplot2::labs(caption = ...)`.
#'   [sh_cite()] gives the wording for the source.
#'
#' @details
#' If the table has several rows for an authority in one period, for
#' example sales split by scheme, they are added together and a message
#' says so. Filter the table first to plot one category.
#'
#' With more than twelve authorities the lines are drawn in one colour and
#' the legend is left out.
#'
#' @return A `ggplot` object.
#' @seealso [sh_map()] for a map of one year; [sh_compare()] for the same
#'   comparison as a table.
#' @examplesIf interactive()
#' x <- sh_lahs(c("rtb sales", "council stock", "waiting list", "vacancy rate"))
#'
#' # 1. Right to Buy in two boroughs: the 1980s peaks and the revival after the
#' # higher discounts of April 2012
#' sh_plot(x, la = c("Hackney", "Islington"), variable = "rtb_sales")
#'
#' # 2. Waiting lists either side of the Localism Act 2011
#' sh_plot(x, la = c("Hammersmith and Fulham", "Islington"), variable = "waiting_list",
#'         years = 2005:2020)
#'
#' # 3. A region or county gives every authority in it a line
#' sh_plot(x, region = "London", variable = "council_stock", years = 2010:2024)
#' sh_plot(x, county = "Kent", variable = "waiting_list")
#'
#' # 4. Several measures get a panel each
#' sh_plot(x, la = "Southwark", variable = c("council_stock", "rtb_sales"))
#'
#' # 5. Every council in a row, lowest to highest, for one year
#' sh_plot(x, variable = "vacancy_rate", years = 2024, rank = TRUE,
#'         min_base = c(council_stock = 1000))
#'
#' # It is a ggplot, so change anything you like
#' sh_plot(x, la = c("Hackney", "Islington"), variable = "vacancy_rate") +
#'   ggplot2::labs(title = "Empty council homes", y = "Per cent of stock") +
#'   ggplot2::theme(legend.position = "top")
#' @export
sh_plot <- function(data, la = NULL, region = NULL, variable = NULL,
                    years = NULL, value = "value", county = NULL,
                    combined_authority = NULL, cite = TRUE, measure = NULL,
                    summarise = NULL, smooth = FALSE, rank = FALSE, min_base = NULL) {
  measure <- use_variable(variable, measure)
  summarise <- check_summarise(summarise)
  check_flag(smooth, "smooth")
  check_flag(rank, "rank")
  if (rank && !is.null(summarise)) {
    cli::cli_abort(c(
      "Give {.arg rank} or {.arg summarise}, not both.",
      "i" = "{.arg summarise} already draws the places in order, as bars."
    ), class = "socialhousingR_bad_argument")
  }
  if (!rank && !is.null(min_base)) {
    cli::cli_abort("{.arg min_base} is used with {.code rank = TRUE}.", class = "socialhousingR_bad_argument")
  }
  rlang::check_installed("ggplot2", reason = "to draw plots.")
  check_frame(data)
  check_flag(cite, "cite")
  whole <- data
  pl <- leave_places_out(data, place_arg(rlang::enquo(la)), place_arg(rlang::enquo(region)),
                         place_arg(rlang::enquo(county)), place_arg(rlang::enquo(combined_authority)))
  data <- pl$data; la <- pl$la; region <- pl$region; county <- pl$county
  combined_authority <- pl$combined_authority
  d <- tidy_for_chart(data, la, region, measure, years, value, county, combined_authority)
  d$caption <- paste(c(d$caption, left_caption(pl$left_names)), collapse = "\n")
  x <- d$data
  if (!is.null(summarise)) return(plot_period(d, summarise, cite))
  if (rank) return(plot_rank(d, whole, min_base, cite))
  n_la <- length(unique(x$la_name))
  many <- n_la > 12L
  what <- if ("area_type" %in% names(data) && !all(data$area_type == "la")) "areas" else "authorities"

  # One place and several variables in the same unit: a line for each
  # variable on one chart. Otherwise a line for each place, and a panel
  # for each variable.
  n_var <- length(unique(x$measure))
  together <- n_la == 1L && n_var > 1L && n_var <= 12L && !is.null(d$units) &&
    length(unique(d$units)) == 1L && !anyNA(d$units)
  x$series <- if (together) x$measure else x$la_name
  if (together) {
    d$unit <- d$units[1]; d$ylab <- d$units[1]
    # A line saying what each of many variables is would fill the page:
    # keep the source.
    if (n_var > 3L && !is.null(d$caption)) {
      lines <- strsplit(d$caption, "\n", fixed = TRUE)[[1]]
      from <- grep("^Source: ", lines)
      if (length(from)) d$caption <- paste(lines[from[1]:length(lines)], collapse = "\n")
    }
  }
  line <- if (smooth) smooth_series(x) else x
  p <- ggplot2::ggplot(x, ggplot2::aes(x = .data$x, y = .data$value, group = .data$series))
  if (many) {
    p <- p + ggplot2::geom_line(data = line, colour = "#4D4D4D", alpha = 0.5, linewidth = 0.4, na.rm = TRUE)
    cli::cli_inform(c("i" = "{n_la} {what}: lines share one colour and the legend is left out."))
  } else {
    p <- p +
      ggplot2::geom_line(data = line, ggplot2::aes(colour = .data$series), linewidth = 0.8, na.rm = TRUE) +
      (if (!smooth) ggplot2::geom_point(ggplot2::aes(colour = .data$series), size = 1.6, na.rm = TRUE)) +
      ggplot2::scale_colour_manual(values = chart_colours(length(unique(x$series)))) +
      ggplot2::labs(colour = NULL)
    # A long legend is set in three columns so that it is not cut off.
    if (sum(nchar(unique(x$series))) > 60L) p <- p + ggplot2::guides(colour = ggplot2::guide_legend(ncol = 3))
  }
  if (d$dated) {
    p <- p + ggplot2::scale_x_date() + ggplot2::labs(x = NULL)
  } else {
    yrs <- sort(unique(x$x))
    panels <- if (together) 1L else length(unique(x$measure))
    brk <- yrs[yrs %in% pretty(yrs, n = min(length(yrs), if (panels > 1L) 4L else 8L))]
    if (!length(brk)) brk <- yrs
    p <- p + ggplot2::scale_x_continuous(breaks = brk, labels = fy_label(brk)) +
      ggplot2::labs(x = "Financial year")
  }
  p <- p +
    ggplot2::scale_y_continuous(labels = chart_labels(d$unit)) +
    ggplot2::labs(title = if (is.null(d$title)) d$where else d$title,
                  subtitle = if (n_la > 12L && !is.null(d$title)) d$where, y = d$ylab,
                  caption = if (cite) d$caption) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "bottom", panel.grid.minor = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold", size = 14),
                   plot.title.position = "plot", plot.caption.position = "plot",
                   plot.subtitle = ggplot2::element_text(colour = "#4D4D4D"),
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA),
                   plot.caption = ggplot2::element_text(hjust = 0, colour = "#4D4D4D", size = 8.5,
                                                        lineheight = 1.1))
  if (length(unique(x$measure)) > 1L && !together) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$measure), scales = "free_y",
                                 labeller = ggplot2::label_wrap_gen(width = 45))
  }
  p
}

# Colours that stay distinct for readers with colour-blindness (Okabe-Ito).
chart_colours <- function(n) {
  c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#E69F00", "#56B4E9", "#000000", "#F0E442",
    "#882255", "#44AA99", "#332288", "#999999")[seq_len(n)]
}

# What the figure is, in a line or two: the publisher's description, or
# for a figure this package worked out, what it is and the formula.
chart_meaning <- function(used) {
  if (is.null(used) || !nrow(used)) return(NULL)
  one <- function(name, meaning, many) {
    if (is.na(meaning) || !nzchar(meaning) || identical(meaning, name)) return(NULL)
    calc <- regmatches(meaning, regexpr("Calculated by socialhousingR: [^.]*(\\.[0-9][^.]*)*", meaning))
    first <- sub("\\. Calculated by socialhousingR:.*$", "", meaning)
    first <- sub("^([^.]*(\\.[0-9][^.]*)*)\\..*$", "\\1", first)
    first <- trimws(gsub("\\s*\\(using the Census definition[^)]*\\)", "", first))
    txt <- paste0(first, ".", if (length(calc)) paste0(" ", sub("Calculated by socialhousingR", "Calculated", calc), "."))
    if (many) txt <- paste0(chart_title(name), ": ", txt)
    paste(strwrap(txt, 105), collapse = "\n")
  }
  out <- unlist(Map(one, used$name, used$meaning, nrow(used) > 1L), use.names = FALSE)
  if (length(out)) out else NULL
}

# The unit to print on an axis or legend, when it can be told.
chart_unit <- function(names, used, value) {
  if (identical(value, "per_person")) return(NULL)
  text <- tolower(paste(c(names, if (!is.null(used)) used$meaning), collapse = " "))
  nm <- tolower(paste(names, collapse = " "))
  if (length(names) != 1L) return(NULL)
  if (grepl("_rate$|_share$|percent|proportion", nm) || grepl("as a percentage|percentage of", text)) return("%")
  if (grepl("pounds per week|weekly|per week", text)) return("\u00a3 per week")
  # The finance series and the LAHS totals of prices and discounts are in
  # thousands of pounds, and the axis has to say so.
  cat <- sh_extdata("measures.csv")
  finance <- tolower(names) %in% tolower(cat$name[cat$source == "finance"])
  if (finance || grepl("000's|thousands? of pounds|gbp thousands|\u00a3 ?000", text)) return("\u00a3 thousand")
  if (grepl("price|discount|arrears|spend|expenditure|income|receipts|pounds|gbp|rent roll|rents \\(gross\\)", text)) return("\u00a3")
  if (grepl("household|waiting list|register", text)) return("Households")
  if (grepl("dwelling|homes|stock|units|vacant|sold|sales|completed|started", text)) return("Homes")
  NULL
}

# Numbers on an axis or legend, written for their unit.
chart_labels <- function(unit) {
  if (identical(unit, "%")) return(function(x) ifelse(is.na(x), "", paste0(format(round(x, 1), nsmall = 1, trim = TRUE), "%")))
  if (identical(unit, "\u00a3 thousand")) return(chart_number)
  if (!is.null(unit) && startsWith(unit, "\u00a3")) return(function(x) ifelse(is.na(x), "", paste0("\u00a3", chart_number(x))))
  chart_number
}

# "Source: MHCLG, Local Authority Housing Statistics (a1a)"
chart_source <- function(from) {
  if (is.null(from)) return(NULL)
  x <- from
  x <- sub("^LAHS", "MHCLG, Local Authority Housing Statistics", x)
  x <- sub("^Regulator of Social Housing SDR.*$", "Regulator of Social Housing, Statistical Data Return", x)
  x <- sub("^Affordable housing supply open data", "MHCLG, affordable housing supply open data", x)
  x <- sub("^(Live Table|Revenue outturn|Capital outturn|Social housing sales)", "MHCLG, \\1", x)
  x <- sub("^CORE lettings", "MHCLG, CORE social housing lettings", x)
  paste(strwrap(paste0("Source: ", x, "."), 105), collapse = "\n")
}

# Where the chart is about, for a subtitle: "London", "Kent", "Hackney and
# Islington", or "England" when nothing was chosen.
chart_where <- function(la, region, county, combined_authority, out) {
  parts <- character()
  if (!is.null(region)) {
    reg <- regions_list()
    parts <- c(parts, reg$region_name[match(resolve_region(region), reg$region_code)])
  }
  if (!is.null(county)) {
    cty <- list_groups("county")
    parts <- c(parts, cty$county_name[match(resolve_group(county, "county"), cty$county_code)])
  }
  if (!is.null(combined_authority)) {
    ca <- list_groups("combined_authority")
    parts <- c(parts, paste(ca$combined_authority_name[match(
      resolve_group(combined_authority, "combined_authority"), ca$combined_authority_code)],
      "Combined Authority"))
  }
  if (!is.null(la)) {
    nm <- unique(out$la_name)
    parts <- c(parts, if (length(nm) <= 3L) nm else paste(length(nm), "local authorities"))
  }
  if (!length(parts)) return("England")
  if (length(parts) == 1L) return(parts)
  paste0(paste(parts[-length(parts)], collapse = ", "), " and ", parts[length(parts)])
}

# "council_stock" -> "Council stock", keeping common abbreviations upper case.
chart_title <- function(x) {
  x <- gsub("_", " ", x, fixed = TRUE)
  x <- sub("^ha ", "housing association ", x)
  x <- sub("\\b((supported )?(social |affordable )?rent) (net|gross|formula)\\b", "\\1, \\4", x)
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
        cli::cli_abort("This table has no {.field measure} column to choose {.arg variable} from.",
                       class = "socialhousingR_bad_argument", call = call)
      }
      hit <- Reduce(`|`, lapply(keys, function(k) tolower(data[[k]]) %in% tolower(measure)))
      if (!any(hit)) {
        have <- unique(unlist(lapply(keys, function(k) data[[k]])))
        near <- near_matches(measure, have)
        cli::cli_abort(c(
          "{.val {measure}} is not a variable in this table.",
          "i" = if (length(near)) "Did you mean {.val {near}}?" else
            "It holds {.val {utils::head(have, 6)}}."
        ), class = "socialhousingR_bad_argument", call = call)
      }
      data <- data[hit, , drop = FALSE]
    }
    # A wide table holding one measure, deflated or put per person: the
    # chart is named after the measure and not after the worked-out column.
    known <- intersect(attr(original, "sh_notes")$name, names(data))
    worked <- value %in% c("value_real", "per_person") && length(known) == 1L
    data$.measure <- if (length(keys)) as.character(data[[keys[1]]]) else if (worked) known else value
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
      have <- intersect(attr(data, "sh_notes")$name, names(data))
      have <- have[vapply(data[have], is.numeric, logical(1))]
      # The familiar ones first, where the table has them.
      have <- c(intersect(c("council_stock", "waiting_list", "rtb_sales"), have),
                setdiff(have, c("council_stock", "waiting_list", "rtb_sales")))
      eg <- if (length(have)) have[1] else "council_stock"
      cli::cli_abort(c(
        "Say which column to plot with {.arg variable}.",
        "i" = if (length(have)) "This table has {length(have)} columns of figures, such as {.field {utils::head(have, 3)}}.",
        "i" = "For example {.code variable = \"{eg}\"}. {.fn sh_find} searches the columns in plain words."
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
    check_years_found(years, data$year_start, "plot", call)
    data <- data[data$year_start %in% years, , drop = FALSE]
  }

  # Quarterly tables are plotted by date; annual ones by financial year.
  dated <- "period_start" %in% names(data) && "frequency" %in% names(data) &&
    any(data$frequency %in% c("quarterly", "monthly"))
  data$.x <- if (dated) as.Date(data$period_start) else data$year_start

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

  out <- data.frame(la_code = data$la_code, la_name = data$la_name, year_start = data$year_start,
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
  # The words on the chart: a plain title, where and when, the unit, and a
  # short caption saying what the figure is and where it came from.
  from <- source_line(original, unique(out$measure))
  used <- if (is.null(notes)) NULL else notes[notes$name %in% unique(out$measure), , drop = FALSE]
  what <- chart_meaning(used)
  unit <- chart_unit(unique(out$measure), used, value)
  units <- vapply(unique(out$measure), function(m) {
    u <- chart_unit(m, if (is.null(used)) NULL else used[used$name == m, , drop = FALSE], value)
    if (is.null(u)) NA_character_ else u
  }, character(1))
  out$measure <- chart_title(out$measure)
  ms <- unique(out$measure)
  title <- if (length(ms) == 1L && !identical(ms, "Value")) ms else NULL
  if (identical(value, "value_real") && !is.null(title)) {
    # sh_deflate() records the year whose prices the figures are in.
    base <- if ("price_year" %in% names(original)) unique(stats::na.omit(original$price_year)) else character()
    title <- paste0(title, if (length(base) == 1L) paste0(" (real terms, ", base, " prices)") else " (real terms)")
  }
  if (identical(value, "per_person") && !is.null(title)) title <- paste(title, "per person")
  if (!is.null(from)) cli::cli_inform(c("i" = "Source: {from}"))
  credit <- chart_source(from)
  list(data = out, dated = dated, title = title, unit = unit, units = unname(units),
       ylab = if (is.null(unit)) title else unit,
       where = chart_where(la, region, county, combined_authority, out),
       caption = if (length(c(what, credit))) paste(c(what, credit), collapse = "\n"))
}

# What to do with several years: nothing, add them up or average them.
check_summarise <- function(summarise, call = rlang::caller_env()) {
  if (is.null(summarise)) return(NULL)
  words <- c(total = "total", sum = "total", cumulative = "total", add = "total",
             average = "average", mean = "average", avg = "average",
             change = "change", difference = "change")
  ok <- is.character(summarise) && length(summarise) == 1L && !is.na(summarise) &&
    tolower(summarise) %in% names(words)
  if (!ok) {
    cli::cli_abort(c(
      "{.arg summarise} must be {.val total}, {.val average} or {.val change}.",
      "i" = "{.val total} adds the years together. {.val average} gives the yearly average.",
      "i" = "{.val change} gives the change from the first year to the last."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  unname(words[tolower(summarise)])
}

# One figure for each place over the years in `x` (a table from
# tidy_for_chart()): the total, or the yearly average. Councils that have
# since merged are first added together on today's code, year by year,
# unless `additive` is FALSE (a rent or a rate cannot be added). A total
# needs a figure for every year, and an average uses the years there are.
# A change is from the first year to the last and needs a figure for both:
# a percentage, or the difference in percentage points when `points` is
# TRUE (for a figure that is itself a percentage).
summarise_period <- function(x, how, additive = TRUE, points = FALSE) {
  cur <- current_codes(x$la_code, x$la_name)
  if (additive) {
    x$la_code <- cur$code; x$la_name <- cur$name
  } else {
    same <- recoded(x$la_code); swap <- same != x$la_code & !is.na(same)
    x$la_name[swap] <- cur$name[swap]; x$la_code <- same
  }
  key <- ifelse(is.na(x$la_code), x$la_name, x$la_code)
  cell <- paste(key, x$year_start, sep = "\r")
  # merged councils, within a year: every part has to have a figure
  by_year <- data.frame(key = key, la_code = x$la_code, la_name = x$la_name, year_start = x$year_start,
                        stringsAsFactors = FALSE)[!duplicated(cell), ]
  by_year$value <- as.numeric(tapply(x$value, cell, sum)[paste(by_year$key, by_year$year_start, sep = "\r")])
  years <- sort(unique(by_year$year_start))
  places <- by_year[!duplicated(by_year$key), c("key", "la_code", "la_name")]
  have <- as.integer(tapply(!is.na(by_year$value), by_year$key, sum)[places$key])
  total <- as.numeric(tapply(by_year$value, by_year$key, sum, na.rm = TRUE)[places$key])
  places$years <- as.integer(have)
  places$value <- if (how == "total") {
    ifelse(have == length(years), as.numeric(total), NA_real_)
  } else if (how == "average") {
    ifelse(have > 0L, as.numeric(total) / have, NA_real_)
  } else {
    at <- function(y) by_year$value[match(paste(places$key, y, sep = "\r"),
                                          paste(by_year$key, by_year$year_start, sep = "\r"))]
    first <- at(min(years)); last <- at(max(years))
    if (points) last - first else ifelse(!is.na(first) & first > 0, 100 * (last / first - 1), NA_real_)
  }
  places$key <- NULL
  attr(places, "span") <- range(years)
  attr(places, "n_years") <- length(years)
  attr(places, "partial") <- if (how == "change") sum(have > 0L & is.na(places$value)) else
    sum(have > 0L & have < length(years))
  rownames(places) <- NULL
  places
}

# "total 2010-11 to 2024-25", for a subtitle.
period_label <- function(how, span) {
  if (span[1] == span[2]) return(fy_label(span[1]))
  paste0(how, " ", fy_label(span[1]), " to ", fy_label(span[2]))
}

# "Total of the 15 years 2010-11 to 2024-25." for a caption.
# "Percentage change between 2009-10 and 2024-25." for a change.
period_caption <- function(how, span, n, points = FALSE) {
  if (span[1] == span[2]) return(NULL)
  if (how == "change") {
    return(paste0(if (points) "Change in percentage points" else "Percentage change", " between ",
                  fy_label(span[1]), " and ", fy_label(span[2]), "."))
  }
  years <- paste0(n, " years ", fy_label(span[1]), " to ", fy_label(span[2]))
  if (how == "total") paste0("Total of the ", years, ".") else paste0("Yearly average over the ", years, ".")
}

# The unit a change is in: a percentage, or percentage points for a figure
# that is itself a percentage.
change_points <- function(unit) isTRUE(grepl("^%$", unit))
change_unit <- function(unit) if (change_points(unit)) "percentage points" else "% change"

# A rent or a rate cannot be added across councils or years.
period_addable <- function(unit) is.null(unit) || !isTRUE(grepl("^%$|per week$", unit))

# Tell the reader what a total or average rests on.
period_notes <- function(s, how) {
  partial <- attr(s, "partial")
  if (partial > 0L && how == "total") {
    cli::cli_inform(c("i" = "{partial} place{?s} {?has/have} no figure for one or more of the years, so {?it has/they have} no total."))
  }
  if (partial > 0L && how == "change") {
    cli::cli_inform(c("i" = "{partial} place{?s} {?has/have} no figure for the first or the last year, so {?it has/they have} no change."))
  }
  if (partial > 0L && how == "average") {
    cli::cli_inform(c("i" = "{partial} place{?s} {?has/have} a figure for only some of the years; {?its/their} average is of the years {?it has/they have}."))
  }
}

# sh_plot(summarise =): a bar for each place, longest first.
plot_period <- function(d, how, cite) {
  x <- d$data
  if (length(unique(x$measure)) > 1L) {
    cli::cli_abort(c(
      "A total, average or change is drawn for one variable.",
      "i" = "Choose one with {.arg variable}: {.val {utils::head(unique(x$measure), 6)}}."
    ), class = "socialhousingR_bad_argument")
  }
  if (how == "total" && !period_addable(d$unit)) {
    cli::cli_abort(c(
      "A rent or a rate cannot be added up over years.",
      "i" = "Use {.code summarise = \"average\"}."
    ), class = "socialhousingR_bad_argument")
  }
  points <- change_points(d$unit)
  s <- summarise_period(x, how, period_addable(d$unit), points)
  period_notes(s, how)
  if (how == "change") {
    d$unit <- "%"
    d$ylab <- if (points) "Change, percentage points" else "% change"
  }
  s <- s[!is.na(s$value), , drop = FALSE]
  if (!nrow(s)) cli::cli_abort("No place has a figure to show for these years.", class = "socialhousingR_no_data")
  if (nrow(s) > 40L) cli::cli_inform(c("i" = "{nrow(s)} places make a long chart. A region or a list of places with {.arg la} is easier to read."))
  s$la_name <- factor(s$la_name, levels = s$la_name[order(s$value)])
  ggplot2::ggplot(s, ggplot2::aes(x = .data$value, y = .data$la_name)) +
    ggplot2::geom_col(fill = chart_colours(1), width = 0.7) +
    ggplot2::scale_x_continuous(labels = if (how == "change") function(v) format(v, big.mark = ",", trim = TRUE) else chart_labels(d$unit),
                                expand = ggplot2::expansion(mult = c(if (any(s$value < 0)) 0.05 else 0, 0.05))) +
    ggplot2::labs(title = if (is.null(d$title)) d$where else d$title,
                  subtitle = paste0(d$where, ", ", period_label(how, attr(s, "span"))),
                  x = d$ylab, y = NULL,
                  caption = if (cite) paste(c(period_caption(how, attr(s, "span"), attr(s, "n_years"), points), d$caption),
                                            collapse = "\n")) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   panel.grid.major.y = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold", size = 14),
                   plot.title.position = "plot", plot.caption.position = "plot",
                   plot.subtitle = ggplot2::element_text(colour = "#4D4D4D"),
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA),
                   plot.caption = ggplot2::element_text(hjust = 0, colour = "#4D4D4D", size = 8.5,
                                                        lineheight = 1.1))
}

# sh_plot(rank = TRUE): one year, a dot for each place, lowest to highest.
plot_rank <- function(d, whole, min_base, cite, call = rlang::caller_env()) {
  x <- d$data
  if (length(unique(x$measure)) > 1L) {
    cli::cli_abort(c(
      "Places are put in order by one variable.",
      "i" = "Choose one with {.arg variable}: {.val {utils::head(unique(x$measure), 6)}}."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  if (d$dated) {
    cli::cli_abort("{.code rank = TRUE} needs a table by financial year.",
                   class = "socialhousingR_bad_argument", call = call)
  }
  given <- unique(x$year_start)
  year <- max(x$year_start[!is.na(x$value)])
  if (length(given) > 1L) {
    cli::cli_inform(c("i" = "{.code rank = TRUE} shows one year: {fy_label(year)}, the latest. Choose another with {.arg years}."))
  }
  x <- x[x$year_start == year & !is.na(x$value), , drop = FALSE]
  x$la_code <- recoded(x$la_code)
  small <- base_small(whole, min_base, year, call)
  left <- 0L
  if (!is.null(small)) {
    hit <- x$la_code %in% small$codes
    left <- sum(hit)
    x <- x[!hit, , drop = FALSE]
  }
  if (!nrow(x)) {
    cli::cli_abort("No place has a figure to show for {fy_label(year)}.",
                   class = "socialhousingR_no_data", call = call)
  }
  x <- x[order(x$value, x$la_name), , drop = FALSE]
  x$place <- seq_len(nrow(x))
  few <- nrow(x) <= 30L
  told <- c(
    paste0(nrow(x), if (nrow(x) == 1L) " place" else " places", " with a figure, lowest to highest."),
    if (left > 0L) paste0("Left out: ", small$label, " under ", chart_number(small$min), " (", left,
                          if (left == 1L) " place)." else " places).")
  )
  look <- ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold", size = 14),
                   plot.title.position = "plot", plot.caption.position = "plot",
                   plot.subtitle = ggplot2::element_text(colour = "#4D4D4D"),
                   plot.background = ggplot2::element_rect(fill = "white", colour = NA),
                   plot.caption = ggplot2::element_text(hjust = 0, colour = "#4D4D4D", size = 8.5,
                                                        lineheight = 1.1))
  words <- ggplot2::labs(title = if (is.null(d$title)) d$where else d$title,
                         subtitle = paste0(d$where, ", ", fy_label(year)),
                         caption = if (cite) paste(c(d$caption, told), collapse = "\n"))
  if (few) {
    x$la_name <- factor(x$la_name, levels = x$la_name)
    return(ggplot2::ggplot(x, ggplot2::aes(x = .data$value, y = .data$la_name)) +
      ggplot2::geom_point(colour = chart_colours(1), size = 2.2) +
      ggplot2::scale_x_continuous(labels = chart_labels(d$unit)) +
      words + ggplot2::labs(x = d$ylab, y = NULL) + look +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_line(colour = "grey92")))
  }
  top <- utils::tail(x, 3L)
  ggplot2::ggplot(x, ggplot2::aes(x = .data$place, y = .data$value)) +
    ggplot2::geom_point(colour = chart_colours(1), size = 1.6) +
    ggplot2::geom_text(data = top, ggplot2::aes(label = .data$la_name), hjust = 1,
                       nudge_x = -0.018 * nrow(x), size = 3.4, colour = "#4D4D4D") +
    ggplot2::scale_y_continuous(labels = chart_labels(d$unit)) +
    words + ggplot2::labs(x = "Places, lowest to highest", y = d$ylab) + look +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank(),
                   axis.text.x = ggplot2::element_blank())
}

# A smooth curve through the figures of each series, for sh_plot(smooth =
# TRUE): a shape-preserving spline, which passes through every point and
# never overshoots between two of them.
smooth_series <- function(x) {
  key <- paste(x$series, x$measure, sep = "\r")
  parts <- lapply(split(x, key), function(g) {
    g <- g[!is.na(g$value) & !is.na(g$x), , drop = FALSE]
    g <- g[order(g$x), , drop = FALSE]
    xs <- as.numeric(g$x)
    if (nrow(g) < 3L || anyDuplicated(xs)) return(g)
    grid <- seq(min(xs), max(xs), length.out = max(200L, 4L * nrow(g)))
    out <- g[rep(1L, length(grid)), , drop = FALSE]
    out$x <- if (inherits(g$x, "Date")) as.Date(grid, origin = "1970-01-01") else grid
    # The slope at each figure: nought at a peak or trough, otherwise the
    # harmonic mean of the slopes either side (Fritsch and Butland), so
    # the curve stays between neighbouring figures.
    sec <- diff(g$value) / diff(xs)
    n <- length(xs)
    m <- numeric(n)
    m[1] <- sec[1]; m[n] <- sec[n - 1L]
    for (i in seq_len(n - 2L) + 1L) {
      a <- sec[i - 1L]; b <- sec[i]
      m[i] <- if (a * b <= 0) 0 else 2 * a * b / (a + b)
    }
    out$value <- stats::splinefunH(xs, g$value, m)(grid)
    out
  })
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}
