#' Map a measure for one year
#'
#' Shades local authorities by a measure from any table returned by this
#' package, and returns a `ggplot` object that you can add to.
#'
#' @inheritParams sh_plot
#' @param la Local authorities to show. Leave out to show every authority.
#'   A minus sign in front leaves them out: `la = -c("Hackney")`.
#' @param region Regions to show, for example `"South East"`.
#' @param county,combined_authority Counties or combined authorities to
#'   show, for example `county = "Kent"` or
#'   `combined_authority = "Greater Manchester"`. `sh_areas()` lists them.
#' @param variable The variable to map: the name of a column, such as
#'   `"council_stock"`. Needed when the table holds more than one.
#' @param measure The earlier name of `variable`. Still accepted.
#' @param year,years The financial year to map, by starting year. The
#'   default is the latest year in the table. `years` can be several, such
#'   as `2010:2024`, when `summarise` says what to do with them.
#' @param summarise What to show for several `years`: `"total"` adds them
#'   together, `"average"` gives the yearly average and `"change"` gives
#'   the percentage change from the first year to the last. Councils that
#'   have since merged are counted together. A total needs a figure for
#'   every year, an average uses the years there are, and a change needs
#'   the first year and the last. A rent or a rate can be averaged but not
#'   added. The change in a figure that is itself a percentage, such as a
#'   vacancy rate, is given in percentage points.
#' @param boundaries Where the shapes come from. Leave as `NULL` to use
#'   [sh_boundaries()], which downloads current local authority
#'   boundaries from the Office for National Statistics. Or give your own:
#'   an `sf` object, or the path to a shapefile, GeoPackage or GeoJSON
#'   file. One of its columns must hold ONS area codes.
#' @param refresh Download the boundaries again even if a copy is cached.
#' @param shape `"map"` (the default) draws each local authority as it
#'   lies on the ground. `"hex"` draws a hexagon of the same size for each
#'   one, close to where it sits on the map, so that a London borough
#'   shows as clearly as a large rural district. The layout comes with the
#'   package and needs no download.
#' @param min_base Leaves a place grey when the figure rests on very
#'   little: one named number, the name being a column of `data` and the
#'   number the least it may be. `min_base = c(council_stock = 1000)`
#'   greys every place with fewer than 1,000 council homes, which stops a
#'   council whose one home is empty from showing as a vacancy rate of
#'   100 per cent. The column is read for the year mapped.
#' @param colours Colours for the scale, from the lowest value to the
#'   highest, for example `c("blue", "red")` or
#'   `c("navy", "gold")`. Left as `NULL`, the scale runs from blue for
#'   the lowest value through white to red for the highest. When the
#'   values are a change, some below zero and some above, white is put at
#'   zero, so blue is a fall and red a rise. Use
#'   `colours = "viridis"` for a scale that is readable in greyscale and
#'   by colour-blind readers.
#' @param cite `TRUE` (the default) puts the source and the boundary
#'   credit under the map. `FALSE` leaves the caption off, for when you
#'   want to write your own with `+ ggplot2::labs(caption = ...)`. A map
#'   drawn on the package's boundaries must still credit the Office for
#'   National Statistics and Ordnance Survey when it is published.
#'   [sh_cite()] gives the wording for the source.
#'
#' @details
#' The map uses today's local authorities. Tables on older boundaries have
#' councils that no longer exist, which cannot be placed; a message says
#' how many. Ask for the data with `geography = "latest"` to avoid this.
#'
#' Authorities with no figure are drawn in grey.
#'
#' The hexagons of `shape = "hex"` were placed with the 'hexmap' package
#' by Mitchell O'Hara-Wild and Emi Tanaka
#' (<https://github.com/mitchelloharawild/hexmap>), from the Office for
#' National Statistics boundaries of May 2024.
#'
#' @return A `ggplot` object.
#' @seealso [sh_plot()] for change over time.
#' @examplesIf interactive()
#' # Boundaries come from the ONS the first time and are kept.
#' x <- sh_lahs(c("council stock", "vacancy rate", "waiting list"))
#'
#' # 1. Where in London is council housing concentrated, and where does most of
#' # it stand empty?
#' sh_map(x, variable = "council_stock", year = 2023, region = "London")
#' sh_map(x, variable = "vacancy_rate", year = 2023, region = "London")
#'
#' # 2. Waiting lists across a region, a county and a combined authority
#' sh_map(x, variable = "waiting_list", year = 2024, region = "South East")
#' sh_map(x, variable = "waiting_list", year = 2024, county = "Kent")
#' sh_map(x, variable = "waiting_list", year = 2024, combined_authority = "Greater Manchester")
#'
#' # 3. A few authorities, and a title of your own
#' sh_map(x, variable = "council_stock", year = 2023, la = c("Hackney", "Islington", "Camden")) +
#'   ggplot2::labs(title = "Council homes in three boroughs")
#'
#' # 4. A hexagon for each council, so that small urban councils can be seen
#' sh_map(x, variable = "waiting_list", year = 2024, shape = "hex")
#'
#' # 5. Empty homes, leaving grey the councils with too few homes for a rate
#' sh_map(x, variable = "vacancy_rate", year = 2024, shape = "hex",
#'        min_base = c(council_stock = 1000))
#' @export
sh_map <- function(data, variable = NULL, year = NULL, la = NULL, region = NULL,
                   value = "value", boundaries = NULL, refresh = FALSE,
                   county = NULL, combined_authority = NULL, colours = NULL, cite = TRUE,
                   measure = NULL, years = NULL, summarise = NULL,
                   shape = c("map", "hex"), min_base = NULL) {
  measure <- use_variable(variable, measure)
  summarise <- check_summarise(summarise)
  shape <- arg_match(shape)
  hex <- shape == "hex"
  if (hex && !is.null(boundaries)) {
    cli::cli_abort(c(
      "{.code shape = \"hex\"} uses the package's own layout of hexagons.",
      "i" = "Leave {.arg boundaries} out, or draw your own shapes with {.code shape = \"map\"}."
    ), class = "socialhousingR_bad_argument")
  }
  # `years` is one year or, with `summarise`, several. `year` is the
  # earlier name for one.
  if (!is.null(years) && !is.null(year)) {
    cli::cli_abort("Give {.arg year} or {.arg years}, not both.", class = "socialhousingR_bad_argument")
  }
  if (!is.null(years)) year <- years
  if (is.null(summarise) && length(year) > 1L) {
    cli::cli_abort(c(
      "A map shows one figure for each place, and {length(year)} years were given.",
      "i" = "Add {.code summarise = \"total\"} to add them up, {.code summarise = \"average\"} for the yearly average, or {.code summarise = \"change\"} for the change from the first to the last."
    ), class = "socialhousingR_bad_argument")
  }
  rlang::check_installed(c("ggplot2", "sf"), reason = "to draw maps.")
  check_flag(cite, "cite")
  if (is.null(colours)) colours <- c("#2166AC", "#F7F7F7", "#B2182B")
  viridis <- identical(colours, "viridis")
  if (!viridis) {
    ok <- is.character(colours) && length(colours) >= 2L &&
      !inherits(try(grDevices::col2rgb(colours), silent = TRUE), "try-error")
    if (!ok) {
      cli::cli_abort(c(
        "{.arg colours} must be two or more colours, from the lowest value to the highest.",
        "i" = "For example {.code colours = c(\"blue\", \"red\")}."
      ), class = "socialhousingR_bad_argument")
    }
  }
  check_frame(data)
  year <- check_years(year, "years")
  if (is.null(year) && is.null(summarise)) {
    v <- if (value %in% names(data)) data[[value]] else rep(1, nrow(data))
    year <- max(data$year_start[!is.na(v)], na.rm = TRUE)
  }
  check_frame(data)
  whole <- data
  pl <- leave_places_out(data, place_arg(rlang::enquo(la)), place_arg(rlang::enquo(region)),
                         place_arg(rlang::enquo(county)), place_arg(rlang::enquo(combined_authority)))
  data <- pl$data; la <- pl$la; region <- pl$region; county <- pl$county
  combined_authority <- pl$combined_authority
  d <- tidy_for_chart(data, la, region, measure, year, value, county, combined_authority)
  d$caption <- paste(c(d$caption, left_caption(pl$left_names)), collapse = "\n")
  x <- d$data
  if (length(unique(x$measure)) > 1L) {
    cli::cli_abort(c(
      "A map shows one variable.",
      "i" = "Choose one with {.arg variable}: {.val {utils::head(unique(x$measure), 6)}}."
    ), class = "socialhousingR_bad_argument")
  }
  when <- NULL; told <- NULL; change <- NULL
  if (!is.null(summarise)) {
    if (summarise == "total" && !period_addable(d$unit)) {
      cli::cli_abort(c(
        "A rent or a rate cannot be added up over years.",
        "i" = "Use {.code summarise = \"average\"}."
      ), class = "socialhousingR_bad_argument")
    }
    points <- change_points(d$unit)
    s <- summarise_period(x, summarise, period_addable(d$unit), points)
    period_notes(s, summarise)
    when <- period_label(summarise, attr(s, "span"))
    told <- period_caption(summarise, attr(s, "span"), attr(s, "n_years"), points)
    if (summarise == "change") change <- change_unit(d$unit)
    year <- attr(s, "span")[2]
    x <- data.frame(la_code = s$la_code, la_name = s$la_name, value = s$value, measure = x$measure[1],
                    stringsAsFactors = FALSE)
  }
  # A place whose code was replaced without its area changing is matched
  # to the shapes on its new code, whichever code the table uses.
  x$la_code <- recoded(x$la_code)
  if (anyDuplicated(x$la_code)) {
    tot <- tapply(x$value, x$la_code, sum)
    x <- x[!duplicated(x$la_code), , drop = FALSE]
    x$value <- as.numeric(tot[x$la_code])
    cli::cli_inform(c("i" = "Periods within {fy_label(year)} were added together."))
  }

  small <- base_small(whole, min_base, year)
  own <- !is.null(boundaries)
  shp <- if (hex) hex_layout() else map_boundaries(boundaries, refresh, x$la_code)
  # Draw every authority in the chosen grouping, with or without a figure.
  grouped <- !is.null(region) || !is.null(county) || !is.null(combined_authority)
  if (grouped) {
    inside <- rep(FALSE, nrow(shp))
    if (!is.null(region)) inside <- inside | region_of(shp$la_code) %in% resolve_region(region)
    if (!is.null(county)) inside <- inside | group_of(shp$la_code, "county") %in% resolve_group(county, "county")
    if (!is.null(combined_authority)) {
      inside <- inside | group_of(shp$la_code, "combined_authority") %in%
        resolve_group(combined_authority, "combined_authority")
    }
    if (!is.null(la)) inside <- inside | shp$la_code %in% x$la_code
    shp <- shp[inside, ]
  }
  if (!is.null(la) && !grouped) shp <- shp[shp$la_code %in% x$la_code, ]
  if (!nrow(shp)) {
    cli::cli_abort("None of the chosen areas are in the boundaries.", class = "socialhousingR_no_data")
  }
  lost <- setdiff(x$la_code[!is.na(x$value)], shp$la_code)
  lost <- lost[!is.na(lost)]
  if (length(lost) && is.null(la) && !grouped) {
    cli::cli_inform(c(
      "!" = "{length(lost)} area{?s} in the data {?is/are} not on the map.",
      "i" = "They are councils that no longer exist, or areas the boundaries leave out.",
      "i" = "Ask for the data with {.code geography = \"latest\"}."
    ))
  }
  shp$value <- x$value[match(shp$la_code, x$la_code)]
  if (all(is.na(shp$value))) {
    cli::cli_abort(c(
      "None of the areas on the map has a figure for {fy_label(year)}.",
      "i" = "Check that the data and the boundaries use the same area codes."
    ), class = "socialhousingR_no_data")
  }

  no_figure <- anyNA(shp$value)
  under <- 0L
  if (!is.null(small)) {
    hit <- shp$la_code %in% small$codes
    under <- sum(hit)
    no_figure <- anyNA(shp$value[!hit])
    shp$value[hit] <- NA
    if (all(is.na(shp$value))) {
      cli::cli_abort(c(
        "Every place on the map has {small$label} under {chart_number(small$min)}.",
        "i" = "Lower {.arg min_base}, or leave it out."
      ), class = "socialhousingR_no_data")
    }
  }

  credit <- c(
    told,
    d$caption,
    if (under > 0L) paste0("Grey: ", small$label, " under ", chart_number(small$min), " (", under,
                           if (under == 1L) " place)." else " places)."),
    if (no_figure) if (is.null(when)) "Grey areas have no figure for this year." else
      if (identical(summarise, "total")) "Grey areas have no figure for one or more of the years." else
        if (identical(summarise, "change")) "Grey areas have no figure for the first or the last year." else "Grey areas have no figure for these years.",
    if (hex) "One hexagon for each local authority. Layout made with the hexmap package from ONS boundaries.",
    if (hex) "Contains OS data \u00a9 Crown copyright and database right.",
    if (!own && !hex) "Boundaries: Office for National Statistics. Contains OS data \u00a9 Crown copyright and database right."
  )
  fill_labels <- if (is.null(change)) chart_labels(d$unit) else function(v) format(v, big.mark = ",", trim = TRUE)
  ggplot2::ggplot(shp) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data$value),
                     colour = if (viridis || hex) "white" else "grey55",
                     linewidth = if (hex) 0.3 else 0.15) +
    (if (viridis) {
      ggplot2::scale_fill_viridis_c(labels = fill_labels, na.value = "grey85",
                                    option = "viridis", direction = -1)
    } else {
      ggplot2::scale_fill_gradientn(colours = colours, values = map_midpoint(shp$value, colours),
                                    labels = fill_labels, na.value = "grey85")
    }) +
    ggplot2::coord_sf(datum = NA) +
    ggplot2::labs(title = d$title, subtitle = paste0(d$where, ", ", if (is.null(when)) fy_label(year) else when),
                  fill = if (is.null(change)) d$unit else change, caption = if (cite) paste(credit, collapse = "\n")) +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA),
                   plot.title = ggplot2::element_text(face = "bold", size = 14,
                                                      margin = ggplot2::margin(b = 4)),
                   plot.subtitle = ggplot2::element_text(colour = "#4D4D4D",
                                                         margin = ggplot2::margin(b = 8)),
                   plot.title.position = "plot", plot.caption.position = "plot",
                   plot.caption = ggplot2::element_text(hjust = 0, colour = "#4D4D4D", size = 8.5,
                                                        lineheight = 1.1,
                                                        margin = ggplot2::margin(t = 10)),
                   legend.title = ggplot2::element_text(size = 10),
                   plot.margin = ggplot2::margin(10, 10, 10, 10))
}

#' Local authority and region boundaries
#'
#' Downloads generalised boundaries from the Office for National
#' Statistics Open Geography Portal, once, and keeps a copy in the cache.
#' The shapes are simplified for mapping and are not suitable for
#' measuring areas or distances.
#'
#' @param level `"la"` for local authority districts in England (May 2024,
#'   which are also the authorities of 2023 to 2025), or `"region"` for
#'   the nine regions.
#' @param refresh Download again even if a cached copy exists.
#'
#' @return An `sf` object. For `"la"`: `la_code`, `la_name`, `region_code`,
#'   `region_name` and the geometry. For `"region"`: `region_code`,
#'   `region_name` and the geometry.
#' @export
#' @examplesIf interactive()
#' # Draw the regions, or join the boundaries to your own data
#' las <- sh_boundaries()
#' plot(las["region_name"])
#' regions <- sh_boundaries("region")
sh_boundaries <- function(level = c("la", "region"), refresh = FALSE) {
  level <- arg_match(level)
  check_flag(refresh, "refresh")
  rlang::check_installed("sf", reason = "to read boundaries.")
  spec <- boundary_specs[[level]]
  dest <- file.path(sh_cache_dir(), paste0("boundaries_", level, ".geojson"))
  if (!file.exists(dest) || refresh) {
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    cli::cli_inform("Downloading {spec$title} from the Office for National Statistics.")
    tmp <- tempfile(fileext = ".geojson")
    ok <- tryCatch({
      httr2::req_perform(
        httr2::req_retry(httr2::req_user_agent(httr2::request(spec$url), sh_user_agent()),
                         max_tries = 3),
        path = tmp
      )
      TRUE
    }, error = function(e) e)
    if (!isTRUE(ok) || !boundary_file_ok(tmp)) {
      cli::cli_abort(c(
        "Could not download {spec$title}.",
        "i" = "Check your connection, or pass your own shapes to {.fn sh_map} with {.arg boundaries}.",
        "i" = "Boundaries are published at {.url https://geoportal.statistics.gov.uk}.",
        "x" = if (!isTRUE(ok)) conditionMessage(ok) else "The reply was not a boundary file."
      ), class = "socialhousingR_network_error")
    }
    file.copy(tmp, dest, overwrite = TRUE)
  }
  shp <- read_guard(sf::st_read(dest, quiet = TRUE), dest, "a boundary file")
  boundary_tidy(shp, level)
}

boundary_specs <- list(
  la = list(
    title = "local authority district boundaries (May 2024)",
    url = paste0(
      "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/",
      "Local_Authority_Districts_May_2024_Boundaries_UK_BUC/FeatureServer/0/query",
      "?where=LAD24CD%20LIKE%20%27E%25%27&outFields=LAD24CD,LAD24NM&outSR=4326&f=geojson"
    ),
    code = "LAD24CD", name = "LAD24NM"
  ),
  region = list(
    title = "region boundaries (December 2023)",
    url = paste0(
      "https://services1.arcgis.com/ESMARspQHYMw9BZ9/arcgis/rest/services/",
      "Regions_December_2023_Boundaries_EN_BUC/FeatureServer/0/query",
      "?where=1%3D1&outFields=RGN23CD,RGN23NM&outSR=4326&f=geojson"
    ),
    code = "RGN23CD", name = "RGN23NM"
  )
)

# A feature collection with at least one feature, and not cut short.
boundary_file_ok <- function(path) {
  txt <- tryCatch(readChar(path, min(file.size(path), 5e7), useBytes = TRUE), error = function(e) "")
  grepl("FeatureCollection", txt, fixed = TRUE) && grepl("\"geometry\"", txt, fixed = TRUE) &&
    !grepl("exceededTransferLimit\"\\s*:\\s*true", txt)
}

boundary_tidy <- function(shp, level) {
  spec <- boundary_specs[[level]]
  geom <- sf::st_geometry(shp)
  att <- sf::st_drop_geometry(shp)
  if (level == "la") {
    code <- current_codes(as.character(att[[spec$code]]))
    lk <- sh_extdata("la_lookup.csv")
    cur <- unique(lk[c("current_code", "region_code", "region_name")])
    out <- data.frame(la_code = code, la_name = as.character(att[[spec$name]]),
                      region_code = cur$region_code[match(code, cur$current_code)],
                      region_name = cur$region_name[match(code, cur$current_code)],
                      stringsAsFactors = FALSE)
  } else {
    out <- data.frame(region_code = as.character(att[[spec$code]]),
                      region_name = as.character(att[[spec$name]]), stringsAsFactors = FALSE)
  }
  sf::st_sf(out, geometry = geom)
}

# Boundaries for sh_map(): the package's own, an sf object, or a file.
# Returns an sf object whose area codes are in `la_code`.
map_boundaries <- function(boundaries, refresh, codes, call = rlang::caller_env()) {
  if (is.null(boundaries) && isTRUE(getOption("socialhousingR.use_samples", FALSE))) {
    boundaries <- system.file("extdata", "samples", "boundaries_inner_london.geojson",
                              package = "socialhousingR", mustWork = TRUE)
  }
  if (is.null(boundaries)) return(sh_boundaries("la", refresh = refresh))
  if (is.character(boundaries)) {
    check_file(boundaries, "boundaries", call)
    boundaries <- read_guard(sf::st_read(boundaries, quiet = TRUE), boundaries,
                             "a boundary file", call)
  }
  if (!inherits(boundaries, "sf")) {
    cli::cli_abort("{.arg boundaries} must be an {.cls sf} object or the path to a boundary file.",
                   class = "socialhousingR_bad_argument", call = call)
  }
  att <- sf::st_drop_geometry(boundaries)
  overlap <- vapply(att, function(col) sum(unique(as.character(col)) %in% codes), numeric(1))
  if (!length(overlap) || max(overlap) == 0) {
    cli::cli_abort(c(
      "No column of {.arg boundaries} holds the area codes used in the data.",
      "i" = "The data uses ONS codes such as {.val {utils::head(stats::na.omit(codes), 2)}}."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  key <- names(overlap)[which.max(overlap)]
  boundaries$la_code <- recoded(as.character(att[[key]]))
  boundaries
}

# Where each colour sits on the scale. A map of change has falls and
# rises, and with three colours the middle one belongs at zero, so that
# blue is a fall and red a rise. Otherwise the colours are spread evenly.
map_midpoint <- function(value, colours) {
  if (length(colours) != 3L || all(is.na(value))) return(NULL)
  r <- range(value, na.rm = TRUE)
  if ( !all(is.finite(r)) || r[1] >= 0 || r[2] <= 0) return(NULL)
  c(0, (0 - r[1]) / (r[2] - r[1]), 1)
}

# sh_map(shape = "hex"): a hexagon of the same size for each local
# authority of May 2024. The centres were worked out once with the hexmap
# package (data-raw/hex_la.R) and are kept in inst/extdata/hex_la.csv, in
# metres on a Lambert equal-area projection centred on England.
hex_layout <- function() {
  at <- sh_extdata("hex_la.csv")
  x <- as.numeric(at$x); y <- as.numeric(at$y)
  r <- 13174.79
  turn <- (c(90, 30, -30, -90, -150, 150, 90)) * pi / 180
  cells <- lapply(seq_along(x), function(i) {
    sf::st_polygon(list(cbind(x[i] + r * cos(turn), y[i] + r * sin(turn))))
  })
  lk <- sh_extdata("la_lookup.csv")
  sf::st_sf(data.frame(la_code = at$la_code,
                       la_name = lk$current_name[match(at$la_code, lk$current_code)],
                       stringsAsFactors = FALSE),
            geometry = sf::st_sfc(cells, crs = "+proj=laea +lat_0=52.85 +lon_0=-2.3"))
}

# sh_map(min_base =) and sh_plot(min_base =): the places whose base, a
# column of the table, is under the least allowed in the year shown.
# Returns NULL when `min_base` is not given.
base_small <- function(data, min_base, year, call = rlang::caller_env()) {
  if (is.null(min_base)) return(NULL)
  ok <- is.numeric(min_base) && length(min_base) == 1L && !is.na(min_base) &&
    !is.null(names(min_base)) && nzchar(names(min_base))
  if (!ok) {
    cli::cli_abort(c(
      "{.arg min_base} must be one named number.",
      "i" = "For example {.code min_base = c(council_stock = 1000)}."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  col <- names(min_base)
  if (!col %in% names(data) || !is.numeric(data[[col]])) {
    cli::cli_abort(c(
      "{.arg min_base} names {.val {col}}, which is not a column of figures in this table.",
      "i" = "Read it alongside the figure to map, for example {.code sh_lahs(c(\"vacancy rate\", \"council stock\"))}."
    ), class = "socialhousingR_bad_argument", call = call)
  }
  d <- as.data.frame(data, stringsAsFactors = FALSE)
  d <- d[d$year_start %in% max(year), , drop = FALSE]
  code <- recoded(d$la_code)
  keep <- !is.na(code)
  tot <- tapply(d[[col]][keep], code[keep], sum)
  list(codes = names(tot)[!is.na(tot) & tot < min_base], label = tolower(chart_title(col)),
       min = unname(min_base))
}
