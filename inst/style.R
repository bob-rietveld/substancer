# Made by data-raw/tables.mjs from Substance's src/lib/rStyle.ts. Don't edit.
local({
  .style <- list(
    ink = "#262022", muted = "#4E4446", paper = "#F8F5F1",
    surface = "#F1ECE7", border = "#E0D7CF", accent = "#00846C",
    palette = c("#00846C", "#D97A1F", "#3366CC", "#C2456B", "#7B5BC4", "#6E8F1A"),
    sequential = c("#E6EFEC", "#00594A"),
    diverging = c("#B5502B", "#E4DDD8", "#3366CC")
  )
  .family <- "serif"
  .heading <- "sans"
  assign("doc_colors", function(which = "palette") {
    if (!which %in% names(.style)) {
      stop("doc_colors() knows: ", paste(names(.style), collapse = ", "))
    }
    .style[[which]]
  }, envir = globalenv())

  .mix <- function(a, b, share) {
    m <- grDevices::col2rgb(a) * (1 - share) + grDevices::col2rgb(b)[, 1] * share
    grDevices::rgb(m[1, ], m[2, ], m[3, ], maxColorValue = 255)
  }
  # ggplot2 leaves out the groups that a palette has no colour for. After the
  # style's own colours come lighter and darker ones, then steps in between.
  .groups <- unique(c(
    .style$palette, .mix(.style$palette, .style$paper, 0.45), .mix(.style$palette, .style$ink, 0.45),
    grDevices::colorRampPalette(.style$palette)(41)
  ))
  # Points and lines need more contrast with the page than a filled area.
  .steps <- c(.mix(.style$sequential[1], .style$sequential[2], 0.3), .style$sequential[2])
  # Numbers get a colour on the straight line between the two ends, so that a
  # page can tell which colours of a plot are the style's (src/lib/plotSvg.ts).
  .ramp <- function(ends) {
    between <- grDevices::colorRamp(ends, space = "rgb")
    function(x) {
      out <- rep(NA_character_, length(x))
      ok <- !is.na(x)
      if (any(ok)) {
        m <- between(pmin(pmax(x[ok], 0), 1))
        out[ok] <- grDevices::rgb(m[, 1], m[, 2], m[, 3], maxColorValue = 255)
      }
      out
    }
  }
  # For interactive charts (src/lib/rCharts.ts).
  options(substance.palette = .groups, substance.sequential = .style$sequential, substance.steps = .steps)

  grDevices::palette(.style$palette)
  setHook("before.plot.new", NULL, "replace")
  setHook("before.plot.new", function() {
    graphics::par(
      family = .family, fg = .style$muted, col.axis = .style$muted,
      col.lab = .style$ink, col.main = .style$ink, col.sub = .style$muted,
      bty = "n", las = 1, tcl = -0.25, mgp = c(2.4, 0.6, 0),
      font.main = 1
    )
  })

  .set <- NULL
  # `zoom` makes up for a plot that is drawn wider than the page and shown
  # smaller, so its text comes out as large as that of other plots.
  .apply <- function(zoom = 1) {
    if (!requireNamespace("ggplot2", quietly = TRUE)) return(invisible())
    size <- 16 * zoom
    # What every theme takes from the page.
    page <- ggplot2::theme(
      plot.title = ggplot2::element_text(family = .heading, face = "bold", colour = .style$ink, size = ggplot2::rel(1.15), hjust = 0, margin = ggplot2::margin(b = 4 * zoom)),
      plot.subtitle = ggplot2::element_text(colour = .style$muted, hjust = 0, margin = ggplot2::margin(b = 8 * zoom)),
      plot.caption = ggplot2::element_text(colour = .style$muted, size = ggplot2::rel(0.8), hjust = 0),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      legend.position = "top",
      legend.justification = "left",
      legend.location = "plot",
      palette.colour.discrete = .groups,
      palette.fill.discrete = .groups,
      palette.colour.continuous = .ramp(.steps),
      palette.fill.continuous = .ramp(.style$sequential),
      geom = ggplot2::element_geom(
        ink = .style$ink, paper = .style$paper, accent = .style$accent,
        colour = .style$accent, fill = .style$accent,
        linewidth = 0.7 * zoom, pointsize = 2.2 * zoom, family = .family
      )
    )
    ns <- asNamespace("ggplot2")
    for (name in paste0("theme_", c("grey", "gray", "bw", "linedraw", "light", "dark", "minimal", "classic", "void", "test"))) {
      now <- get(name, envir = ns)
      theme <- attr(now, "substance")
      if (is.null(theme)) theme <- now
      own <- theme
      args <- list(base_size = size, base_family = .family, ink = .style$ink, paper = .style$paper, accent = .style$accent)
      for (arg in intersect(names(args), names(formals(own)))) formals(own)[[arg]] <- args[[arg]]
      body(own) <- call("+", body(theme), page)
      attr(own, "substance") <- theme
      # library(ggplot2) made a copy of its own.
      for (env in c(ns, if ("package:ggplot2" %in% search()) as.environment("package:ggplot2"))) try({
        unlockBinding(name, env)
        assign(name, own, envir = env)
        lockBinding(name, env)
      }, silent = TRUE)
    }
    # A colour bar above a plot is long enough for the numbers under it.
    try({
      draw <- get("setup_elements", envir = ns$GuideColourbar)
      if (is.null(attr(draw, "substance"))) {
        long <- function(params, elements, theme) {
          if (identical(params$direction, "horizontal") && is.null(theme$legend.key.width)) {
            theme$legend.key.width <- ggplot2::rel(2)
          }
          draw(params, elements, theme)
        }
        attr(long, "substance") <- TRUE
        assign("setup_elements", long, envir = ns$GuideColourbar)
      }
    }, silent = TRUE)
    # A theme that the document's code has set itself stays.
    mine <- is.null(.set) || identical(ggplot2::theme_get(), .set)
    if (mine) {
      ggplot2::theme_set(ggplot2::theme_minimal() + ggplot2::theme(
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        axis.ticks = ggplot2::element_line(colour = .style$muted, linewidth = 0.3 * zoom),
        axis.ticks.length = grid::unit(3 * zoom, "pt"),
        axis.text = ggplot2::element_text(colour = .style$muted),
        axis.title = ggplot2::element_text(colour = .style$muted, size = ggplot2::rel(0.9)),
        plot.margin = ggplot2::margin(10 * zoom, 14 * zoom, 8 * zoom, 8 * zoom),
        legend.title = ggplot2::element_text(colour = .style$muted, size = ggplot2::rel(0.85)),
        legend.key.size = grid::unit(1.1, "lines"),
        strip.text = ggplot2::element_text(colour = .style$ink, hjust = 0)
      ))
      .set <<- ggplot2::theme_get()
    }
    # Ordered groups go from light to dark, like numbers.
    ordered <- function(aesthetic, ends) function(...) {
      ggplot2::discrete_scale(aesthetic, palette = grDevices::colorRampPalette(ends), ...)
    }
    options(
      ggplot2.ordinal.colour = ordered("colour", .steps),
      ggplot2.ordinal.fill = ordered("fill", .steps)
    )
    # Bars and tiles: outlined in the paper colour, which leaves a thin gap
    # between stacked segments and neighbours instead of a dark border.
    for (geom in c("bar", "col", "rect", "tile")) {
      try(ggplot2::update_geom_defaults(geom, list(colour = .style$paper, linewidth = 0.4 * zoom)), silent = TRUE)
    }
    try(ggplot2::update_geom_defaults("boxplot", list(colour = .style$muted, fill = .style$surface)), silent = TRUE)
    # A band around a line is not the first group's, so it isn't in its colour.
    try(ggplot2::update_geom_defaults("smooth", list(fill = .style$muted, alpha = 0.2)), silent = TRUE)
    try(ggplot2::update_geom_defaults("violin", list(colour = .style$muted, fill = .style$surface)), silent = TRUE)
    invisible()
  }
  options(substance.plot.zoom = .apply)
  .apply()
})
options(substancer.paper = "#F8F5F1", substancer.mark = "<metadata id=\"substance-plot\">{\"v\":1,\"key\":\"paper/serif/none/medium/light\",\"colors\":{\"ink\":\"#262022\",\"muted\":\"#4E4446\",\"paper\":\"#F8F5F1\",\"surface\":\"#F1ECE7\",\"border\":\"#E0D7CF\",\"accent\":\"#00846C\",\"palette\":[\"#00846C\",\"#D97A1F\",\"#3366CC\",\"#C2456B\",\"#7B5BC4\",\"#6E8F1A\"],\"sequential\":[\"#E6EFEC\",\"#00594A\"],\"diverging\":[\"#B5502B\",\"#E4DDD8\",\"#3366CC\"]}}</metadata>")
