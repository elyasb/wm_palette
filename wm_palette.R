# William & Mary color palettes
# Source: https://www.wm.edu/brand/visual-brand/color-palette/

# ======================
# Core color definitions
# ======================

wm_primary <- c(
  wm_green  = "#004E38",
  wm_gold   = "#B79257",
  wm_silver = "#D8DCDB",
  white     = "#FFFFFF"
)

wm_secondary <- c(
  dark_green    = "#00231B",
  griffin_green = "#28463D",
  patina        = "#76A190",
  sage          = "#B8DDB1",
  moss          = "#789D4A"
)

wm_spirit <- c(
  spirit_gold = "#FDB714",
  wm_silver   = "#D8DCDB",
  white       = "#FFFFFF"
)

wm_tertiary <- c(
  midnight_blue = "#0D3E4A",
  marine_blue   = "#247B8C",
  slate_blue    = "#7399C1",
  royal_purple  = "#673E65",
  brick_red     = "#964A37"
)

# ======================
# Palette registry
# ======================

wm_palettes <- list(
  primary   = wm_primary,
  secondary = wm_secondary,
  spirit    = wm_spirit,
  tertiary  = wm_tertiary,
  all       = c(
    wm_primary,
    wm_secondary,
    wm_spirit,
    wm_tertiary
  )
)

# ======================
# Palette accessor
# ======================

#' Get a William & Mary color palette
#'
#' @param name Palette name: "primary", "secondary", "spirit", "tertiary", "all"
#' @param n Optional number of colors to return
#' @return Character vector of hex colors
wm_palette <- function(name = "primary", n = NULL) {
  if (!name %in% names(wm_palettes)) {
    stop("Palette not found. Choose from: ",
         paste(names(wm_palettes), collapse = ", "))
  }

  pal <- wm_palettes[[name]]

  if (!is.null(n)) {
    if (n > length(pal)) {
      stop("Requested more colors than available in this palette.")
    }
    pal <- pal[seq_len(n)]
  }

  pal
}

# ======================
# ggplot2 scales
# ======================

#' Discrete color scale
scale_color_wm <- function(palette = "primary", ...) {
  ggplot2::scale_color_manual(
    values = wm_palette(palette),
    ...
  )
}

#' Discrete fill scale
scale_fill_wm <- function(palette = "primary", ...) {
  ggplot2::scale_fill_manual(
    values = wm_palette(palette),
    ...
  )
}

# ======================
# Optional continuous scale
# ======================

#' Continuous gradient using W&M colors
scale_color_wm_continuous <- function(palette = "primary", ...) {
  ggplot2::scale_color_gradientn(
    colours = wm_palette(palette),
    ...
  )
}

scale_fill_wm_continuous <- function(palette = "primary", ...) {
  ggplot2::scale_fill_gradientn(
    colours = wm_palette(palette),
    ...
  )
}

# ======================
# Utility: show palette
# ======================

show_wm_palette <- function(palette = "primary") {
  pal <- wm_palette(palette)
  graphics::barplot(
    rep(1, length(pal)),
    col = pal,
    border = NA,
    axes = FALSE,
    main = paste("William & Mary –", palette, "palette")
  )
  invisible(pal)
}
