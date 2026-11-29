#' Custom colour range for plotting several individuals or groups
#'
#' Creates a vector of colours that runs smoothly from a start colour to an end colour,
#' optionally through one or two middle colours. Used to give every individual (or group)
#' its own colour, e.g. in \code{ggplot2::scale_colour_manual(values = ...)}.
#'
#' @param colrange_start Colour at the start of the range (name or hex code, e.g.
#'   \code{"#FFFFCC"}). No default.
#' @param colrange_end Colour at the end of the range. No default.
#' @param n_colors Number of colours to return, usually the number of individuals. No default.
#' @param colrange_mid1 Optional first middle colour. Default \code{NULL} (none).
#' @param colrange_mid2 Optional second middle colour; only allowed together with
#'   \code{colrange_mid1}. Default \code{NULL} (none).
#' @param alpha Passed to \code{grDevices::colorRampPalette()}. There it is a logical:
#'   whether the transparency channel of the input colours is kept. It is \strong{not} a
#'   transparency value, i.e. \code{alpha = 0.5} does not make the colours half transparent
#'   (any non-zero number counts as \code{TRUE}). Default \code{1}.
#' @param reverse Logical. \code{TRUE} returns the colours in reverse order. Default
#'   \code{FALSE}.
#' @param max_colors Maximum number of different colours. If \code{n_colors} is larger, the
#'   palette is repeated, i.e. colours are reused. Default \code{200}.
#'
#' @return A character vector of \code{n_colors} hex colour codes.
#'
#' @details The palette is built with \code{grDevices::colorRampPalette()}: two colours
#'   give a two-colour gradient, plus \code{colrange_mid1} a three-colour gradient, plus
#'   \code{colrange_mid2} a four-colour gradient. \code{colrange_mid2} without
#'   \code{colrange_mid1} stops with an error.
#'
#'   Neighbouring colours are similar when \code{n_colors} is large, so individuals that are
#'   next to each other in the sort order can be hard to tell apart.
#'
#'   Origin: written as "FUNCTION 1" in A3 of the script
#'   \code{Rscript4_Mexico_makos_visualise_movement_tracks.R} (2025_mexico_makos);
#'   documented on 2026-11-24. The code is unchanged.
#'
#' @author Vital Heim
#'
#' @seealso \code{\link[grDevices]{colorRampPalette}}
#'
#' @examples
#' # 5 colours from light yellow to dark red through orange and red
#' my_color_range("#FFFFCC", "#800026", n_colors = 5,
#'                colrange_mid1 = "#FEB24C", colrange_mid2 = "#E31A1C")
#'
#' # two-colour gradient, reversed
#' my_color_range("white", "darkblue", n_colors = 4, reverse = TRUE)
#'
#' # more colours than max_colors: the palette is reused
#' my_color_range("white", "black", n_colors = 5, max_colors = 3)
#'
#' @export
my_color_range <- function(colrange_start, colrange_end, n_colors,
                           colrange_mid1 = NULL, colrange_mid2 = NULL,
                           alpha = 1, reverse = FALSE, max_colors = 200) {

  # Create the palette based on how many colors are specified
  if (is.null(colrange_mid1) && is.null(colrange_mid2)) {
    # Two-color gradient
    palette_func <- colorRampPalette(c(colrange_start, colrange_end), alpha = alpha)
  } else if (!is.null(colrange_mid1) && is.null(colrange_mid2)) {
    # Three-color gradient
    palette_func <- colorRampPalette(c(colrange_start, colrange_mid1, colrange_end), alpha = alpha)
  } else if (!is.null(colrange_mid1) && !is.null(colrange_mid2)) {
    # Four-color gradient
    palette_func <- colorRampPalette(c(colrange_start, colrange_mid1, colrange_mid2, colrange_end), alpha = alpha)
  } else {
    # Invalid combination (mid2 without mid1)
    stop("If using colrange_mid2, you must also specify colrange_mid1")
  }

  # Generate colors up to the maximum or requested amount, whichever is smaller
  colors_to_generate <- min(n_colors, max_colors)
  base_colors <- palette_func(colors_to_generate)

  # If we need more colors than the maximum, cycle through the palette
  if (n_colors > max_colors) {
    # Calculate how many full cycles we need and remainder
    full_cycles <- n_colors %/% max_colors
    remainder <- n_colors %% max_colors

    # Create the full color vector by repeating and adding remainder
    if (remainder > 0) {
      colors <- c(rep(base_colors, full_cycles), base_colors[1:remainder])
    } else {
      colors <- rep(base_colors, full_cycles)
    }
  } else {
    colors <- base_colors
  }

  # Reverse if requested
  if (reverse) {
    colors <- rev(colors)
  }

  return(colors)
}
