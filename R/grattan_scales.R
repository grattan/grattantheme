#' Scale constructor for grattan colours
#'
#' If you get an error about not enough colours, try a different palette (such
#' as \code{graph}) or set \code{discrete = FALSE}. If you are plotting discrete colours
#' and need more than 9 colours, then you will have to make your own palette using
#' \code{\link{make_grattan_pal}}.
#'
#' Discrete scales always use the \code{graph} palette, with colours in the
#' order set by \code{\link{palette_order}}.
#'
#' @param palette Character name of palette in \code{grattan_palettes}:
#'   \code{"graph"}, \code{"sequential"} or \code{"diverging"}. Defaults to
#'   \code{"graph"} for discrete scales and \code{"sequential"} for continuous
#'   scales.
#' @param discrete Boolean indicating whether colour aesthetic is discrete or
#'   not. By default the scale is discrete, unless \code{palette} is
#'   \code{"sequential"} or \code{"diverging"}, which are continuous palettes.
#' @param reverse Boolean indicating whether the palette should be reversed
#' @param ... Additional arguments passed to \code{\link[ggplot2]{discrete_scale}} or
#'   \code{\link[ggplot2]{scale_color_gradientn}}, used respectively when discrete is
#'   TRUE or FALSE
#'
#' @return A ggplot2 scale.
#'
#' @describeIn scale_colour_grattan For colour scales
#'
#' @examples
#' library(ggplot2)
#'
#' # Discrete colours, in reverse order
#' ggplot(mtcars, aes(x = wt, y = mpg, colour = factor(cyl))) +
#'   geom_point() +
#'   scale_colour_grattan(reverse = TRUE)
#'
#' # Continuous colours
#' ggplot(mtcars, aes(x = wt, y = mpg, colour = hp)) +
#'   geom_point() +
#'   scale_colour_grattan(palette = "sequential")
#'
#' @export
scale_colour_grattan <- function(
    palette = NULL,
    discrete = NULL,
    reverse = FALSE,
    ...
) {
  build_grattan_scale("colour", palette = palette, discrete = discrete,
                reverse = reverse, ...)
}


#' @describeIn scale_colour_grattan For fill scales
#'
#' @export
#'
scale_fill_grattan <- function(
    palette = NULL,
    discrete = NULL,
    reverse = FALSE,
    ...
) {
  build_grattan_scale("fill", palette = palette, discrete = discrete,
                reverse = reverse, ...)
}

#' Build a grattan colour or fill scale
#'
#' @param aesthetic \code{"colour"} or \code{"fill"}.
#'
#' @noRd
build_grattan_scale <- function(aesthetic, palette, discrete, reverse, ...) {
  # The sequential and diverging palettes only have meaning on a continuous
  # scale, so asking for one implies a continuous scale
  if (is.null(discrete)) {
    discrete <- is.null(palette) || identical(palette, "graph")
  }

  if (is.null(palette)) {
    palette <- if (discrete) "graph" else "sequential"
  }

  if (discrete) {
    discrete_pal <- function(n) {
      pal <- make_grattan_pal_discrete(n)
      if (reverse) rev(pal) else pal
    }
    return(ggplot2::discrete_scale(aesthetic, palette = discrete_pal, ...))
  }

  colours <- make_grattan_pal(palette = palette, reverse = reverse)(256L)

  if (aesthetic == "fill") {
    ggplot2::scale_fill_gradientn(colours = colours, ...)
  } else {
    ggplot2::scale_colour_gradientn(colours = colours, ...)
  }
}

### Deprecated ###

#' Convenient functions to set Grattan-appropriate palettes
#'
#' @param n Numeric. The number of levels in your colour scale. Minimum value is
#'   1, maximum is 7. Passed to \code{grattan_pal}; see ?grattan_pal for more
#'   information.
#'
#' @param reverse Logical. FALSE by default. Setting to TRUE reverses the
#'   standard colour order.
#'
#' @param faded Deprecated - use \code{faded_level}. Logical. FALSE by default. Setting to TRUE returns the faded
#'   variations of the standard colours. If TRUE and \code{faded_level = 0}, sets \code{faded_level} to 5.
#'
#' @param faded_level Integer between 0 (no fade; the default) and 8 (most faded).
#'
#' @param discrete Logical. TRUE by default. Setting to FALSE generates a
#'   continuous colour scale.
#'
#' @param palette Sets the colours that will form the continuous palette when
#'   discrete = FALSE. One of:
#'
#' \describe{
#'   \item{full}{The default. Red, dark orange, light orange, yellow, light
#' yellow}
#'   \item{full_f}{ faded version of "full"}
#'   \item{light}{ light
#' orange, yellow, light yellow}
#'   \item{dark}{ red, dark orange, light orange}
#'   \item{diverging}{ red, faded red, white, faded light orange, light orange}
#'   \item{grey}{ grey 1, grey 2, grey 3, grey 4, grey 5}
#' }
#'
#' @param ... arguments passed to ggplot2 scales
#'
#' @examples
#'
#' library(ggplot2)
#'
#' ggplot(data = mtcars, aes(x = wt, y = mpg, col = factor(cyl))) +
#'    geom_point() +
#'    grattan_colour_manual(n = 3) +
#'    theme_grattan()
#'
#' @name grattan_scale
#' @aliases NULL
NULL

#' @rdname grattan_scale
#' @import ggplot2
#' @export

# nocov start
grattan_colour_manual <- function(n = 0,
                                  reverse = FALSE,
                                  discrete = TRUE,
                                  faded_level = 0,
                                  faded = FALSE,
                                  palette = "full", ...) {

  lifecycle::deprecate_warn(when = "1.0.0", what = "grattan_colour_manual()",
                            details = "`grattan_colour_manual` has been deprecated which means it will no longer be maintained or updated. Please use `scale_colour_grattan` instead.")

  if (discrete) {
    return(
      ggplot2::scale_colour_manual(...,
                                   values = grattantheme::grattan_pal(n = n,
                                                                      reverse = reverse,
                                                                      faded_level = faded_level,
                                                                      faded = faded))
    )
  }

  if (!discrete) {
    pal <- make_grattan_pal(palette = palette, reverse = reverse)
    return(ggplot2::scale_color_gradientn(colours = pal(256), ...))
  }


}

#' @rdname grattan_scale
#' @import ggplot2
#' @export

grattan_fill_manual <- function(n = 0,
                                reverse = FALSE,
                                discrete = TRUE,
                                faded_level = 0,
                                faded = FALSE,
                                palette = "full", ...) {
  lifecycle::deprecate_warn(when = "1.0.0", what = "grattan_fill_manual()",
                            details = "`grattan_colour_manual` has been deprecated which means it will no longer be maintained or updated. Please use `scale_fill_grattan` instead.")

  if (discrete) {
    return(
      ggplot2::scale_fill_manual(...,
                                 values = grattan_pal(n = n,
                                                      reverse = reverse,
                                                      faded_level = faded_level,
                                                      faded = faded))
    )
  }

  if (!discrete) {
    pal <- make_grattan_pal(palette = palette, reverse = reverse)
    return(ggplot2::scale_fill_gradientn(colours = pal(256), ...))
  }

}
# nocov end
