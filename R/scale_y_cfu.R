#' Log10 CFU Y-Axis Scale with Zero Baseline and Axis Break
#'
#' Creates a pseudo-log10 y-axis scale for CFU/ml plots where zero values sit
#' cleanly below a Limit of Detection (LOD) dashed line, separated from the
#' log10 scale by a double-slash (`//`) axis break that inherits the active
#' theme's axis line thickness and color.
#'
#' @param min_log Integer. Lowest power of 10 shown above the break (e.g., `3`
#'   for `10^3`). Defaults to `3`.
#' @param max_log Integer. Highest power of 10 shown on the axis (e.g., `9`
#'   for `10^9`). Defaults to `9`.
#' @param lod Numeric. Limit of Detection on the raw CFU scale (e.g., `100`).
#'   Defaults to `10^(min_log - 0.35)`. Set to `NULL` to omit the LOD line.
#' @param add_lod_line Logical. Draw a horizontal dashed line at `lod`. Defaults
#'   to `TRUE`.
#' @param add_break Logical. Draw the `//` break on the left y-axis spine.
#'   Defaults to `TRUE`.
#' @param inward_ticks Logical. Point major and minor y-axis ticks inward.
#'   Defaults to `TRUE`.
#'
#'@param expand Padding expansion applied to the y-axis scale. Defaults to
#'   `ggplot2::expansion(mult = c(0.03, 0))` so points at `0` are not clipped
#'   by the x-axis. Set to `c(0, 0)` to place `0` directly on the x-axis.
#' @param ... Additional arguments passed to [ggplot2::scale_y_continuous()].
#'
#' @return A list of `ggplot2` scale, coordinate, and theme components that can
#'   be added directly to a `ggplot` object with `+`.
#'
#' @importFrom ggplot2 scale_y_continuous geom_hline theme element_text
#'   coord_cartesian guide_axis expansion ggproto ggproto_parent .pt margin
#' @importFrom scales trans_new squish
#' @importFrom grid gTree gList linesGrob rectGrob gpar unit
#' @export
#'
#' @examples
#' library(ggplot2)
#' df <- data.frame(
#'   conc = factor(c(0, 16, 32, 64)),
#'   cfu = c(1.2e7, 5.4e5, 1.1e3, 0)
#' )
#'
#' ggplot(df, aes(x = conc, y = cfu)) +
#'   geom_point(size = 3) +
#'   scale_y_cfu(min_log = 3, max_log = 8, lod = 100) +
#'   theme_classic()

scale_y_cfu <- function(min_log = 3,
                        max_log = 9,
                        lod = 10^(min_log - 0.35),
                        add_lod_line = TRUE,
                        add_break = TRUE,
                        inward_ticks = TRUE,
                        expand = ggplot2::expansion(mult = c(0.03, 0)),
                        ...) {

  # If lod is provided (> 0), ensure zero_pos sits cleanly below log10(lod),
  # and place the '//' break between log10(lod) and min_log.
  if (!is.null(lod) && lod > 0) {
    lod_log <- log10(lod)
    zero_pos <- min(min_log - 1, lod_log - 0.35)
    break_y_trans <- if (lod_log < min_log) {
      (lod_log + min_log) / 2
    } else {
      min_log - 0.25
    }
  } else {
    zero_pos <- min_log - 1
    break_y_trans <- min_log - 0.25
  }

  cfu_trans <- scales::trans_new(
    name = "cfu_pseudo_log",
    transform = function(x) {
      ifelse(is.na(x), NA_real_, ifelse(x <= 0, zero_pos, log10(x)))
    },
    inverse = function(x) {
      ifelse(is.na(x), NA_real_, ifelse(x <= zero_pos, 0, 10^x))
    },
    domain = c(0, Inf)
  )

  major_breaks <- c(0, 10^(min_log:max_log))
  minor_breaks <- unlist(lapply(min_log:(max_log - 1), function(k) (2:9) * 10^k))

  label_fun <- function(b) {
    out <- vector("list", length(b))
    for (i in seq_along(b)) {
      if (is.na(b[i])) {
        out[[i]] <- ""
      } else if (b[i] == 0) {
        out[[i]] <- "0"
      } else {
        out[[i]] <- bquote(10^.(round(log10(b[i]))))
      }
    }
    as.expression(out)
  }

  base_guide <- ggplot2::guide_axis(minor.ticks = TRUE)

  cfu_guide <- if (isTRUE(add_break)) {
    ggplot2::ggproto(
      NULL,
      base_guide,
      build_decor = function(self, decor, grobs, elements, params) {
        axis_grob <- ggplot2::ggproto_parent(base_guide, self)$build_decor(
          decor, grobs, elements, params
        )

        y_range <- params$scale$continuous_range
        if (is.null(y_range) || length(y_range) != 2) {
          y_range <- c(zero_pos - 0.25, max_log + 0.15)
        }
        y_npc <- (break_y_trans - y_range[1]) / diff(y_range)

        line_lwd <- if (!is.null(elements$line$linewidth)) elements$line$linewidth else 0.5
        line_col <- if (!is.null(elements$line$colour)) elements$line$colour else "black"

        break_overlay <- grid::gTree(children = grid::gList(
          grid::rectGrob(
            x = grid::unit(1, "npc"),
            y = grid::unit(y_npc, "npc"),
            width = grid::unit(6, "mm"),
            height = grid::unit(2.0, "mm"),
            gp = grid::gpar(fill = "white", col = NA)
          ),
          grid::linesGrob(
            x = grid::unit(1, "npc") + grid::unit(c(-2.2, 2.2), "mm"),
            y = grid::unit(y_npc, "npc") + grid::unit(c(-1.7, -0.3), "mm"),
            gp = grid::gpar(col = line_col, lwd = line_lwd * ggplot2::.pt, lineend = "round")
          ),
          grid::linesGrob(
            x = grid::unit(1, "npc") + grid::unit(c(-2.2, 2.2), "mm"),
            y = grid::unit(y_npc, "npc") + grid::unit(c(0.3, 1.7), "mm"),
            gp = grid::gpar(col = line_col, lwd = line_lwd * ggplot2::.pt, lineend = "round")
          )
        ))

        grid::gList(axis_grob, break_overlay)
      }
    )
  } else {
    base_guide
  }

  y_scale <- ggplot2::scale_y_continuous(
    trans = cfu_trans,
    breaks = major_breaks,
    minor_breaks = minor_breaks,
    labels = label_fun,
    limits = c(0, 10^(max_log + 0.15)),
    oob = scales::squish,
    expand = expand,
    guide = cfu_guide
  )

  layers <- list(
    y_scale,
    ggplot2::coord_cartesian(clip = "off")
  )

  if (isTRUE(inward_ticks)) {
    layers <- c(
      layers,
      list(
        ggplot2::theme(
          axis.ticks.length.y = grid::unit(-0.18, "cm"),
          axis.minor.ticks.length.y = grid::unit(-0.09, "cm"),
          axis.text.y = ggplot2::element_text(margin = ggplot2::margin(r = 6))
        )
      )
    )
  }

  if (isTRUE(add_lod_line) && !is.null(lod)) {
    layers <- c(
      layers,
      list(ggplot2::geom_hline(yintercept = lod, linetype = "dashed", linewidth = 0.5))
    )
  }

  layers
}
