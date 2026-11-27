# # Vendored in from https://github.com/GuangchuangYu/shadowtext
# # minor modifications
# # not exported internal use only
#
# ##' create and draw text
# ##'
# ##'
# ##' @title shadowtextGrob
# ##' @param label text labels
# ##' @param x x position
# ##' @param y y position
# ##' @param just The justification of the text, can be 'left', 'right', 'center', 'bottom' and 'top'
# ##' @param hjust horizontal adjustment
# ##' @param vjust vertical adjustment
# ##' @param rot angle to rotate the text
# ##' @param check.overlap whether check for and omit overlapping text
# ##' @param default.units default unit of x and y
# ##' @param name identifier
# ##' @param gp gpar object
# ##' @param vp viewport object
# ##' @param bg.colour background color of shadow text
# ##' @param bg.r background ratio of shadow text
# ##' @return grob object
# ##' @importFrom grid textGrob
# ##' @importFrom grid unit
# ##' @importFrom grid gpar
# ##' @importFrom grid gList
# ##' @importFrom grid gTree
# ##' @importFrom grid is.unit
# ##' @author guangchuang yu
# shadowtextGrob = function(
#   label,
#   x = grid::unit(0.5, "npc"),
#   y = grid::unit(0.5, "npc"),
#   just = "centre",
#   hjust = NULL,
#   vjust = NULL,
#   rot = 0,
#   check.overlap = FALSE,
#   default.units = "npc",
#   name = NULL,
#   gp = grid::gpar(col = "white"),
#   vp = NULL,
#   bg.colour = "black",
#   bg.r = 0.1
# ) {
#   upperGrob = grid::textGrob(
#     label = label,
#     x = x,
#     y = y,
#     just = just,
#     hjust = hjust,
#     vjust = vjust,
#     rot = rot,
#     default.units = default.units,
#     check.overlap = check.overlap,
#     name = name,
#     gp = gp,
#     vp = vp
#   )
#
#   if (is.null(bg.colour)) {
#     return(upperGrob)
#   }
#
#
#   gp$col = bg.colour
#
#   # Modified so using square
#   sq_x = c(-1, 0, 1, 1, 1, 0, -1, -1)
#   sq_y = c(1, 1, 1, 0, -1, -1, -1, 0)
#
#   char = "X"
#   r = bg.r[1]
#
#   bgList = lapply(seq_along(sq_x), function(i) {
#     if (!grid::is.unit(x)) {
#       x = grid::unit(x, default.units)
#     }
#     if (!grid::is.unit(y)) {
#       y = grid::unit(y, default.units)
#     }
#
#     x = x + grid::unit(sq_x[i] * r, "strheight", data = char)
#     y = y + grid::unit(sq_y[i] * r, "strheight", data = char)
#     grid::textGrob(
#       label = label,
#       x = x,
#       y = y,
#       just = just,
#       hjust = hjust,
#       vjust = vjust,
#       rot = rot,
#       default.units = default.units,
#       check.overlap = check.overlap,
#       name = name,
#       gp = gp,
#       vp = vp
#     )
#   })
#
#   bgGrob = do.call(grid::gList, bgList)
#   grobs = grid::gList(bgGrob, upperGrob)
#   grid::gTree(children = grobs)
# }
#
# ##' @rdname shadowtextGrob
# ##' @param draw whether draw the grob
# ##' @importFrom grid grid.draw
# grid.shadowtext = function(
#   label,
#   x = grid::unit(0.5, "npc"),
#   y = grid::unit(0.5, "npc"),
#   just = "centre",
#   hjust = NULL,
#   vjust = NULL,
#   rot = 0,
#   check.overlap = FALSE,
#   default.units = "npc",
#   name = NULL,
#   gp = grid::gpar(col = "white"),
#   vp = NULL,
#   bg.colour = "black",
#   bg.r = 0.1,
#   draw = TRUE
# ) {
#   stg = shadowtextGrob(
#     label = label,
#     x = x,
#     y = y,
#     just = just,
#     hjust = hjust,
#     vjust = vjust,
#     rot = rot,
#     default.units = default.units,
#     check.overlap = check.overlap,
#     name = name,
#     gp = gp,
#     vp = vp,
#     bg.colour = bg.colour,
#     bg.r = bg.r
#   )
#   if (draw) grid::grid.draw(stg)
#   invisible(stg)
# }
#
# ##' a shadow version of geom_text
# ##'
# ##'
# ##' @title geom_shadowtext
# ##' @param mapping aesthetic mapping
# ##' @param data the data to be displayed
# ##' @param stat statistical transformation
# ##' @param position position adjustment
# ##' @param ... additional parameter
# ##' @param parse whether parse text as expression
# ##' @param nudge_x horizontal adjustment of text
# ##' @param nudge_y vertical adjustment of text
# ##' @param check_overlap whether check overlap
# ##' @param na.rm whether remove NA values
# ##' @param show.legend whether show legend
# ##' @param inherit.aes whether inherit aes from ggplot
# ##' @return layer
# ##' @importFrom ggplot2 layer
# ##' @importFrom ggplot2 position_nudge
# ##' @author guangchuang yu
# ##' @examples
# ##' library(ggplot2)
# ##' d <- data.frame(x = rnorm(3), y=rnorm(3), label = c('hello', 'world', '!!!'))
# ##' ggplot(d, aes(x,y)) + geom_shadowtext(aes(label=label, color=label), bg.colour='firebrick')
# geom_shadowtext = function(
#   mapping = NULL,
#   data = NULL,
#   stat = "identity",
#   position = "identity",
#   ...,
#   parse = FALSE,
#   nudge_x = 0,
#   nudge_y = 0,
#   check_overlap = FALSE,
#   na.rm = FALSE,
#   show.legend = NA,
#   inherit.aes = TRUE
# ) {
#   if (!missing(nudge_x) || !missing(nudge_y)) {
#     if (!missing(position)) {
#       stop(
#         "Specify either `position` or `nudge_x`/`nudge_y`",
#         call. = FALSE
#       )
#     }
#
#     position = ggplot2::position_nudge(nudge_x, nudge_y)
#   }
#
#   ggplot2::layer(
#     data = data,
#     mapping = mapping,
#     stat = stat,
#     geom = GeomShadowText,
#     position = position,
#     show.legend = show.legend,
#     inherit.aes = inherit.aes,
#     params = list(
#       parse = parse,
#       check_overlap = check_overlap,
#       na.rm = na.rm,
#       ...
#     ),
#     check.param = FALSE
#   )
# }
#
#
# ##' ShadowText Geom
# ##'
# ##' N.B. changed names to match my expectations.
# ##'
# ##' @rdname ggproto-shadowtext
# ##' @title GeomShadowText
# ##' @importFrom ggplot2 ggproto
# ##' @importFrom ggplot2 aes
# ##' @importFrom ggplot2 draw_key_text
# ##' @importFrom ggplot2 Geom
# ##' @importFrom ggplot2 .pt
# ##' @importFrom scales alpha
# ##' @author Guangchuang Yu
# GeomShadowText = ggplot2::ggproto(
#   "GeomShadowText",
#   ggplot2::Geom,
#   required_aes = c("x", "y", "label"),
#   default_aes = ggplot2::aes(
#     fill = "white",
#     size = 3.88,
#     angle = 0,
#     hjust = 0.5,
#     vjust = 0.5,
#     alpha = NA,
#     family = "",
#     fontface = 1,
#     lineheight = 1.2,
#     colour = "black",
#     linewidth = 0.1
#   ),
#   optional_aes = c("subset"),
#   setup_data = function(data, params) {
#     if (is.null(data$subset)) {
#       return(data)
#     }
#     data[which(data$subset), ]
#   },
#   draw_panel = function(
#   data,
#   panel_params,
#   coord,
#   parse = FALSE,
#   na.rm = FALSE,
#   check_overlap = FALSE
#   ) {
#     lab = data$label
#     if (parse) {
#       lab = parse(text = as.character(lab))
#     }
#
#     data = coord$transform(data, panel_params)
#     if (is.character(data$vjust)) {
#       data$vjust = compute_just(data$vjust, data$y)
#     }
#     if (is.character(data$hjust)) {
#       data$hjust = compute_just(data$hjust, data$x)
#     }
#
#     shadowtextGrob(
#       lab,
#       data$x,
#       data$y,
#       default.units = "native",
#       hjust = data$hjust,
#       vjust = data$vjust,
#       rot = data$angle,
#       bg.colour = ggplot2::alpha(data$colour, data$alpha),
#       bg.r = data$linewidth,
#       gp = grid::gpar(
#         col = ggplot2::alpha(data$fill, data$alpha),
#         fontsize = data$size * .pt,
#         fontfamily = data$family,
#         fontface = data$fontface,
#         lineheight = data$lineheight
#       ),
#       check.overlap = check_overlap
#     )
#   },
#   draw_key = ggplot2::draw_key_text
# )
#
# # ##' @rdname ggproto-shadowtext
# # ##' @format NULL
# # ##' @usage NULL
# # ##' @export
# # GeomShadowtext <- GeomShadowText
#
#
# compute_just = function(
#   just,
#   a = 0.5,
#   b = a,
#   angle = 0
# ) {
#   if (!is.character(just)) {
#     return(just)
#   }
#   if (any(grepl("outward|inward", just))) {
#     angle = angle %% 360
#     angle = ifelse(angle > 180, angle - 360, angle)
#     angle = ifelse(angle < -180, angle + 360, angle)
#     rotated_forward = grepl("outward|inward", just) & (angle >
#       45 & angle < 135)
#     rotated_backwards = grepl("outward|inward", just) &
#       (angle < -45 & angle > -135)
#     ab = ifelse(
#       rotated_forward | rotated_backwards,
#       b,
#       a
#     )
#     just_swap = rotated_backwards | abs(angle) > 135
#     inward = (just == "inward" & !just_swap | just == "outward" &
#       just_swap)
#     just[inward] = c("left", "middle", "right")[just_dir(ab[inward])]
#     outward = (just == "outward" & !just_swap) | (just ==
#       "inward" & just_swap)
#     just[outward] = c("right", "middle", "left")[just_dir(ab[outward])]
#   }
#   unname(c(
#     left = 0,
#     center = 0.5,
#     right = 1,
#     bottom = 0,
#     middle = 0.5,
#     top = 1
#   )[just])
# }
#
#
# just_dir = function(
#   x,
#   tol = 0.001
# ) {
#   out = rep(2L, length(x))
#   out[x < 0.5 - tol] = 1L
#   out[x > 0.5 + tol] = 3L
#   out
# }
#
# .pt = 2.845276
