#' @title Plot L0cptfix object
#' @description Plots the estimated trend of L0cptfix object.
#' @param x The output of L0cptfix
#' @param ... ignore
#'
#' @method plot L0cptfix
#' @import ggplot2
#' @return Plots a "L0cptfix" object.
#' @details
#' The vertical blue dashed line in the plot's x-axis represents the detected change point location.
#'
#' @examples
#' n = 500
#' sigma = 0.7
#' tau = c(0.1, 0.25, 0.3, 0.4, 0.7, 0.85, 0.95)
#' h = c(-1, 5, 3, 0, -1, 2, 0, -1)
#' seed = 50
#' blocksdata = SimuBlocks(n, sigma, seed, tau, h)
#'
#' k = 7
#' first = 0
#' last = 1
#' blocksdatafit_fix = L0cpt.fix(blocksdata$y, k, first, last)
#' plot(blocksdatafit_fix)
#'
#' @export
plot.L0cptfix <- function(x, ...){
  ob = x$y
  n = length(ob)
  df <- data.frame(loc = 1:n, input = ob, fit = x$yk)

  plotObject <- ggplot(data = df, aes(x = .data$loc)) +
    geom_point(aes(y = .data$input, color = "Observation"), size = 2) +
    geom_line(aes(y = .data$fit, color = "Fitted trend"), linewidth = 1, linetype = "dashed") +
    geom_vline(xintercept = x$Ak,
               color = "blue",
               linetype = "dotted",
               linewidth = 0.8) +
    scale_color_manual(
      name = "",
      values = c("Fitted trend" = "red", "Observation" = "grey"),
      labels = c("Fitted trend", "Observation")
    ) +
    labs(x = " ", y = "Value") +
    theme_minimal() +
    theme(axis.text = element_text(size = 14),
          legend.position = c(0.8, 0.9),
          legend.text = element_text(size = 14))
  plotObject
}



#' @title Plot L0cptopt object
#' @description Plots the optimal trend of L0cptopt object.
#' @param x The output of L0cptopt
#' @param ... ignore
#'
#' @method plot L0cptopt
#' @import ggplot2
#' @details
#' The vertical blue dashed line in the plot's x-axis represents the detected change point location.
#'
#' @return Plots a "L0cptopt" object.
#' @examples
#' n = 500
#' sigma = 0.7
#' tau = c(0.1, 0.25, 0.3, 0.4, 0.7, 0.85, 0.95)
#' h = c(-1, 5, 3, 0, -1, 2, 0, -1)
#' seed = 50
#' blocksdata = SimuBlocks(n, sigma, seed, tau, h)
#'
#' kmax = 15
#' first = 0
#' last = 1
#' blocksdatafit_opt = L0cpt.opt(blocksdata$y, kmax, first, last, "bic")
#' plot(blocksdatafit_opt)
#'
#' @export
plot.L0cptopt <- function(x, ...){
  ob = x$y
  n = length(ob)
  df <- data.frame(loc = 1:n, input = ob, fit = x$yopt)

  plotObject <- ggplot(data = df, aes(x = .data$loc)) +
    geom_point(aes(y = .data$input, color = "Observation"), size = 2) +
    geom_line(aes(y = .data$fit, color = "Fitted trend"), linewidth = 1, linetype = "dashed") +
    geom_vline(xintercept = x$Aopt,
               color = "blue",
               linetype = "dotted",
               linewidth = 0.8) +
    scale_color_manual(
      name = "",
      values = c("Fitted trend" = "red", "Observation" = "grey"),
      labels = c("Fitted trend", "Observation")
    ) +
    labs(x = " ", y = "Value") +
    theme_minimal() +
    theme(axis.text = element_text(size = 14),
          legend.position = c(0.8, 0.9),
          legend.text = element_text(size = 14))
  plotObject
}
