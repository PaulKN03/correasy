#' Easy Correlation Analysis with Tables and Plots
#'
#' This function performs correlation analysis between two variables and returns
#' both statistical results in a table and a scatter plot with regression line.
#'
#' @author Paul Kiarie Njoroge
#'
#' @param x Numeric vector (first variable)
#' @param y Numeric vector (second variable)
#' @param method Correlation method: "pearson" (default), "kendall", or "spearman"
#' @param conf_level Confidence level for confidence intervals (default = 0.95)
#' @param plot_title Title for the scatter plot (optional)
#' @param x_label Label for x-axis (optional)
#' @param y_label Label for y-axis (optional)
#' @param plot_theme ggplot2 theme for the plot (default is theme_minimal())
#'
#' @return A list containing:
#'   \item{statistics}{Data frame with correlation statistics}
#'   \item{plot}{ggplot object of the scatter plot with regression line}
#'   \item{correlation}{Full correlation test results}
#'   \item{linear_model}{Linear model object}
#'
#' @examples
#' # Basic usage
#' data(mtcars)
#' result <- correlate_easy(mtcars$mpg, mtcars$hp)
#' print(result)
#'
#' @export
correlate_easy <- function(x, y, method = "pearson", conf_level = 0.95, 
                          plot_title = NULL, x_label = NULL, y_label = NULL,
                          plot_theme = ggplot2::theme_minimal()) {
  
  # Input validation
  if (length(x) != length(y)) {
    stop("Vectors x and y must have the same length")
  }
  
  if (!is.numeric(x) | !is.numeric(y)) {
    stop("Both x and y must be numeric vectors")
  }
  
  # Remove missing values pairwise
  complete_cases <- complete.cases(x, y)
  x_clean <- x[complete_cases]
  y_clean <- y[complete_cases]
  n <- length(x_clean)
  
  if (n < 3) {
    stop("Insufficient complete cases for correlation analysis")
  }
  
  # Perform correlation test
  cor_test <- stats::cor.test(x_clean, y_clean, 
                             method = method, 
                             conf.level = conf_level)
  
  # Calculate additional statistics
  lm_fit <- stats::lm(y_clean ~ x_clean)
  r_squared <- summary(lm_fit)$r.squared
  slope <- coef(lm_fit)[2]
  intercept <- coef(lm_fit)[1]
  
  # Create statistics table
  stats_table <- data.frame(
    Statistic = c("Correlation Coefficient", "P-value", "Sample Size", 
                  "Confidence Interval Lower", "Confidence Interval Upper",
                  "R-squared", "Slope", "Intercept", "Method"),
    Value = c(round(cor_test$estimate, 4),
              format.pval(cor_test$p.value, digits = 4),
              n,
              round(cor_test$conf.int[1], 4),
              round(cor_test$conf.int[2], 4),
              round(r_squared, 4),
              round(slope, 4),
              round(intercept, 4),
              method)
  )
  
  # Create scatter plot with regression line
  plot_data <- data.frame(x = x_clean, y = y_clean)
  
  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = x, y = y)) +
    ggplot2::geom_point(alpha = 0.6, color = "steelblue") +
    ggplot2::geom_smooth(method = "lm", se = TRUE, color = "red", 
                         fill = "lightpink", alpha = 0.3) +
    plot_theme +
    ggplot2::labs(
      title = if (!is.null(plot_title)) plot_title else "Scatter Plot with Regression Line",
      x = if (!is.null(x_label)) x_label else deparse(substitute(x)),
      y = if (!is.null(y_label)) y_label else deparse(substitute(y))
    ) +
    ggplot2::annotate("text", x = Inf, y = Inf, 
                     label = paste0("r = ", round(cor_test$estimate, 3), 
                                   ", p = ", format.pval(cor_test$p.value, digits = 3),
                                   ", n = ", n),
                     hjust = 1.1, vjust = 1.1, size = 4, color = "darkred")
  
  # Return results
  result <- list(
    statistics = stats_table,
    plot = p,
    correlation = cor_test,
    linear_model = lm_fit
  )
  
  class(result) <- "correasy_result"
  return(result)
}

#' Print method for correasy_result objects
#'
#' @param x correasy_result object
#' @param ... additional arguments
#'
#' @export
print.correasy_result <- function(x, ...) {
  cat("Correlation Easy Results\n")
  cat("========================\n\n")
  cat("Statistical Summary:\n")
  print(x$statistics, row.names = FALSE)
  cat("\n")
  print(x$plot)
}
