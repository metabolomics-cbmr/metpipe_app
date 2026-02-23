#' @title rt_mapping
#'
#' @description Provides an overview table for the time and scope conditions of
#'     a data set
#'
#' @param dat A data set object
#' @param id Scope (e.g., country codes or individual IDs)
#' @param time Time (e.g., time periods are given by years, months, ...)
#'
#' @return A data frame object that contains a summary of a sample that
#'     can later be converted to a TeX output using \code{overview_print}
#' @examples
#' @export
#' @importFrom dplyr "%>%" rename mutate arrange select

rt_mapping <-
  function(ref.file){

    ref <-
      openxlsx::read.xlsx(ref.file, sheet = 1) %>%
      dplyr::rename(RT.old = 1,
                    RT.new = 2) %>%
      mutate(RT.old = as.numeric(RT.old),
             RT.new = as.numeric(RT.new)) %>%
      arrange(RT.old) %>%
      mutate(pair = seq_len(n()))

    return(ref)
  }

#' @title rt_mapping_predict
#'
#' @description Provides an overview table for the time and scope conditions of
#'     a data set
#'
#' @param dat A data set object
#' @param id Scope (e.g., country codes or individual IDs)
#' @param time Time (e.g., time periods are given by years, months, ...)
#'
#' @return A data frame object that contains a summary of a sample that
#'     can later be converted to a TeX output using \code{overview_print}
#' @examples
#' @export
#' @importFrom dplyr "%>%" rename mutate arrange select
#'
rt_mapping_predict <-
  function( ref.file = NULL,
            ref = NULL,
            curve_type = "cubic"){

    # Use rows with both RT.old and RT.new for model fit
    if (!"pair" %in% names(ref)) {
      ref$pair <- seq_len(nrow(ref))
    }
    ref <- ref %>% arrange(RT.old)
    fit_data <- ref %>% filter(!is.na(RT.old), !is.na(RT.new))
    if (nrow(fit_data) == 0) stop("No rows with both RT.old and RT.new available for fitting")

    if (curve_type == "gam") {
      k_val <- min(10, max(3, length(unique(fit_data$RT.old))))
      fit <- mgcv::gam(RT.new ~ s(RT.old, bs = "cs", k = k_val), data = fit_data, method = "REML")
      predict_fun <- function(x) predict(fit, newdata = data.frame(RT.old = x), type = "response")
    } else {
      fit <- pracma::ppfit(fit_data$RT.old,
                           fit_data$RT.new,
                           xi = fit_data$RT.old,
                           method = curve_type)
      predict_fun <- function(x) pracma::ppval(fit, x)
    }

    # Identify rows needing prediction: missing RT.new but have RT.old
    pred_idx <- which(is.na(ref$RT.new) & !is.na(ref$RT.old))
    ref$Predicted <- FALSE

    if (length(pred_idx) > 0) {
      x_pred <- ref$RT.old[pred_idx]
      pred <- predict_fun(x_pred)

      # Out-of-range linear extrapolation fallback
      out.range <- Hmisc::approxExtrap(fit_data$RT.old,
                                       fit_data$RT.new,
                                       x_pred,
                                       method = "linear",
                                       rule = 2,
                                       ties = mean,
                                       na.rm = FALSE)

      pred <- ifelse(is.na(pred), out.range$y, pred)
      ref$RT.new[pred_idx] <- pred
      ref$Predicted[pred_idx] <- TRUE
    }

    ref$diff <- ref$RT.new - ref$RT.old

    return(ref)
  }
