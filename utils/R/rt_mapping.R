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
  function( ref.file){

    #library(tidyverse)

    ##### Import

    ### Reference files
    ref <-
      openxlsx::read.xlsx(ref.file, sheet = 1) %>%
      dplyr::rename(RT.old = 1,
             RT.new = 2) %>%
      mutate(RT.old = as.numeric(RT.old),
             RT.new = as.numeric(RT.new) )%>%
      arrange(RT.old)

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

    #library(tidyverse)

    ### Files to predict
    pred.input <-
      openxlsx::read.xlsx(ref.file, sheet = 2, skipEmptyRows = FALSE) %>%
      rename(RT.to.pred = 1)

    ##### Fit on matched features
    ref <-
      ref %>%
      arrange(RT.old)

    fit <- pracma::ppfit(ref$RT.old,
                         ref$RT.new,
                         xi = ref$RT.old,
                         method = curve_type)

    ##### Prediction

    ### Impute -99 for missings
    pred.input$RT.to.pred <-
      ifelse(is.na(pred.input$RT.to.pred), -99, pred.input$RT.to.pred)

    pred <- pracma::ppval(fit, pred.input$RT.to.pred)

    ### Out of range part
    out.range <- Hmisc::approxExtrap(ref$RT.old,
                                     ref$RT.new,
                                     pred.input$RT.to.pred,
                                     method = "linear",
                                     rule = 2,
                                     ties = mean,
                                     na.rm = FALSE)

    result <-
      cbind(pred.input,
            RT.predicted = pred,
            RT.out.range = out.range$y) %>%
      # data.frame( RT.to.pred = pred.input$RT.to.pred,
      #             RT.predicted = pred,
      #             RT.out.range = out.range$y) %>%
      mutate( RT.to.pred = if_else(RT.to.pred == -99, as.numeric(NA), RT.to.pred),
              RT.predicted = if_else(is.na(RT.predicted), RT.out.range, RT.predicted),
              RT.predicted = if_else(is.na(RT.to.pred), as.numeric(NA), RT.predicted),
              diff = RT.predicted - RT.to.pred) %>%
      select(-RT.out.range)

    #openxlsx::write.xlsx(new, "Predicted_RT.xlsx")

    return(result)
  }
