#' @title compute_calib_curve
#'
#' @description Provides an overview table for the time and scope conditions of
#'     a data set
#' @param dat A data set object
#' @param id Scope (e.g., country codes or individual IDs)
#' @param time Time (e.g., time periods are given by years, months, ...)
#'
#' @return A data frame object
#' @examples
#'
#' @export
#' @importFrom dplyr "%>%" mutate left_join group_by ungroup
# Usage
# raw.file <- "202111_Reduction_IS_dilution_test_data/Calibration_lip1_pos_IS_dilution_02032022.xlsx"
# tech.rep <- 2
# concentrations <- c(0, 0.001, 0.025, 0.1, 0.25,
#                     1, 2.5, 10, 40, 160)
#
# models <-
#   compute_calib_curve( raw.file = "202111_Reduction_IS_dilution_test_data/Calibration_lip1_pos_IS_dilution_02032022.xlsx",
#                        tech.rep = 2,
#                        concentrations = c(0, 0.001, 0.025, 0.1, 0.25,
#                                           1, 2.5, 10, 40, 160))

compute_calib_curve <-
  function( raw.file = NULL,
            concentration.file = NULL,
            dilution.nr = NULL,
            k = NULL, # If specify k, it should be a vector, each row indicates one identity and its k
            choose.normalizer = FALSE,
            model_type = "gam",
            weight_type = "none" # none, w1x, w1x2
    ){

    #library(tidyverse)

    if (!is.data.frame(raw.file)){

      raw <-
        openxlsx::read.xlsx(raw.file, sheet = 1)

    } else {

      raw <- raw.file

    }

    if (!is.data.frame(concentration.file)){

      concentration <- openxlsx::read.xlsx(concentration.file, sheet = 1)

    } else {

      concentration <- concentration.file

    }

    concentration <-
      concentration %>%
      tidyr::pivot_longer(-Identity, names_to = "Sample", values_to = "Concentration")

    data <-
      raw %>%
      dplyr::rename( Identity = 1,
              Normalizer = 2) %>%
      tidyr::pivot_longer( !c(Identity, Normalizer),
                    names_to = "Sample",
                    values_to = "Intensity" ) %>%
      left_join( concentration, by = c("Identity", "Sample")) %>%
      group_by( Identity, Normalizer, Concentration ) %>%
      mutate( Rep = row_number()) %>%
      ungroup()

    calc_dev <- function(y, yhat) {
      if (all(is.na(yhat))) return(NA_real_)
      sst <- sum((y - mean(y, na.rm = TRUE))^2, na.rm = TRUE)
      sse <- sum((y - yhat)^2, na.rm = TRUE)
      if (sst == 0) return(NA_real_)
      1 - sse/sst
    }

    get_weights <- function(df, wt_type) {
      if (wt_type == "none") return(rep(1, nrow(df)))
      pos <- df$Concentration[df$Concentration > 0]
      if (length(pos) == 0) return(rep(1, nrow(df)))
      eps <- min(pos, na.rm = TRUE) / 10
      denom <- pmax(df$Concentration, eps)
      if (wt_type == "w1x") return(1/denom)
      if (wt_type == "w1x2") return(1/(denom^2))
      rep(1, nrow(df))
    }

    fit_model <- function(df, k_val, wt_type, m_type) {
      w <- get_weights(df, wt_type)

      if (m_type == "log_log") {
        df_fit <- df %>% filter(Concentration > 0, Intensity > 0)
        w <- get_weights(df_fit, wt_type)
        if (nrow(df_fit) < 3) return(NULL)
        return(lm(log(Intensity) ~ log(Concentration), data = df_fit, weights = w))
      }

      if (m_type == "gam") {
        k_use <- k_val
        if (is.na(k_use) || k_use <= 0) k_use <- min(10, max(3, length(unique(df$Concentration))))
        return(mgcv::gam(Intensity ~ s(Concentration, k = k_use), data = df, method = "REML", weights = w))
      }

      if (m_type == "linear") {
        return(lm(Intensity ~ Concentration, data = df, weights = w))
      }
      if (m_type == "quadratic") {
        return(lm(Intensity ~ poly(Concentration, 2, raw = TRUE), data = df, weights = w))
      }
      if (m_type == "cubic") {
        return(lm(Intensity ~ poly(Concentration, 3, raw = TRUE), data = df, weights = w))
      }

      return(mgcv::gam(Intensity ~ s(Concentration, k = k_val), data = df, method = "REML", weights = w))
    }

    mods <- list()
    devis <- data.frame()
    ids <- unique(data$Identity)
    norms <- unique(data$Normalizer)

    if (is.null(k)) {

      k <- matrix(rep(dilution.nr, length(ids)), nrow = length(ids), ncol = length(norms))
      rownames(k) <- ids
      colnames(k) <- norms

    }

    for (i in 1:length(ids)){

      data.i <- data[data$Identity == ids[i], ]

      mod.i <- lapply( norms,
                       function(x, data){
                         d <- data[data$Normalizer == x, ]
                         k.i.x <- k[i, x]

                         if (model_type == "gam") {
                           mod <- NULL
                           repeatn <- 1
                           while( is.null(mod) && repeatn <= 50 && k.i.x > 0) {
                             repeatn <- repeatn + 1
                             try(
                               mod <- fit_model(d, k.i.x, weight_type, model_type)
                             )
                             k.i.x <- k.i.x - 1
                           }
                         } else {
                           mod <- fit_model(d, k.i.x, weight_type, model_type)
                         }

                         return(mod)
                       },
                       data = data.i)

      names(mod.i) <- norms

      k.i <- t(sapply(mod.i, function(x){
        if (is.null(x)) return(NA_real_)
        if (inherits(x, "gam")) {
          length(x$coefficients)
        } else {
          length(coef(x))
        }
      }))

      k[i, ] <- k.i

      devi <- t(sapply(seq_along(mod.i), function(idx){
                                m <- mod.i[[idx]]
                                if (is.null(m) || is.null(m$model)) return(NA_real_)
                                dfm <- m$model
                                if (model_type == "log_log") {
                                  y <- dfm$Intensity
                                  yhat <- exp(predict(m, newdata = dfm))
                                } else {
                                  y <- dfm$Intensity
                                  yhat <- fitted(m)
                                }
                                b <- calc_dev(y, yhat)
                                return(b)
                            })) %>% as.data.frame()

      devis <- rbind(devis, devi)
      mods[[ids[i]]] <- mod.i
    }

    names(mods) <- ids
    if (!is.null(dim(devis)) && nrow(devis) == length(ids)) {
      rownames(devis) <- ids
    }

    # Output the whole grid of k
    k.w <-
      k %>%
      as.data.frame()

    result <- list( mods = mods,
            k = k.w,
            devis = devis)

    if (choose.normalizer == TRUE){

      result <-
        choose_normalizer_from_calibration( mods = result$mods,
                                            devis = result$devis,
                                            k = result$k)

    }

    data <-
      data  %>%
      mutate(x = Concentration,
             fit = Intensity)

    data.split <- split(data, f = data$Identity)
    data.split <- lapply(data.split, function(x){ split(x, f = x$Normalizer) })

    result$data <- data.split
    result$model_type <- model_type
    result$weight_type <- weight_type
    return(result)

  }

#' @title choose_normalizer_from_calibration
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
#'
choose_normalizer_from_calibration <-
  function( mods = NULL,
            devis = NULL,
            k = NULL,
            selection = NULL # if not null, should be a matrix with same dimension as devis, values are TRUE or FALSE indicating force selection
    ){

    # Guard against empty inputs
    if (is.null(devis) || is.null(mods) || length(mods) == 0 || nrow(devis) == 0 || ncol(devis) == 0) {
      return(list(mods = mods, normalizer = data.frame()))
    }

    # Normalize selection to a logical matrix aligned to devis
    if (is.null(selection)) {
      selection <- matrix(FALSE, nrow = nrow(devis), ncol = ncol(devis))
    } else if (!is.matrix(selection)) {
      selection <- as.matrix(selection)
    }
    if (nrow(selection) != nrow(devis) || ncol(selection) != ncol(devis)) {
      selection <- matrix(FALSE, nrow = nrow(devis), ncol = ncol(devis))
    }
    rownames(selection) <- rownames(devis)
    colnames(selection) <- colnames(devis)

    devi.max.ind <-
      sapply(1:nrow(devis),
             function(x){
               sel <- which(selection[x, ] == TRUE)
               if (length(sel) == 0){
                  devi.row <- as.numeric(devis[x, ])
                  if (all(is.na(devi.row))) return(1)
                  which.min(devi.row)
               } else {
                  sel
               }
         })

    devi.max <-
      sapply(1:nrow(devis), function(x){
        devi.row <- as.numeric(devis[x, ])
        idx <- devi.max.ind[x]
        if (is.na(idx)) return(NA_real_)
        devi.row[idx]
      })

    k.choose <-
      sapply(1:nrow(k), function(x){ k[x , devi.max.ind[x]] })

    normalizer.choose <-
      data.frame( Identity = rownames(devis),
                  Normalizer = colnames(devis)[devi.max.ind],
                  k = k.choose,
                  deviance = devi.max)

    mods.choose <-
      apply(normalizer.choose, 1, function(x){ mods[[x["Identity"]]][[x["Normalizer"]]]})

    names(mods.choose) <- normalizer.choose$Identity

    result <- list( mods = mods.choose,
                    normalizer = normalizer.choose)

    return(result)
  }
