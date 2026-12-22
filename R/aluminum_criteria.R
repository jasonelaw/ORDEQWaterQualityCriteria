# File: Aluminum_Criteria_Calculator_R_Code.R
# Updated: 11/15/2019
# Code developed using R version 3.4.1

# Purpose: This script takes data from multiple paired sampling events and calculates
#          criteria magnitude values consistent with EPA's 2018 final 304(a) aquatic life
#          criteria recommendations for aluminum.

# Notes for use:
# - You will need to edit capitalized placeholder text in rows # 31, 175, 180, 194-196, 198,
#   and 205-206 with your specific file paths or column names in order to run the code.
# - Make sure to fill in placeholders as directed, following the examples.
# - To run this script, you will also need "final304a_acute.csv" and "final304a_chronic.csv".
# - These CSV files feed into a function that calculates acute and chronic criteria
#   magnitude values (CMC/CCCs) for sampling events with paired pH, hardness, and DOC data.
# - R is case-sensitive and errors will occur if file names/paths don't match exactly.
# - If you've renamed the two CSV files containing the acute and chronic toxicity datasets,
#   you will need to edit the file names accordingly in rows # 34 and 46.
# - The following code relies on functions contained in the dplyr and data.table packages.
#   Install these packages if you don't already have them before proceeding.
# - If water chemistry data inputs fall outside accepted model bounds, they will be flagged,
#   and caps will be placed on the inputs and reflected in your output file.

# Load libraries (install packages if needed) ---------------------------------------------------
#library("dplyr")
#library("data.table")

# Set working directory where "final304a_acute.csv" and "final304a_chronic.csv" are located.
# Example: ("C:/Users/MyName/Documents/MyFolder")
#setwd("PLACEHOLDER:/WORKING DIRECTORY FILEPATH HERE")

# Read in 304(a) acute and chronic datasets and prepare for processing

final304a_data <- function() {
  all <- rbind(final304a_acute, final304a_chronic) # merge acute and chronic datasets
  all$EC_LC <- gsub(",", "", all$EC_LC) # remove special characters
  fields <- c("Hardness", "pH", "DOC", "EC_LC") # convert fields to numeric format
  all[fields] <- sapply(all[fields], as.numeric)

  invert <- c(
    "Physa",
    "Lampsilis",
    "Lymnaea",
    "Aeolosoma",
    "Brachionus",
    "Ceriodaphnia",
    "Daphnia",
    "Stenocypris",
    "Crangonyx",
    "Hyalella",
    "Acroneuria",
    "Chironomus",
    "Paratanytarsus",
    "Nais",
    "Melanoides"
  )
  vert <- c(
    "Hyla",
    "Rana",
    "Oncorhynchus",
    "Salmo",
    "Salvelinus",
    "Lepomis",
    "Hybognathus",
    "Pimephales",
    "Micropterus",
    "Danio",
    "Poecilia"
  )

  all$Grouping <- ifelse(
    all$Genus %in% invert,
    "Invertebrate",
    ifelse(all$Genus %in% vert, "Vertebrate", "")
  )

  all <- all[all$Reason_Excluded == "", ] # remove studies excluded from SMAV
  all
}

# Load function to run 304(a) aluminum MLRs  ----------------------------------------------------
criteria_calc2 <- function(pH, hardness, DOC, data = final304a_data()) {
  # check inputs against bounds, apply caps if necessary

  # MLRs
  data$Normalized_Conc <- ifelse(
    data$Grouping == "Invertebrate",
    # if invertebrate, apply invertebrate MLR
    # model.matrix(~ log(doc) + ph + I(ph^2) + log(h) + ph:log(h), data = m)
    exp(
      log(data$EC_LC) -
        0.597 * (log(data$DOC) - log(DOC)) -
        8.802 * (data$pH - pH) -
        2.089 * (log(data$Hardness) - log(hardness)) +
        0.491 * (data$pH^2 - pH^2) +
        0.23 * (data$pH * (log(data$Hardness)) - pH * (log(hardness)))
    ),
    # if not invertebrate, apply vertebrate MLR
    exp(
      log(data$EC_LC) -
        2.209 * (log(data$DOC) - log(DOC)) -
        2.041 * (data$pH - pH) -
        1.862 * (log(data$Hardness) - log(hardness)) +
        0.232 * (data$pH * (log(data$Hardness)) - pH * (log(hardness))) +
        0.261 * (data$pH * log(data$DOC) - pH * log(DOC))
    )
  )

  # calculate SMVs and calculate GMVs - take geomean of unique SMAVs
  summary <- data |>
    dplyr::group_by(data, Genus, Species) |>
    dplyr::summarise(
      smv = exp(mean(log(Normalized_Conc)))
    ) |>
    dplyr::summarise(
      gmv = exp(mean(log(smv)))
    )

  # generate ranked GMAV/GMCV table - table is grouped by data
  summary <- summary |>
    dplyr::mutate(
      rank = rank(gmv, ties.method = "first"),
      n = dplyr::n()
    ) |>
    dplyr::filter(rank %in% 1:4)

  fv <- summary |>
    dplyr::summarise(
      FV = fv(gmv, rank, n)
    )

  ranks <- summary |>
    tidyr::pivot_wider(
      id_cols = c(),
      names_from = c(Genus, data),
      values_from = gmv
    )

  tibble::tibble(
    pH = pH,
    hardness = hardness,
    DOC = DOC,
    FAV = fv$FV[fv$data == "Acute"],
    CMC = FAV / 2,
    Final_CMC = round_final(CMC),
    CCC = fv$FV[fv$data == "Chronic"],
    Final_CCC = round_final(CCC),
    ranks
  )
}

# First attempt - pretty slow.
aluminum_criteria2 <- function(pH, hardness, DOC) {
  clamp <- function(x, min, max) {
    pmax(pmin(x, max), min)
  }

  if (any(pH > 10.5 | pH < 5)) {
    warning("Some pH data outside MLR model bounds; limiting to 5-10.5")
    pH <- clamp(pH, 5, 10.5)
  }

  if (any(hardness > 430 | hardness < 0.01)) {
    warning(
      "Some hardness data outside MLR model bounds; limiting to 0.01 - 430"
    )
    # original calculation only set values <= 0 to 0.01, which makes little to
    # no sense
    hardness <- clamp(hardness, 0.01, 430)
  }

  if (any(DOC > 12 | DOC < 0.08)) {
    warning("Some DOC data outside MLR model bounds; limiting to 0.08 - 12")
    # original calculation only set values <= 0 to 0.08, which again makes no sense
    DOC <- clamp(DOC, 0.08, 12)
  }

  input <- tibble::tibble(pH = pH, hardness = hardness, DOC = DOC)
  purrr::list_rbind(purrr::pmap(input, criteria_calc2))
}

# ph <- c(6.5, 7.5)
# doc <- c(2, 3)
# hardness <- c(50, 100)
round_final <- function(x) {
  digits <- 2 - (1 + trunc(log10(abs(x))))
  round(x, digits = digits)
}

fv <- function(gmv, rnk, n) {
  #n <- length(gmv)
  p <- rnk / (n + 1)

  s2 <- (sum(log(gmv)^2) - ((sum(log(gmv))^2) / 4)) /
    (sum(p) - ((sum(sqrt(p))^2) / 4))
  fv <- exp(
    (sqrt(s2) * sqrt(0.05)) + (sum(log(gmv)) - (sqrt(s2) * sum(sqrt(p)))) / 4
  )
  fv
}

mlr <- function(formula, b, data) {
  mf <- model.frame(formula, data)
  m <- model.matrix(formula, mf)
  m %*% b
}

# Normalize toxicity data using regression equation, coefficients, and the values being calculated.
norm_pred <- function(formula, b, data, x) {
  data_p <- mlr(formula, b, data)
  x_p <- mlr(formula, b, x)
  m <- log(data$EC_LC) -
    outer(
      data_p[,, drop = TRUE],
      x_p[,, drop = TRUE],
      FUN = "-"
    )
  colnames(m) <- 1:ncol(m)
  data$norm_conc <- m
  data |> dplyr::select(data, Genus, Species, norm_conc)
}

# This function operates across on a
gmv <- function(x) {
  x <- x |>
    dplyr::group_by(data, Genus, Species)
  smv <- rowsum(x$norm_conc, dplyr::group_indices(x), reorder = TRUE) /
    dplyr::group_size(x)

  x <- x |>
    dplyr::summarise(ns = dplyr::n(), .groups = "drop_last")
  gmv <- rowsum(smv, dplyr::group_indices(x), reorder = TRUE) /
    dplyr::group_size(x)
  x <- x |> dplyr::summarise(n = dplyr::n(), .groups = "drop_last")
  x$gmv <- as.data.frame(exp(gmv))

  x |>
    dplyr::select(-n) |>
    tidyr::unpack(gmv) |>
    tidyr::pivot_longer(
      -dplyr::all_of(c("data", "Genus")),
      names_to = "order",
      values_to = "gmv"
    ) |>
    dplyr::ungroup()
}

#' Calculate Aluminum Standard
#'
#' Calculates the US EPA's 2018 aluminum [aquatic life
#' criteria](https://www.epa.gov/wqc/2018-final-aquatic-life-criteria-aluminum-freshwater).
#' This code is vectorized on the inputs and calculates the standard quickly,
#' even for large datasets. Several issues with EPA's existing R code have been
#' fixed here.
#'
#' @param pH pH value, should be between 5 and 10.5
#' @param hardness hardness, should be between 0.01 and 430
#' @param DOC dissolved organic carbon, should be between 0.08 and 12
#'
#' @returns A `tibble` with acute and chronic water quality standards along with
#'   genus geometric mean values.
#' @export
#'
#' @examples
#' aluminum_criteria(7, 100, 3)
aluminum_criteria <- function(pH, hardness, DOC) {
  clamp <- function(x, min, max) {
    pmax(pmin(x, max), min)
  }

  if (any(pH > 10.5 | pH < 5)) {
    warning("Some pH data outside MLR model bounds; limiting to 5-10.5")
    pH <- clamp(pH, 5, 10.5)
  }

  if (any(hardness > 430 | hardness < 0.01)) {
    warning(
      "Some hardness data outside MLR model bounds; limiting to 0.01 - 430"
    )
    # original calculation only set values <= 0 to 0.01, which makes little to
    # no sense
    hardness <- clamp(hardness, 0.01, 430)
  }

  if (any(DOC > 12 | DOC < 0.08)) {
    warning("Some DOC data outside MLR model bounds; limiting to 0.08 - 12")
    # original calculation only set values <= 0 to 0.08, which again makes no sense
    DOC <- clamp(DOC, 0.08, 12)
  }
  x <- data.frame(pH = pH, DOC = DOC, Hardness = hardness)
  data <- final304a_data()
  data <- split(data, data$Grouping)
  b <- list(
    Invertebrate = c(-32.523, 0.597, 8.802, 2.089, -0.491, -0.23),
    Vertebrate = c(-7.371, 2.209, 2.041, 1.862, -0.232, -0.261)
  )
  fm <- list(
    Invertebrate = ~ log(DOC) +
      pH +
      log(Hardness) +
      I(pH^2) +
      pH:log(Hardness),
    Vertebrate = ~ log(DOC) +
      pH +
      log(Hardness) +
      pH:log(Hardness) +
      pH:log(DOC)
  )

  # Calculate normalized concentration using separate regression models for
  # Invert/Verts and combine the results
  args <- list(formula = fm, b = b, data = data)
  norm_conc <- purrr::pmap(args, norm_pred, x = x)
  norm_conc <- purrr::list_rbind(norm_conc, names_to = "Grouping")

  # Calcuate GMAV
  ret <- gmv(norm_conc)

  ret <- ret |>
    #group_by(order) |>
    dplyr::mutate(
      rnk = rank(gmv, ties.method = "first"),
      n = dplyr::n(),
      .by = c(order, data)
    ) |>
    dplyr::slice_min(rnk, n = 4, by = c(order, data))

  fv_data <- ret |>
    dplyr::summarise(
      fv = fv(gmv, rnk, n),
      .by = c(data, order)
    ) |>
    tidyr::pivot_wider(
      id_cols = order,
      names_from = data,
      values_from = fv
    ) |>
    dplyr::rename(FAV = Acute, CCC = Chronic) |>
    dplyr::mutate(
      CMC = FAV / 2,
      Final_CMC = round_final(CMC),
      Final_CCC = round_final(CCC)
    ) |>
    dplyr::arrange(order)

  taxa_data <- ret |>
    tidyr::pivot_wider(
      id_cols = order,
      names_from = c(data, Genus),
      values_from = gmv
    ) |>
    dplyr::arrange(order)
  # cbind(
  #   x,
  #   fv_data |> select(-order),
  #   taxa_data |> select(-order)
  # )
  fv_data |>
    dplyr::inner_join(taxa_data, by = "order") |>
    dplyr::mutate(order = as.integer(sub("^V", "", order))) |>
    dplyr::arrange(order)
}
