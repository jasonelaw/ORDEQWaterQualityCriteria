source("data-raw/hardness_constants.R")
source("data-raw/blm_params.R")
source("data-raw/blm_ecoregion_defaults.R")
source("data-raw/final304a_chronic.R")
source("data-raw/final304a_acute.R")

usethis::use_data(
  hardness_constants,
  blm_params,
  blm_ecoregion_defaults,
  final304a_acute,
  final304a_chronic,
  internal = TRUE,
  overwrite = TRUE
)
