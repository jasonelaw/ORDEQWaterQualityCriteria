## code to prepare `final304a_acute` dataset goes here
ac <- read.csv(
  "data-raw/final304a_acute.csv",
  stringsAsFactors = FALSE,
  strip.white = TRUE,
  skip = 2
)
ac$data <- "Acute"
ac <- ac[, c(1, 3:5, 7:8, 11, 16:20)] # remove blank columns
colnm <- c(
  "Species",
  "Hardness",
  "pH",
  "DOC",
  "EC_LC",
  "Reference",
  "Reason_Excluded",
  "Genus",
  "Taxa_Group",
  "DOC_Notes",
  "Dilution_Water",
  "data"
)
names(ac) <- colnm
NArows <- row.names(ac[is.na(ac$pH), ]) # remove blank rows
ac <- ac[!row.names(ac) %in% NArows, ]
NOinput <- row.names(ac[ac$Hardness == "-", ]) # remove studies lacking input parameters
ac <- ac[!row.names(ac) %in% NOinput, ]

final304a_acute <- ac
