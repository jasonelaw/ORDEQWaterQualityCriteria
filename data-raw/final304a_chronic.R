## code to prepare `final304a_chronic` dataset goes here

ch <- read.csv(
  "data-raw/final304a_chronic.csv",
  stringsAsFactors = FALSE,
  strip.white = TRUE,
  skip = 2
)
ch$data <- "Chronic"
ch <- ch[, c(1:4, 7:8, 11, 16:20)] # remove blank columns
names(ch) <- colnm
NArows <- row.names(ch[is.na(ch$pH), ]) # remove blank rows
ch <- ch[!row.names(ch) %in% NArows, ]

final304a_chronic <- ch
