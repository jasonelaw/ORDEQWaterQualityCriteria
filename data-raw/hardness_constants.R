## code to prepare `hardness_constants` dataset goes here

hardness_constants <- tibble::tribble(
  ~analyte , ~toxicity , ~m     , ~b      , ~cf.b    , ~cf.m    ,
  "Cd"     , "acute"   , 1.128  , -3.828  , 1        , 0        ,
  "Cr"     , "acute"   , 0.819  ,  3.7256 , 0.316    , 0        ,
  "Cu"     , "acute"   , 0.9422 , -1.464  , 1        , 0        ,
  "Pb"     , "acute"   , 1.273  , -1.46   , 1.46203  , 0.145712 ,
  "Ni"     , "acute"   , 0.846  ,  2.255  , 0.998    , 0        ,
  "Ag"     , "acute"   , 1.72   , -6.59   , 0.85     , 0        ,
  "Zn"     , "acute"   , 0.8473 ,  0.884  , 0.978    , 0        ,
  "Cd"     , "chronic" , 0.7409 , -4.719  , 1.101672 , 0.041838 ,
  "Cr"     , "chronic" , 0.819  ,  0.6848 , 0.86     , 0        ,
  "Cu"     , "chronic" , 0.8545 , -1.465  , 1        , 0        ,
  "Pb"     , "chronic" , 1.273  , -4.705  , 1.46203  , 0.145712 ,
  "Ni"     , "chronic" , 0.846  ,  0.0584 , 0.997    , 0        ,
  "Zn"     , "chronic" , 0.8473 ,  0.884  , 0.986    , 0        ,
) |>
  dplyr::mutate(
    toxicity = factor(toxicity, levels = c("acute", "chronic"))
  )
