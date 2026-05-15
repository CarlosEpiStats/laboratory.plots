## code to prepare `demo_data` dataset goes here
load("data-raw/example_data.RData")
demo_data <- data
usethis::use_data(demo_data, overwrite = TRUE, internal = TRUE)
