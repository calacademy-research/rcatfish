#Test the version of the catalog can be retrieved and parsed


test_that("#Test the version of the catalog can be retrieved and parsed",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  GetVersion <- rcatfish_version()
  expect_match(GetVersion, "^version of \\d{1,2} [A-Z][a-z]+\\.? \\d{4}$")
  expect_in(as.numeric(stringr::str_extract(GetVersion, "\\d{4}")), c(lubridate::year(lubridate::now()),lubridate::year(lubridate::now())-1))
})
