#Test that rcatfish_journals returns proper journal information


test_that("Test that rcatfish_journals returns proper journal information",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  journal.hit <- rcatfish_journals(query = "Buntbarsche", verbose = FALSE)
  expect_identical(colnames(journal.hit), c("Query", "Journals"))
  expect_length(grep("Buntbarsche Bulletin American Cichlid Association; 1966 up to the present / Journal of the American cichlid Association.", journal.hit$Journals, fixed = TRUE), 1)
  expect_gt(nrow(rcatfish_journals(query = "Journal of Zoology", phrase = TRUE, verbose = FALSE)), 0)
})
