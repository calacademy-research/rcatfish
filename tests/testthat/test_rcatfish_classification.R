#Test that rcatfish_classification returns proper information


test_that("Test that rcatfish_classification returns proper groupings",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  classification.hit <- rcatfish_classification()
  expect_identical(colnames(classification.hit), c("Class", "Order", "Suborder", "Family", "Subfamily", "Author", "CommonName"))
  lamnidae <- which(classification.hit$Family == "Lamnidae")
  expect_equal(classification.hit$CommonName[lamnidae], "mackerel sharks")
  expect_equal(classification.hit$Author[lamnidae], "Bonaparte 1835")
  expect_equal(classification.hit$Class[lamnidae], "Elasmobranchii")
  expect_identical(unlist(classification.hit[1,], use.names = FALSE), c("Myxini", NA, NA, NA, NA, NA, NA))
  expect_gt(nrow(classification.hit), 1000)
})
