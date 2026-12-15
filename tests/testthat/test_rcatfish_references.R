#Test that rcatfish_references returns proper reference information


test_that("rcatfish_references returns proper information",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  reference.hit <- rcatfish_references(query = "Heroina", type = "keyword", verbose = FALSE)
  expect_identical(colnames(reference.hit), c("Query", "RefNo", "Reference"))
  expect_identical(as.numeric(reference.hit$RefNo), 22574)
  expect_identical(reference.hit$Query, "Heroina")
  reference.hit2 <- rcatfish_references(query = c("2541", "2787"), type = "RefNo", verbose = FALSE)
  expect_identical(reference.hit2$Query, c("2541", "2787"))
  expect_identical(reference.hit2$RefNo, c("2541", "2787"))
  expect_identical(as.numeric(grep(pattern = "A review of the Sparidae and related families of perch-like fishes found in the waters of Japan", reference.hit2$Reference)), 1)
  expect_match(reference.hit2$Reference[1], "Proceedings of the United States National Museum v. 41 (no. 1875): 521-601", fixed = TRUE)
})

test_that("rcatfish_references warns when nothing is found",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  expect_warning(no.hit <- rcatfish_references(query = 999999999, type = "RefNo", verbose = FALSE), "No results found")
  expect_identical(nrow(no.hit), 0L)
})
