#Test that rcatfish_collections returns proper collection information.


test_that("Test that rcatfish_collections returns proper collection information",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  GetCollection <- rcatfish_collections(query = NULL, abbreviation = "UMMZ", country = NULL, verbose = FALSE)
  expect_identical(colnames(GetCollection), c("Code","Name","Country","OtherAbbr","OldName","NewName","WebPage","CollectionDB","TypesDB","Remarks","Publications"))
  expect_equal(unlist(GetCollection$Name), "University of Michigan Museum of Zoology, Ann Arbor, Michigan, U.S.A.")
  expect_equal(unlist(GetCollection$Country), "U.S.A.")
  expect_equal(GetCollection$WebPage, "http://www.ummz.lsa.umich.edu/fishes/index.html")
  GetCollection <- rcatfish_collections(query = "Museum of Zoology", country = "U.S.A.", phrase = TRUE, verbose = FALSE)
  expect_true("UMMZ" %in% GetCollection$Code)
  expect_true(all(GetCollection$Country == "U.S.A."))
  expect_identical(rcatfish_collections(abbreviation = "AL", verbose = FALSE)$Publications, "23752")
  expect_true("UMMZ" %in% rcatfish_collections(query = "Zoology Michigan", verbose = FALSE)$Code)#Words are searched separately unless phrase = TRUE
  expect_false("UMMZ" %in% rcatfish_collections(query = "Zoology Michigan", phrase = TRUE, verbose = FALSE)$Code)
})
