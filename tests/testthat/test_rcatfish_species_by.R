#Test that rcatfish_species_by returns proper information


test_that("Test that rcatfish_species_by returns proper information",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  species.hit <- rcatfish_species_by(c("Ceratodontiformes", "Coelacanthiformes", "Cichlidae", "Totals"), verbose = FALSE)
  expect_identical(names(species.hit), c("Ceratodontiformes", "Coelacanthiformes", "Cichlidae", "Totals"))
  expect_identical(colnames(species.hit$Cichlidae)[1:6], c("Class", "Order", "Family", "Subfamily", "Available.Genera", "Valid.Genera"))
  expect_match(colnames(species.hit$Cichlidae)[7], "^Genera.Last.Ten.Years")
  expect_identical(species.hit$Ceratodontiformes$Valid.Genera[1], 3)#Check the order is summed from its families
  expect_equal(species.hit$Coelacanthiformes$Valid.Species[1], 2)
  expect_identical(species.hit$Cichlidae$Subfamily, c(NA, "Etroplinae", "Ptychochrominae", "Pseudocrenilabrinae", "Cichlinae"))
  expect_true(is.integer(species.hit$Cichlidae$Available.Species))
  expect_identical(unlist(species.hit$Totals[1, 1:4], use.names = FALSE), rep("Totals", 4))
  expect_gt(species.hit$Totals$Valid.Species, 30000)
})
