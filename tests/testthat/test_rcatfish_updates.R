#Test that rcatfish_updates returns proper information


test_that("Test that rcatfish_updates returns proper definitions",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  updates.hit <- rcatfish_updates()
  expect_in(names(updates.hit), c("UpdateDate", "Changes", "AuthorshipChanges","AddedGenera", "AddedSpecies", "SpellingChanges"))#Check names are correct
  expect_match(updates.hit$UpdateDate, "^Updated on \\d{1,2} [a-zA-Z.]+[[:space:]]\\d{4}$")#Check it say update and has month and year
  expect_identical(colnames(updates.hit$Changes), c("Original.Taxon", "Was", "Previous.Taxon", "Previous.Author", "Now", "Current.Taxon", "Current.Author"))
  expect_identical(colnames(updates.hit$AddedGenera), c("Genus.Name", "Authors", "Year"))
  expect_identical(colnames(updates.hit$AddedSpecies), c("Species.Name", "Authors", "Year", "Region"))
  expect_true(is.numeric(updates.hit$AddedSpecies$Year))
  expect_identical(names(rcatfish_updates(changes = FALSE, author.changes = FALSE, spell.changes = FALSE, added.genera = FALSE)), c("UpdateDate", "AddedSpecies"))
  expect_error(rcatfish_updates(changes = "yes"), "logical")
})
