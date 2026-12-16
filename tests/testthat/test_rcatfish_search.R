#Test that rcatfish_search returns proper information

species.columns <- c("Query", "NominalTaxa", "Author", "DescriptionRef", "RefPage", "DescriptionYear", "Status", "CurrentNomenclature", "CurrentAuthority", "Holotype", "Paratype", "Lectotype", "Paralectotype", "Neotype", "Syntype", "NoTypes", "TypeLocality", "Family", "Subfamily", "Distribution", "Fresh", "Brackish", "Marine", "IUCNYear", "IUCNStatus", "NomenclatureNotes", "Infrasubspecific", "Miscellaneous", "ResultCode")
genus.columns <- c("Query", "NominalTaxa", "Author", "DescriptionRef", "DescriptionYear", "Status", "CurrentNomenclature", "CurrentAuthority", "TypeSpecies", "Gender", "TypeBy", "Family", "Subfamily", "Notes", "NomenclatureNotes", "AsSubgenus", "ResultCode")
history.columns <- c("Query", "NominalTaxa", "Status", "RecognizedNomenclature", "Authority", "RefNo", "Notes", "ResultCode")

test_that("rcatfish_search returns proper information",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  query.hit <- rcatfish_search("valid as Abactochromis", "Species", taxon.history = TRUE, phrase = TRUE, verbose = FALSE)
  expect_identical(colnames(query.hit$TaxonSummary), species.columns)
  expect_identical(colnames(query.hit$TaxonHistory), history.columns)
  expect_identical(query.hit$TaxonSummary$NominalTaxa, "Melanochromis labrosus")
  expect_identical(as.numeric(query.hit$TaxonSummary$DescriptionYear), 1935)
  expect_identical(query.hit$TaxonSummary$Status, "Valid as")
  expect_identical(query.hit$TaxonSummary$CurrentNomenclature, "Abactochromis labrosus")
  expect_identical(query.hit$TaxonSummary$Holotype, "BMNH 1935.6.14.321")
  expect_identical(query.hit$TaxonSummary$TypeLocality, "Deep Bay, Lake Malawi [Lake Nyasa], southeastern Africa")
  expect_identical(query.hit$TaxonSummary$Fresh, 1)
  expect_identical(query.hit$TaxonHistory$Authority[1], "Trewavas [E.] 1935")
  expect_identical(query.hit$TaxonHistory$RefNo[1], "4451")
  expect_identical(query.hit$TaxonHistory$Status, c("Nominal Species", rep("Valid as", 5), "Current"))
  expect_identical(query.hit$TaxonHistory$RefNo[2:6], c("20944", "30309", "31027", "31871", "34521"))
})

test_that("rcatfish_search searches the text of the entries as the catalog's search page does",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  query.hit <- rcatfish_search("Salmo trutta", "Species", verbose = FALSE)
  expect_identical(nrow(query.hit), 81L)
  expect_identical(query.hit$ResultCode[c(1, 81)], c("1_1", "1_81"))
  trutta <- query.hit[query.hit$NominalTaxa == "Salmo trutta",]
  expect_identical(trutta$Status, "Valid as")
  expect_identical(trutta$IUCNYear, "2024")
  expect_identical(trutta$IUCNStatus, "Least Concern")
  expect_false(grepl("IUCN", trutta$Distribution))
  expect_match(trutta$Distribution, "Introduced widely elsewhere")
  expect_identical(c(trutta$Fresh, trutta$Brackish, trutta$Marine), c(1, 1, 1))
  expect_true("var." %in% query.hit$Infrasubspecific)
  expect_identical(nrow(rcatfish_search("Mugil abu", "Species", phrase = TRUE, verbose = FALSE)), 2L)
})

test_that("rcatfish_search returns genera",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  query.hit <- rcatfish_search(c("Astatheros", "Sebastes"), "Genus", taxon.history = TRUE, verbose = FALSE)
  expect_identical(colnames(query.hit$TaxonSummary), genus.columns)
  expect_identical(colnames(query.hit$TaxonHistory), history.columns)
  expect_identical(sum(query.hit$TaxonSummary$Query == "Sebastes"), 32L)
  expect_identical(query.hit$TaxonSummary$ResultCode[1], "1_1")
  sebastes <- query.hit$TaxonSummary[query.hit$TaxonSummary$NominalTaxa == "Sebastes",]
  expect_identical(sebastes$Status, "Valid as")
  expect_identical(sebastes$Gender, "Masc.")
  expect_identical(sebastes$Family, "Scorpaenidae")
  expect_true("subgenus of Sebastodes" %in% query.hit$TaxonSummary$AsSubgenus)
  expect_identical(query.hit$TaxonHistory$Status[1], "Nominal Species")
})

test_that("rcatfish_search excludes unavailable names unless asked",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  available <- rcatfish_search("Alopiidae", "Genus", verbose = FALSE)
  all.names <- rcatfish_search("Alopiidae", "Genus", unavailable = TRUE, verbose = FALSE)
  expect_identical(nrow(available), 4L)
  expect_identical(nrow(all.names), 5L)
})

test_that("rcatfish_search warns when nothing is found",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  expect_warning(no.hit <- rcatfish_search("Nosuchgenus", "Genus", verbose = FALSE), "No results found")
  expect_identical(colnames(no.hit), genus.columns)
})
