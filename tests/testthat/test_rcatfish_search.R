#Test that rcatfish_search returns proper information

species.columns <- c("Query", "NominalTaxa", "Author", "DescriptionRef", "RefPage", "DescriptionYear", "Status", "CurrentNomenclature", "CurrentAuthority", "Holotype", "Paratype", "Lectotype", "Paralectotype", "Neotype", "Syntype", "NoTypes", "TypeLocality", "Family", "Subfamily", "Distribution", "Fresh", "Brackish", "Marine", "IUCNYear", "IUCNStatus", "NomenclatureNotes", "Infrasubspecific", "Miscellaneous", "ResultCode")
genus.columns <- c("Query", "NominalTaxa", "Author", "DescriptionRef", "DescriptionYear", "Status", "CurrentNomenclature", "CurrentAuthority", "TypeSpecies", "Gender", "TypeBy", "Family", "Subfamily", "Notes", "NomenclatureNotes", "AsSubgenus", "ResultCode")
history.columns <- c("Query", "NominalTaxa", "Status", "RecognizedNomenclature", "Authority", "RefNo", "Notes", "ResultCode")

test_that("rcatfish_search returns proper information",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  query.hit <- rcatfish_search("Abactochromis", "Species", taxon.history = TRUE, verbose = FALSE)
  expect_identical(colnames(query.hit$TaxonSummary), species.columns)
  expect_identical(colnames(query.hit$TaxonHistory), history.columns)
  expect_identical(query.hit$TaxonSummary$NominalTaxa, "Melanochromis labrosus")
  expect_identical(as.numeric(query.hit$TaxonSummary$DescriptionYear), 1935)
  expect_identical(query.hit$TaxonSummary$CurrentNomenclature, "Abactochromis labrosus")
  expect_identical(query.hit$TaxonSummary$Holotype, "BMNH 1935.6.14.321")
  expect_identical(query.hit$TaxonSummary$TypeLocality, "Deep Bay, Lake Malawi [Lake Nyasa], southeastern Africa")
  expect_identical(query.hit$TaxonSummary$Fresh, 1)
  expect_identical(query.hit$TaxonHistory$Authority[1], "Trewavas [E.] 1935")
  expect_identical(query.hit$TaxonHistory$RefNo[1], "4451")
  expect_identical(query.hit$TaxonHistory$Status, c("Nominal Species", rep("Valid as", 5), "Current"))
  expect_identical(query.hit$TaxonHistory$RefNo[2:6], c("20944", "30309", "31027", "31871", "34521"))
})

test_that("rcatfish_search finds a species by its binomial and reads the IUCN status",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  query.hit <- rcatfish_search("Abactochromis labrosus", "Species", verbose = FALSE)
  expect_identical(query.hit$ResultCode, "1_1")
  expect_identical(query.hit$DescriptionRef, "4451")
  query.hit <- rcatfish_search("Rhincodontidae", "Species", verbose = FALSE)
  expect_identical(nrow(query.hit), 5L)
  typus <- query.hit[query.hit$NominalTaxa == "Rhincodon typus",]
  expect_identical(typus$Status, "Valid")
  expect_identical(typus$IUCNYear, "2021")
  expect_identical(typus$IUCNStatus, "Endangered")
  expect_false(grepl("IUCN", typus$Distribution))
  expect_identical(c(typus$Fresh, typus$Brackish, typus$Marine), c(NA, NA, 1))
})

test_that("rcatfish_search returns genera",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  query.hit <- rcatfish_search(c("Astatheros", "Gasteropelecidae"), "Genus", taxon.history = TRUE, verbose = FALSE)
  expect_identical(colnames(query.hit$TaxonSummary), genus.columns)
  expect_identical(colnames(query.hit$TaxonHistory), history.columns)
  expect_identical(query.hit$TaxonSummary$Query, c("Astatheros", rep("Gasteropelecidae", 5)))
  expect_identical(query.hit$TaxonSummary$ResultCode[1:2], c("1_1", "2_1"))
  expect_identical(query.hit$TaxonSummary$Family[2], "Gasteropelecidae")
  expect_true(all(query.hit$TaxonSummary$Gender %in% c("Masc.", "Fem.", "Neut.")))
  expect_identical(query.hit$TaxonHistory$Status[1], "Nominal Species")
})

test_that("rcatfish_search excludes unavailable names unless asked",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  available <- rcatfish_search("Alopiidae", "Genus", verbose = FALSE)
  all.names <- rcatfish_search("Alopiidae", "Genus", unavailable = TRUE, verbose = FALSE)
  expect_identical(nrow(available), 4L)
  expect_identical(nrow(all.names), 5L)
})

test_that("rcatfish_search warns when nothing is found and refuses phrase searches",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  expect_warning(no.hit <- rcatfish_search("Nosuchgenus", "Genus", verbose = FALSE), "No results found")
  expect_identical(colnames(no.hit), genus.columns)
  expect_error(rcatfish_search("valid as Abactochromis", "Species", phrase = TRUE), "Phrase searches are not supported")
})
