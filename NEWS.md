rcatfish 1.0.6
============

## Major changes
* `rcatfish_search()` and `rcatfish_references()` now use the California Academy of Sciences Eschmeyer's Catalog of Fishes (ECoF) Data API (<https://collections.calacademy.org/ecof/data/docs>) instead of parsing the search pages of the catalog's website. An API key is required: request one at <https://collections.calacademy.org/ecof/data/> and set it in the environment variable `ECOF_API_KEY` (or `options(rcatfish.api_key = )`). The address of the API can be changed with `ECOF_API_URL` (or `options(rcatfish.api_url = )`). See the vignette for the request limits of each access level.
* A missing key or an error returned by the API stops the function with the message from the API.
* `rcatfish_search()` matches the query against genus, species, family and subfamily names. Searches of the full text of the catalog's entries, including `phrase = TRUE`, are not available through the API; `phrase = TRUE` stops with an error.
* `rcatfish_search()`: the `Status` column holds the catalog status (`Valid`, `Synonym`, `Uncertain`, `Unknown`) instead of the text of the search page (`Valid as`, `Synonym of`, `Uncertain as`). `TypeSpecies` and `TypeBy` are character columns instead of list columns. Type and distribution columns hold the complete catalog fields.
* `rcatfish_references()` matches a keyword against titles and author names. The `Query` column holds the query as supplied, and author names are formatted as returned by the API.
* `sleep.time` defaults to 0 in `rcatfish_search()` and `rcatfish_references()`. The package waits when the API's limit of requests per minute is reached.

## Minor changes
* Attaching the package no longer requests the catalog's main page.
* `rcatfish_classification()`, `rcatfish_collections()`, `rcatfish_glossary()`, `rcatfish_journals()`, `rcatfish_species_by()`, `rcatfish_updates()`, and `rcatfish_version()` are unchanged and still read the catalog's web pages.

rcatfish 1.0.5
============

## Minor changes
* Fixed issues with unit tests.
* Updated documentation.
