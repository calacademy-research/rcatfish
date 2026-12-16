rcatfish 1.0.6
============

## Major changes
* All functions except `rcatfish_glossary()` now read the catalog through the California Academy of Sciences Eschmeyer's Catalog of Fishes (ECoF) Data API (<https://collections.calacademy.org/ecof/data/docs>) instead of parsing the pages of the catalog's website. An API key is required: request one at <https://collections.calacademy.org/ecof/data/> and set it in the environment variable `ECOF_API_KEY` (or `options(rcatfish.api_key = )`). The address of the API can be changed with `ECOF_API_URL` (or `options(rcatfish.api_url = )`). See the vignette for the request limits of each access level.
* A missing key or an error returned by the API stops the function with the message from the API. Functions no longer return `NULL` or `NA` after a message when a request fails.
* `sleep.time` defaults to 0. The package waits when the API's limit of requests per minute is reached.
* `rcatfish_search()`: `TypeSpecies` and `TypeBy` are character columns instead of list columns. Type columns hold the complete catalog fields. `RefPage` holds the complete page field.
* `rcatfish_references()`: the reference is the citation returned by the API, with single spaces between its parts.
* `rcatfish_collections()`: all columns are character columns instead of list columns. A query of more than one word requires `phrase = TRUE`.
* `rcatfish_journals()`: each row holds the name, full name and remarks of one journal. A query without results gives a warning.
* `rcatfish_species_by()`: classes are those of the catalog's classification.
* `rcatfish_version()` returns the date of the edition, e.g. `version of 15 Dec. 2026`, without the sentence that follows it on the catalog's page.

## Minor changes
* Attaching the package no longer requests the catalog's main page.
* `curl`, `magrittr`, `RCurl` and `tidyr` are no longer imported.

rcatfish 1.0.5
============

## Minor changes
* Fixed issues with unit tests.
* Updated documentation.
