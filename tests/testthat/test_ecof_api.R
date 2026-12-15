#Test the ECoF Data API key handling and error messages

fake_response <- function(status, detail, headers = list()) {
  structure(list(url = ecof_api_url(), status_code = status, headers = httr::insensitive(headers),
                 content = charToRaw(jsonlite::toJSON(list(detail = detail), auto_unbox = TRUE))),
            class = "response")
}

test_that("a missing API key stops with instructions for getting one",{
  old <- options(rcatfish.api_key = NULL)
  key <- Sys.getenv("ECOF_API_KEY")
  Sys.unsetenv("ECOF_API_KEY")
  on.exit({options(old); if (nzchar(key)) Sys.setenv(ECOF_API_KEY = key)})
  expect_error(rcatfish_references(query = 2541, type = "RefNo", verbose = FALSE), "ECOF_API_KEY")
  expect_error(rcatfish_search(query = "Salmo trutta", type = "Species", verbose = FALSE), "ECOF_API_KEY")
})

test_that("the API base URL and key can be set by option or environment variable",{
  old <- options(rcatfish.api_url = "http://localhost:1/", rcatfish.api_key = "ecof_option")
  on.exit(options(old))
  expect_equal(ecof_api_url(), "http://localhost:1")
  expect_equal(ecof_api_key(), "ecof_option")
})

test_that("HTTP errors stop with the message returned by the API",{
  expect_error(ecof_stop(fake_response(401L, "Unknown API key.")), "HTTP 401.*Unknown API key.*ECOF_API_KEY")
  expect_error(ecof_stop(fake_response(429L, "More than 60 requests in one minute.", list(`Retry-After` = "42"))),
               "HTTP 429.*More than 60 requests in one minute.*42 seconds")
  expect_error(ecof_stop(fake_response(404L, "No reference with that id.")), "HTTP 404.*No reference with that id")
})

test_that("an unknown API key is rejected",{
  skip_if(Sys.getenv("ECOF_API_KEY") == "", "ECOF_API_KEY is not set")
  old <- options(rcatfish.api_key = "ecof_not_a_key")
  on.exit(options(old))
  expect_error(rcatfish_references(query = 2541, type = "RefNo", verbose = FALSE), "HTTP 401")
})
