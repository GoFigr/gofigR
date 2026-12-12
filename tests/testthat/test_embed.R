# Unit tests for embed_html. No GoFigr credentials or network needed.

PNG_BYTES <- as.raw(c(0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 1, 2, 3, 4))
PNG_B64 <- base64enc::base64encode(PNG_BYTES)
WATERMARKED_B64 <- base64enc::base64encode(c(PNG_BYTES, as.raw(9)))
STATUS_URL <- "https://api.example/api/embed/v1/status/k1.abc.def"

fake_client <- function() {
  gf <- new.env()
  gf$base_url <- "https://api.example"
  gf
}

image_datum <- function(api_id, format, is_watermarked, data = NULL) {
  list(api_id = api_id, name = "figure", type = "image", data = data,
       metadata = list(format = format, is_watermarked = is_watermarked))
}

fake_revision <- function(data = NULL) {
  rev <- new.env()
  rev$api_id <- "7372fc16-ee27-4293-b6ba-5c15f7e5d3c2"
  rev$short_id <- "abcd12340"
  rev$client <- fake_client()
  rev$data <- default_if_null(data, list(
    image_datum("plain", "png", FALSE),
    image_datum("marked", "png", TRUE),
    image_datum("vector", "eps", TRUE),
    list(api_id = "code", name = "code", type = "code", metadata = list(language = "R"))))
  rev
}

# Stands in for the server: the review endpoint and the image payloads
mock_server <- function(review = list(status = "unchecked", reviewed_by = NULL, reviewed_at = NULL,
                                      status_url = STATUS_URL),
                        status_code = 200, env = parent.frame()) {
  calls <- new.env()
  calls$urls <- character()
  calls$data <- character()
  local_mocked_bindings(
    gofigr_GET = function(gf, url, expected_status_code = 200, ...) {
      calls$urls <- c(calls$urls, url)
      if(!(status_code %in% expected_status_code)) {
        stop(paste0("Request to ", url, " returned ", status_code))
      }
      list(status_code = status_code,
           content = charToRaw(jsonlite::toJSON(list(review = review, history = list()),
                                                auto_unbox = TRUE, null = "null")))
    },
    get_data = function(gf, api_id) {
      calls$data <- c(calls$data, api_id)
      list(data = if(api_id == "marked") WATERMARKED_B64 else PNG_B64)
    },
    .env = env)
  calls
}

test_that("the figure is embedded as a static image", {
  calls <- mock_server()
  html <- embed_html(fake_revision())

  expect_true(startsWith(html, "<figure class=\"gofigr-figure\""))
  # The watermarked image, in full: nothing has to be fetched to show the figure
  expect_match(html, paste0("src=\"data:image/png;base64,", WATERMARKED_B64, "\""), fixed = TRUE)
  expect_no_match(html, "<img[^>]+src=\"https?:")
  expect_equal(calls$data, "marked")
  expect_equal(calls$urls, "revision/7372fc16-ee27-4293-b6ba-5c15f7e5d3c2/review/")
})

test_that("the unwatermarked image can be chosen, and is the fallback", {
  mock_server()
  html <- embed_html(fake_revision(), watermarked = FALSE)
  expect_match(html, paste0("base64,", PNG_B64, "\""), fixed = TRUE)

  html <- embed_html(fake_revision(list(image_datum("plain", "png", FALSE))), watermarked = TRUE)
  expect_match(html, paste0("base64,", PNG_B64, "\""), fixed = TRUE)
})

test_that("image bytes already on the revision are not fetched again", {
  calls <- mock_server()
  html <- embed_html(fake_revision(list(image_datum("local", "png", TRUE, data = PNG_BYTES))))
  expect_match(html, paste0("base64,", PNG_B64, "\""), fixed = TRUE)
  expect_length(calls$data, 0)
})

test_that("the band carries the status as generated and the live link", {
  mock_server()
  html <- embed_html(fake_revision())

  expect_match(html, "data-gofigr-status=\"unchecked\"", fixed = TRUE)
  expect_match(html, "<strong data-gofigr-label style=\"font-weight:600\">Unchecked</strong>", fixed = TRUE)
  expect_match(html, "<span data-gofigr-detail[^>]*>as of [0-9]{1,2} [A-Z][a-z]{2} [0-9]{4}</span>")
  expect_match(html, paste0("data-gofigr-status-url=\"", STATUS_URL, "\""), fixed = TRUE)
  expect_match(html, "href=\"https://app.example/r/abcd12340\"", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("<script>", html, fixed = TRUE))), 1)
})

test_that("approved and revoked are labelled and coloured", {
  mock_server(review = list(status = "approved", status_url = STATUS_URL))
  html <- embed_html(fake_revision())
  expect_match(html, ">Approved</strong>", fixed = TRUE)
  expect_match(html, "background:#1a7f37", fixed = TRUE)

  mock_server(review = list(status = "revoked", status_url = STATUS_URL))
  html <- embed_html(fake_revision())
  expect_match(html, ">Approval revoked</strong>", fixed = TRUE)
  expect_match(html, "background:#cf222e", fixed = TRUE)
})

test_that("the script can be left out and placed once", {
  mock_server()
  html <- embed_html(fake_revision(), include_script = FALSE)
  expect_no_match(html, "<script", fixed = TRUE)
  expect_match(html, "data-gofigr-status-url", fixed = TRUE)
  expect_match(embed_script(), "data-gofigr-status-url", fixed = TRUE)
  expect_true(startsWith(embed_script(), "<script>"))
})

test_that("a server that issues no status link gets a static band", {
  mock_server(review = list(status = "approved", status_url = NULL))
  html <- embed_html(fake_revision())
  expect_match(html, ">Approved</strong>", fixed = TRUE)
  expect_no_match(html, "data-gofigr-status-url", fixed = TRUE)
  expect_no_match(html, "<script", fixed = TRUE)
})

test_that("a server without review status gets the figure and the link", {
  mock_server(status_code = 404)
  html <- embed_html(fake_revision())
  expect_match(html, "data:image/png;base64,", fixed = TRUE)
  expect_match(html, "View in GoFigr", fixed = TRUE)
  expect_no_match(html, "data-gofigr-status", fixed = TRUE)
  expect_no_match(html, "data-gofigr-label", fixed = TRUE)
  expect_no_match(html, "<script", fixed = TRUE)
  expect_null(get_review(fake_revision()))
})

test_that("an unknown status is not guessed at", {
  mock_server(review = list(status = "under_investigation", status_url = STATUS_URL))
  html <- embed_html(fake_revision())
  expect_no_match(html, "data-gofigr-label", fixed = TRUE)
  expect_no_match(html, "data-gofigr-status-url", fixed = TRUE)
  expect_match(html, "View in GoFigr", fixed = TRUE)
})

test_that("other server errors are raised", {
  mock_server(status_code = 403)
  expect_error(embed_html(fake_revision()), "returned 403")
})

test_that("text is escaped", {
  mock_server(review = list(status = "unchecked", status_url = "https://x/\"><script>alert(1)</script>"))
  html <- embed_html(fake_revision(), alt = "A \"quoted\" <alt> & more", include_script = FALSE)
  expect_match(html, "alt=\"A &quot;quoted&quot; &lt;alt&gt; &amp; more\"", fixed = TRUE)
  expect_no_match(html, "<script>alert(1)", fixed = TRUE)
})

test_that("unpublished revisions and revisions without images are refused", {
  mock_server()
  expect_error(embed_html(new.env()), "published")
  expect_error(embed_html(fake_revision(list(image_datum("vector", "eps", TRUE)))), "no image")
})

test_that("request helpers accept a vector of status codes", {
  handler <- gofigr_make_handler("GET", function(url, ...) list(status_code = 404, content = charToRaw("{}")))
  gf <- new.env()
  gf$url <- "https://api.example/api/v1.2/"
  gf$anonymous <- TRUE
  gf$verbose <- FALSE
  expect_equal(handler(gf, "x/", expected_status_code = c(200, 404))$status_code, 404)
  expect_error(handler(gf, "x/"), "returned 404")
  expect_error(handler(gf, "x/", expected_status_code = c(200, 201)), "returned 404")
})
