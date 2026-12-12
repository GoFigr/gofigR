EMBED_IMAGE_MIME_TYPES <- list(png = "image/png",
                               jpeg = "image/jpeg",
                               jpg = "image/jpeg",
                               svg = "image/svg+xml",
                               gif = "image/gif",
                               webp = "image/webp")

REVIEW_STATUS_LABELS <- list(unchecked = "Unchecked",
                             approved = "Approved",
                             revoked = "Approval revoked")

REVIEW_STATUS_COLORS <- list(unchecked = "#8c959f",
                             approved = "#1a7f37",
                             revoked = "#cf222e")

EMBED_FIGURE_STYLE <- paste0("display:inline-block;margin:1em 0;max-width:100%;border:1px solid #d0d7de;",
                             "border-radius:6px;overflow:hidden;background:#ffffff")
EMBED_IMAGE_STYLE <- "display:block;max-width:100%;height:auto"
EMBED_BAND_STYLE <- paste0("display:flex;align-items:center;gap:8px;padding:6px 10px;",
                           "border-top:1px solid #d0d7de;background:#f6f8fa;color:#24292f;",
                           "font:12px/1.4 -apple-system,BlinkMacSystemFont,'Segoe UI',Helvetica,Arial,sans-serif")
EMBED_LINK_STYLE <- "margin-left:auto;color:#0969da;text-decoration:none;white-space:nowrap"

escape_html <- function(text) {
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  text <- gsub(">", "&gt;", text, fixed = TRUE)
  text <- gsub("\"", "&quot;", text, fixed = TRUE)
  gsub("'", "&#x27;", text, fixed = TRUE)
}

#' Returns the script element that keeps the review status of embedded
#' figures current. A page needs it once, however many figures it embeds;
#' including it again is harmless.
#'
#' @return HTML, a string
#' @export
#'
#' @examples
#' script <- embed_script()
embed_script <- function() {
  path <- system.file("embed", "embed_status.js", package = "gofigR")
  paste0("<script>\n", paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
         "\n</script>")
}

# The client to use for a revision: the one given, the one the revision was
# published with, or the session's.
embed_client <- function(rev, gf) {
  if(!is.null(gf)) {
    return(gf)
  }
  default_if_null(rev$client, get_client())
}

#' Reads the review status of a revision.
#'
#' @param rev a published revision, e.g. as returned by \code{\link{publish}}
#' @param gf GoFigr client. Defaults to the client the revision was published
#'  with, then to the one set up by \code{\link{enable}}.
#'
#' @return named list with \code{status} ("unchecked", "approved" or
#'  "revoked"), \code{reviewed_by}, \code{reviewed_at} and \code{status_url},
#'  or NULL if the server does not support review status
#' @export
get_review <- function(rev, gf = NULL) {
  gf <- embed_client(rev, gf)
  res <- gofigr_GET(gf, paste0("revision/", rev$api_id, "/review/"),
                    expected_status_code = c(200, 404))
  if(res$status_code == 404) {
    return(NULL)  # a server from before review status existed
  }
  jsonlite::fromJSON(rawToChar(res$content), simplifyVector = FALSE)$review
}

# Picks the image to embed: the wanted watermark state first, in order of
# format preference.
find_embed_image <- function(rev, watermarked) {
  images <- Filter(function(datum) {
    identical(datum$type, DATA_TYPES$image) &&
      !is.null(datum$metadata$format) &&
      tolower(datum$metadata$format) %in% names(EMBED_IMAGE_MIME_TYPES)
  }, as.list(rev$data))

  for(wanted in c(watermarked, !watermarked)) {
    for(fmt in names(EMBED_IMAGE_MIME_TYPES)) {
      for(img in images) {
        if(isTRUE(img$metadata$is_watermarked) == wanted && tolower(img$metadata$format) == fmt) {
          return(img)
        }
      }
    }
  }
  NULL
}

# Base64 text of an image data object, fetching it if the revision only
# carries its description.
embed_image_base64 <- function(gf, img) {
  contents <- img$data
  if(is.null(contents) || length(contents) == 0) {
    contents <- get_data(gf, img$api_id)$data
  }
  if(is.raw(contents)) {
    contents <- base64enc::base64encode(contents)
  }
  contents
}

embed_band_html <- function(rev, review, as_of) {
  link <- paste0("<a href=\"", escape_html(get_revision_url(rev)), "\" target=\"_blank\" rel=\"noopener\" ",
                 "style=\"", EMBED_LINK_STYLE, "\">View in GoFigr</a>")
  if(is.null(review) || is.null(REVIEW_STATUS_LABELS[[review$status]])) {
    return(paste0("<figcaption style=\"", EMBED_BAND_STYLE, "\">", link, "</figcaption>"))
  }

  # The date as the report's author saw it (local time); the exact moment is
  # in data-gofigr-as-of.
  day <- sub("^0", "", format(as_of, "%d %b %Y"))
  paste0("<figcaption style=\"", EMBED_BAND_STYLE, "\">",
         "<span data-gofigr-dot style=\"flex:none;width:8px;height:8px;border-radius:50%;background:",
         REVIEW_STATUS_COLORS[[review$status]], "\"></span>",
         "<strong data-gofigr-label style=\"font-weight:600\">", REVIEW_STATUS_LABELS[[review$status]], "</strong>",
         "<span data-gofigr-detail style=\"color:#57606a\">as of ", day, "</span>",
         link,
         "</figcaption>")
}

#' Returns HTML which embeds a published figure revision in a report, with
#' its review status.
#'
#' The figure goes into the page as a static image, so it shows without a
#' network connection and without JavaScript. Under it sits a band with the
#' review status as of the moment the HTML was generated (Unchecked, Approved
#' or Approval revoked) and a link to the revision in GoFigr. A small script,
#' also embedded, asks GoFigr for the current status and updates the band. If
#' that request fails the band stays as generated, except that an approval is
#' marked "not verified live", because an approval is the one status that can
#' be withdrawn.
#'
#' The result is self-contained: place it anywhere in the body of an HTML
#' page. In R Markdown or Quarto, output it from a chunk with
#' \code{results = "asis"} using \code{cat()}.
#'
#' @param rev a published revision, e.g. as returned by \code{\link{publish}}
#' @param gf GoFigr client. Defaults to the client the revision was published
#'  with, then to the one set up by \code{\link{enable}}.
#' @param alt alternative text for the image. Defaults to "Figure".
#' @param watermarked whether to embed the watermarked image if the revision has one
#' @param include_script whether to include the script which refreshes the
#'  status. A page needs it only once: pass FALSE here and place
#'  \code{\link{embed_script}} yourself to avoid repeating it for every figure.
#'
#' @return HTML, a string
#' @export
embed_html <- function(rev, gf = NULL, alt = "Figure", watermarked = TRUE,
                       include_script = TRUE) {
  if(is.null(rev) || is.null(rev$api_id)) {
    stop("Only a published revision can be embedded. Publish the figure first.")
  }
  gf <- embed_client(rev, gf)

  img <- find_embed_image(rev, watermarked)
  if(is.null(img)) {
    stop(paste0("Revision ", rev$api_id, " has no image that can be embedded (supported formats: ",
                paste(names(EMBED_IMAGE_MIME_TYPES), collapse = ", "), ")."))
  }

  review <- get_review(rev, gf)
  has_status <- !is.null(review) && !is.null(REVIEW_STATUS_LABELS[[review$status]])
  status_url <- if(has_status) review$status_url else NULL
  as_of <- Sys.time()

  attributes <- "class=\"gofigr-figure\""
  if(has_status) {
    attributes <- c(attributes,
                    paste0("data-gofigr-status=\"", review$status, "\""),
                    paste0("data-gofigr-as-of=\"", format(as_of, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), "\""))
    if(!is.null(status_url)) {
      attributes <- c(attributes, paste0("data-gofigr-status-url=\"", escape_html(status_url), "\""))
    }
  }
  attributes <- c(attributes, paste0("style=\"", EMBED_FIGURE_STYLE, "\""))

  mime_type <- EMBED_IMAGE_MIME_TYPES[[tolower(img$metadata$format)]]
  parts <- c(paste0("<figure ", paste(attributes, collapse = " "), ">"),
             paste0("<img src=\"data:", mime_type, ";base64,", embed_image_base64(gf, img), "\" ",
                    "alt=\"", escape_html(alt), "\" style=\"", EMBED_IMAGE_STYLE, "\">"),
             embed_band_html(rev, review, as_of),
             "</figure>")
  if(include_script && !is.null(status_url)) {
    parts <- c(parts, embed_script())
  }
  paste(parts, collapse = "\n")
}
