source("scripts/credential_retrieval.R")

# S3 configuration
S3_BUCKET <- "woffl"
S3_REGION <- "us-east-2"

# Reuse authenticated aws.s3 requests within a callback, without setting environment variables.
# The callback receives a request function accepting s3HTTP arguments such as verb and path.
with_s3 <- function(fun) {
  needed <- c("aws.s3", "httr", "processx")
  missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("Missing existing packages: ", paste(missing, collapse = ", "))

  access_key <- trimws(read_secret("woffl/aws_access_key_id", "woffl"))
  secret_key <- trimws(read_secret("woffl/aws_secret_access_key", "woffl"))
  if (!nzchar(access_key) || !nzchar(secret_key)) {
    stop("s3_credentials_missing", call. = FALSE)
  }

  request <- function(verb = "GET", path = "", ...) {
    # Keep the response unparsed so SDK error diagnostics cannot print signed request details.
    response <- tryCatch(
      aws.s3::s3HTTP(
        verb = verb, bucket = S3_BUCKET, path = path,
        region = S3_REGION, key = access_key, secret = secret_key,
        session_token = "", use_https = TRUE, parse_response = FALSE,
        verbose = FALSE, show_progress = FALSE, ...
      ),
      error = function(e) stop("s3_request_failed", call. = FALSE)
    )
    if (inherits(response, "response") &&
        (httr::status_code(response) < 200L || httr::status_code(response) >= 300L)) {
      stop("s3_request_failed", call. = FALSE)
    }
    response
  }

  fun(request)
}

# Return object bytes and Content-Type in memory; optionally reuse a with_s3 request function.
read_s3_object <- function(object_key, request = NULL) {
  if (!is.character(object_key) || length(object_key) != 1L ||
      is.na(object_key) || !nzchar(object_key)) {
    stop("invalid_s3_object_key", call. = FALSE)
  }
  if (is.null(request)) {
    return(with_s3(function(request) read_s3_object(object_key, request)))
  }

  response <- request(
    verb = "GET",
    path = paste0("/", object_key),
    config = httr::timeout(15)
  )
  list(
    body = httr::content(response, as = "raw"),
    content_type = httr::headers(response)[["content-type"]]
  )
}
