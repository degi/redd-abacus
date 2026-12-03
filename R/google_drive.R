google_drive_enabled <- function() {
  identical(tolower(Sys.getenv("REDD_ABACUS_GOOGLE_DRIVE_ENABLED")), "true")
}

google_drive_client_config <- function() {
  c(
    client_id = Sys.getenv("REDD_ABACUS_GOOGLE_CLIENT_ID"),
    api_key = Sys.getenv("REDD_ABACUS_GOOGLE_API_KEY"),
    app_id = Sys.getenv("REDD_ABACUS_GOOGLE_APP_ID")
  )
}

google_drive_download <- function(access_token, file_id, destination) {
  if (!nzchar(access_token) || !nzchar(file_id)) {
    stop("Google Drive authorization or file selection is missing.", call. = FALSE)
  }

  response <- httr::GET(
    paste0(
      "https://www.googleapis.com/drive/v3/files/",
      utils::URLencode(file_id, reserved = TRUE),
      "?alt=media"
    ),
    httr::add_headers(Authorization = paste("Bearer", access_token)),
    httr::write_disk(destination, overwrite = TRUE)
  )
  httr::stop_for_status(response, task = "download the project archive from Google Drive")

  if (!file.exists(destination) || file.size(destination) == 0) {
    stop("Google Drive returned an empty project archive.", call. = FALSE)
  }

  invisible(destination)
}

google_drive_upload <- function(access_token, archive, name,
                                file_id = NULL, folder_id = NULL) {
  if (!nzchar(access_token) || !file.exists(archive) || file.size(archive) == 0) {
    stop("Google Drive authorization or project archive is missing.", call. = FALSE)
  }
  if (is.null(file_id) && is.null(folder_id)) {
    stop("Choose a Google Drive folder or project archive first.", call. = FALSE)
  }

  metadata <- list(name = name)
  if (!is.null(folder_id)) metadata$parents <- list(folder_id)
  metadata_path <- tempfile(fileext = ".json")
  on.exit(unlink(metadata_path), add = TRUE)
  writeLines(
    as.character(jsonlite::toJSON(metadata, auto_unbox = TRUE)),
    metadata_path,
    useBytes = TRUE
  )

  if (!is.null(file_id)) {
    url <- paste0(
      "https://www.googleapis.com/upload/drive/v3/files/",
      utils::URLencode(file_id, reserved = TRUE)
    )
    request <- httr::PATCH
  } else {
    url <- "https://www.googleapis.com/upload/drive/v3/files"
    request <- httr::POST
  }

  response <- request(
    url,
    query = list(uploadType = "multipart", fields = "id,name"),
    httr::add_headers(Authorization = paste("Bearer", access_token)),
    body = list(
      metadata = httr::upload_file(metadata_path, type = "application/json"),
      media = httr::upload_file(archive, type = "application/zip")
    ),
    encode = "multipart"
  )
  httr::stop_for_status(response, task = "save the project archive to Google Drive")

  result <- httr::content(response, as = "parsed", type = "application/json")
  if (is.null(result$id) || !nzchar(result$id)) {
    stop("Google Drive did not confirm the project archive upload.", call. = FALSE)
  }
  result
}
