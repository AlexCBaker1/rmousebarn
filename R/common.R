library("httr2")
library("jsonlite")
library(lubridate)

default_base_url <- "https://ieu-clom.bioc.uzh.ch/api"

#' Call a URL on the mousebarn API and return the result as a dataframe
#'
#' @description
#' Calls the mousebarn API given in the URL (with optional prefix if you
#' do not want the default).  If the HTTP status is not 200, return
#' the status code followed by the error message as a string (returned
#' in the error_description field of the JSON).  Otherwise return the result
#' converted to a dataframe.
#'
#' @param apikey the user's API key to access the mousebarn API
#' @param url the url to call, relative to the base url, starting with a /
#' @param base_url the base url, defaults to the mousebarn server.
#' @returns a dataframe
#'
#' @import httpuv httr2 jsonlite lubridate scriptloc wrapr
#'
apicall_as_df <- function(apikey, url, base_url = default_base_url) {
  if (substr(base_url, nchar(base_url), nchar(base_url)) == "/") {
    base_url <- substr(base_url, 1, nchar(base_url) - 1)
  }
  req_url = paste(base_url, url, sep = "")
  s <- make_req(req_url, apikey)
  as.data.frame(fromJSON(s))
}


#' Uses httr2 to make a request, returning result as a string
#'
#' @description
#' If the request is successful, a string is returned.  Otherwise
#' an exception is raised with the text as the error code followed by an 
#' error message
#'
#' @param req_url The url to call, relative to the base url, starting with a /
#' @param apikey The user's API key to access the mousebarn API
#' @returns A string
#'
make_req <- function(req_url, apikey) {
  req <- request(req_url)
  resp <- req |>
    req_headers(
      Authorization = paste("ApiKey", apikey),
      `Accept-Encoding` = "gzip, deflate"
    ) |>
    req_error(is_error = \(resp) FALSE) |>
    req_perform()
  error <- "Unknown error"
  if (resp |> resp_status() != 200) {
    json <- tryCatch({
      j <- fromJSON(resp_body_text(resp))
      # Some server errors are double-encoded (a JSON string containing JSON)
      if (is.character(j) && length(j) == 1) j <- fromJSON(j)
      j
    }, error = \(e) NULL)
    if (is.list(json) && exists("error_description", where = json)) {
      error <- json$error_description
    } else if (resp |> resp_status() == 401) {
      error <- "Access Denied"
    }
    stop(paste(resp |> resp_status()), " ", error)
  }
  resp_body_text(resp)
}

#' Returns an httr2 response body as a string, decompressing it if gzipped
#'
#' @description
#' Responses sent with a Content-Encoding: gzip header are already
#' decompressed by curl.  This also handles bodies that are themselves gzip
#' data (e.g. Content-Type application/gzip with no Content-Encoding),
#' detected by the gzip magic bytes 1f 8b.
#' 
#' 
#'
#' @param resp An httr2 response
#' @returns A UTF-8 string
#'
resp_body_text <- function(resp) {
  body <- resp_body_raw(resp)
  if (length(body) >= 2 && body[1] == as.raw(0x1f) && body[2] == as.raw(0x8b)) {
    body <- memDecompress(body, type = "gzip")
  }
  s <- rawToChar(body)
  Encoding(s) <- "UTF-8"
  s
}

#' Make a URL-safe string from common API arguments
#'
#' @description
#' Checks the input for a transponder or box argument or both and returns
#' a string that can be appended to the URL with these, properly encoded.
#' If the length of the string this returns is greater than 0, you will
#' first want to append a ? to the URL
#' 
#' @importFrom utils URLencode
#'
#' @param transponder A transponder (eg 00-08-2e-a3-ac) or a vector 
#'                    of transponders.  Default NA
#' @param box A box (eg 40) or a vector of boxes.  Default NA
#' @param unique Whether to return unique rows (not applicable to all
#'               endpoints).  TRUE, FALSE or NA
#' @param date_range_on for some endpoints, this can be passed as entry or exit.
#' @param transponder_list_for for meetings, either NA, both or either.
#' @param skip if given, skip this number of rows from the start.  Can be
#'             used together with take
#' @param take if given, only return this number of rows.  Can eb used 
#'             together with skip.
#' @param order_by What to sort results by. either event_time,box or
#'                 event_time. Default event_time
#' @param filter_partners boolean for mouseactivity. If TRUE, also filter 
#'                        partner mice.
#' @param ... arguments after this one are optional
#' @returns a string
#'
make_common_args <- function(
  ...,
  transponder = NA,
  box = NA,
  unique = NA,
  date_range_on = NA,
  order_by = NA,
  skip = NA,
  take = NA,
  transponder_list_for = NA,
  filter_partners = NA) {

  wrapr::stop_if_dot_args(substitute(list(...)), "make_common_args")

  args <- vector()
  if (!all(is.na(order_by))) {
    order_by_str <-
      URLencode(
                paste(order_by, collapse = ","),
                reserved = TRUE)
    args[length(args)+1] <- paste("order_by", order_by_str, sep="=")
  }
  if (!all(is.na(skip))) {
    skip_str <-
      URLencode(
                as.character(skip),
                reserved = TRUE)
    args[length(args)+1] <- paste("skip", skip_str, sep="=")
  }
  if (!all(is.na(take))) {
    take_str <-
      URLencode(
                as.character(take),
                reserved = TRUE)
    args[length(args)+1] <- paste("take", take_str, sep="=")
  }
  if (!all(is.na(transponder))) {
    transponders_str <-
      URLencode(
                paste(transponder, collapse = ","),
                reserved = TRUE)
    args[length(args)+1] <- paste("transponder", transponders_str, sep="=")
  }
  if (!all(is.na(box))) {
    boxes_str <-
      URLencode(
                paste(box, collapse = ","),
                reserved = TRUE)
    args[length(args)+1] <- paste("box", boxes_str, sep = "=")
  }
  if (!is.na(unique)) {
    if (unique == TRUE) {
      args[length(args)+1] <- "unique=t"
    } else {
      args[length(args)+1] <- "unique=f"
    }
  }
  if (!is.na(filter_partners)) {
    if (filter_partners == TRUE) {
      args[length(args)+1] <- "filter_partners=t"
    } else {
      args[length(args)+1] <- "filter_partners=f"
    }
  }
  if (!is.na(date_range_on)) {
    if (date_range_on == "entry") {
      args[length(args)+1] <- "date_range_on=entry"
    } else if (date_range_on == "exit") {
      args[length(args)+1] <- "date_range_on=exit"
    } else {
      stop("500 Invalid date_range_on Should be NA, \"entry\" or \"exit\"")
    }
  }
  if (!is.na(transponder_list_for) && !all(is.na(transponder))) {
    if (transponder_list_for == "either") {
      args[length(args)+1] <- "transponder_list_for=either"
    } else if (transponder_list_for == "either") {
      args[length(args)+1] <- "transponder_list_for=both"
    } else {
      stop("500 Invalid transponder_list_for. Should be NA, \"either\" or \"both\"")
    }
  }
  paste(args, collapse="&")
}

#' For each of the column names passed, replace a POSIX string representation
#' of datetimes with a POSIXct object
#'
#' @description
#' Dates are expected to be in the format YYYY-MM-DDTHH:MM:SS.mmmmmm.  
#' We divide the microseconds by 1000 to get milliseconds (the mousebarn
#' data is only accurate to milliseconds anyway).
#'
#' @param df The data frame to edit.  It will be returned as a new data frame
#' @param date_column_names Vecvtor of column names to parse
#' @returns The same data frame but with the columns parsed.
#'
parse_date_columns <- function(df, date_column_names) {
  for (field in date_column_names) {
    r <- lapply(df[field], str_to_date)
    df[[field]] <- r[[field]]
  }
  df
}

#' Converts a string date into a POSIXct date
#'
#' @description
#' Dates are expected to be in the format YYYY-MM-DDTHH:MM:SS.mmmmmm.
#' A timezone of Europe/Zurich is assumed.
#'
#' @param date_str The data as a string in the above format.
#' @returns A POSIXct date
#'
str_to_date <- function(date_str) {
  time <- as.POSIXct(date_str, format = "%Y-%m-%dT%H:%M:%S", tz = "Europe/Zurich")
  millis <- as.integer(substr(date_str, 21, 27))/1000
  time+milliseconds(millis)
}

#' Stream a json-lines response from the mousebarn API into a dataframe
#'
#' @description
#' Calls the mousebarn API given in the URL and reads the response body as
#' json-lines (one JSON object per line), without first buffering the whole
#' body in memory as a single string.  Lines are read and parsed in batches
#' of `batch_size`, and the batches are combined into one dataframe at the
#' end.  Rows that are missing fields get NA for those columns.
#'
#' If the HTTP status is not 200, an error is raised with the status code
#' followed by the error message (the error_description field of the JSON),
#' as in [make_req].
#'
#' @param apikey The user's API key to access the mousebarn API
#' @param url The url to call, relative to the base url, starting with a /
#' @param base_url The base url, defaults to the mousebarn server.
#' @param batch_size Number of lines to read and parse at a time.
#' @param progress If TRUE, print a running count of rows read.
#' @returns A dataframe with one row per json line
#' @export
#'
apicall_jsonl_as_df <- function(
  apikey,
  url,
  base_url = default_base_url,
  batch_size = 10000,
  progress = FALSE) {
  if (substr(base_url, nchar(base_url), nchar(base_url)) == "/") {
    base_url <- substr(base_url, 1, nchar(base_url) - 1)
  }
  req_url <- paste(base_url, url, sep = "")

  resp <- request(req_url) |>
    req_headers(Authorization = paste("ApiKey", apikey)) |>
    req_error(is_error = \(resp) FALSE) |>
    req_perform_connection()
  on.exit(close(resp), add = TRUE)

  status <- resp_status(resp)
  if (status != 200) {
    if (status == 404) {
      error <- paste0("URL ", req_url, " not found")
    } else {
      error <- "Unknown error"
    }
    json <- tryCatch({
      j <- fromJSON(resp_body_text(resp))
      # Some server errors are double-encoded (a JSON string containing JSON)
      if (is.character(j) && length(j) == 1) j <- fromJSON(j)
      j
    }, error = \(e) NULL)
    if (is.list(json) && exists("error_description", where = json)) {
      error <- json$error_description
    } else if (status == 401) {
      error <- "Access Denied"
    }
    stop(paste(status, error))
  }

  # A non-API path (e.g. base_url missing "/api") is served by the web
  # frontend, which returns an HTML page with status 200.
  content_type <- resp_content_type(resp)
  if (!is.na(content_type) && grepl("html", content_type, fixed = TRUE)) {
    if (status == 404) {
      error <- paste0("URL ", req_url, " not found")
    } else {
      error <- "Unknown error at the server."
    }
    stop(status, error)
  }

  batches <- list()
  n_rows <- 0
  while (!resp_stream_is_complete(resp)) {
    lines <- resp_stream_lines(resp, lines = batch_size)
    lines <- lines[nzchar(trimws(lines))]
    if (length(lines) == 0) {
      next
    }
    # Parse the whole batch at once by wrapping the lines in a JSON array;
    # this is much faster than parsing line by line.
    batch <- fromJSON(paste0("[", paste(lines, collapse = ","), "]"))
    batches[[length(batches) + 1]] <- as.data.frame(batch)
    n_rows <- n_rows + length(lines)
    if (progress) {
      message("\rRead ", n_rows, " rows", appendLF = FALSE)
    }
  }
  if (progress) {
    message("")
  }

  if (length(batches) == 0) {
    return(data.frame())
  }
  # rbind_pages fills columns missing from some batches with NA
  rbind_pages(batches)
}
