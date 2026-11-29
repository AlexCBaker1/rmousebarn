library("httr2")
library("jsonlite")
library(lubridate)

default_base_url <- "https://mousebarn.mattbaker.ch/api"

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
    req_headers(Authorization = paste("ApiKey", apikey)) |>
    req_error(is_error = \(resp) FALSE) |>
    req_perform()
  error <- "Unknown error"
  if (resp |> resp_status() != 200) {
    json <- resp |> resp_body_json()
    if (exists("error_description", where = json)) {
      error <- json$error_description
    } else if (resp |> resp_status() == 401) {
      error <- "Access Denied"
    }
    stop(paste(resp |> resp_status()), " ", error)
  }
  s <- resp |> resp_body_string()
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
#' @param transponder A transponder (eg 00-08-2e-a3-ac) or a vector 
#'                    of transponders.  Default NA
#' @param box A box (eg 40) or a vector of boxes.  Default NA
#' @param unique Whether to return unique rows (not applicable to all
#'               endpoints).  TRUE, FALSE or NA
#' @param date_range_on for some endpoints, this can be passed as entry or exit.
#' @param transponder_list_for for meetings, either NA, both or either.
#' @returns a string
#'
make_common_args <- function(
  ...,
  transponder = NA,
  box = NA,
  unique = NA,
  date_range_on = NA,
  transponder_list_for = NA,
  filter_partners = NA) {

  wrapr::stop_if_dot_args(substitute(list(...)), "make_common_args")

  args <- vector()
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
    print(r)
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

