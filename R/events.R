#' Fetches events from the database
#'
#' @description
#' Get entries and exits of mice to and from a nest box between two given dates as a
#' data frame.
#'
#' @import httpuv httr2 jsonlite lubridate scriptloc wrapr 
#'
#' @param apikey Your personal API key for accessing the database
#' @param from_date the first date to return events for (inclusive), format
#'        yyyy-mm-dd as a string
#' @param to_date The last date to return events for (inclusive), format
#'        yyyy-mm-dd as a string
#' @param transponder A transponder (eg 00-08-2e-a3-ac) or a vector
#'                    of transponders.  Default NA
#' @param box A box (eg 40) or a vector of boxes.  Default NA
#' @param skip if given, skip this number of rows from the start.  Can be
#'             used together with take
#' @param take if given, only return this number of rows.  Can eb used 
#'             together with skip.
#' @param order_by What to sort results by. either event_time,box or
#'                 event_time. Default event_time
#' @param base_url The base URL of the mousebarn server to connect to.
#'                 You can leave this blank to connect to UZH's mousebarn
#' @param ... arguments after this one are optional
#' @returns A data frame with the following columns
#'   \enumerate{
#'     \item id: Unique identifier for the event
#'     \item event_time: Date and time of the event, in Zurich time
#'     \item event_type: either "entry" or "exit"
#'     \item transponder: the hex string for the transponder for the mouse
#'     \item box: the box number that generated the event
#'     \item sex: sex of mouse, blank, XX or XY
#'     \item reading_id: Unique identifier for the reading
#'     \item implicit: TRUE if the event was inferred from other events, FALSE if it was directly observed
#'  }
#' @export
get_events <- function(
  apikey,
  from_date,
  to_date,
  ...,
  base_url = default_base_url,
  transponder = NA,
  box = NA,
  order_by = "event_time",
  skip = NA,
  take = NA
  ) {

  wrapr::stop_if_dot_args(substitute(list(...)), "get_events")

  url <- paste(
    "/v1/events/", from_date, "/", to_date, sep = ""
  )
  args = make_common_args(
                          transponder = transponder, 
                          box = box,
                          order_by = order_by,
                          skip = skip,
                          take = take
    )
  if (length(args) > 0) {
    url <- paste(url, "?", sep = "")
  }
  url <- paste(url, args, sep = "")
  df <- apicall_as_df(apikey, url, base_url)
  parse_date_columns(df, c("event_time"))
}

#' Fetches a single event
#'
#' @description
#' Returns a single entry and exit of a mouse to and from a nest box as a data frame
#' 
#' @import httpuv httr2 jsonlite lubridate scriptloc wrapr
#'
#' @param apikey your personal API key for accessing the database
#' @param eventid the first date to return events for (inclusive), format
#'        yyyy-mm-dd as a string
#' @param base_url The base URL of the mousebarn server to connect to.
#'                 You can leave this blank to connect to UZH's mousebarn
#' @param ... arguments after this one are optional
#' @returns a data frame with the following columns
#'   \enumerate{
#'     \item id: Unique identifier for the event
#'     \item event_time: Date and time of the event, in Zurich time
#'     \item event_type: either "entry" or "exit"
#'     \item transponder: the hex string for the transponder for the mouse
#'     \item box: the box number that generated the reading
#'     \item reading_id: Unique identifier for the reading
#'     \item sex: sex of mouse, blank, XX or XY
#'     \item implicit: TRUE if the event was inferred from other events, FALSE if it was directly observed
#'  }
#' @seealso [mousebarn::get_events]
#' @export
get_event <- function(
  apikey,
  eventid,
  ...,
  base_url = default_base_url) {

  wrapr::stop_if_dot_args(substitute(list(...)), "get_event")

  url <- paste(
    "/v1/event/", eventid, sep = ""
  )
  df <-apicall_as_df(apikey, url, base_url)
  parse_date_columns(df, c("event_time"))
}