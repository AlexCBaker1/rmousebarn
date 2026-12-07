#' Fetches readings from the database
#'
#' @description
#' Get readings for a mouse signalling a nest box between two given dates as a
#' data frame.
#'
#' @import httpuv httr2 jsonlite lubridate scriptloc wrapr 
#'
#' @param apikey Your personal API key for accessing the database
#' @param from_date the first date to return readings for (inclusive), format
#'        yyyy-mm-dd as a string
#' @param to_date The last date to return readings for (inclusive), format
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
#' @param unique If true, skips duplicate rows (same transponder, box and
#'               antenna within 4 seconds)
#' @param base_url The base URL of the mousebarn server to connect to.
#'                 You can leave this blank to connect to UZH's mousebarn
#' @param ... arguments after this one are optional
#' @returns A data frame with the following columns
#'   \enumerate{
#'     \item id: Unique identifier for the reading
#'     \item event_time: Date and time the mouse triggered the antenna, in Zurich time
#'     \item antenna: whether the antenna is the outer or inner
#'     \item transponder: the hex string for the transponder for the mouse
#'     \item box: the box number that generated the reading
#'     \item sex: sex of the mouse, blank, XX or XY
#' }
#' @export
get_readings <- function(
  apikey,
  from_date,
  to_date,
  ...,
  base_url = default_base_url,
  transponder = NA,
  box = NA,
  unique = FALSE,
  order_by = "event_time",
  skip = NA,
  take = NA
  ) {

  wrapr::stop_if_dot_args(substitute(list(...)), "get_readings")

  url <- paste(
    "/v1/readings/", from_date, "/", to_date, sep = ""
  )
  args = make_common_args(
                          transponder = transponder,
                          box = box,
                          unique = unique,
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

#' Fetches a single reading
#'
#' @description
#' Returns a single reading of a mouse in a nest box as a data frame
#'
#' @param apikey your personal API key for accessing the database
#' @param reading_id unique identifier for the reading
#' @param base_url The base URL of the mousebarn server to connect to.
#'                 You can leave this blank to connect to UZH's mousebarn
#' @param ... arguments after this one are optional
#' @returns a data frame with the following columns
#' @param ... arguments after this one are optional
#'   \enumerate{
#'     \item reading_id: Unique identifier for the reading
#'     \item overlap_start_time: Date and time the mouse started to be in the box, in Zurich time
#'     \item overlap_end_time: Date and time of the mouse ceased to be in the box, in Zurich time
#'     \item time_in_secs: Number of seconds the mouse was in the box
#'     \item transponder: the hex string for the transponder for the mouse
#'     \item box: the box number that generated the reading
#'     \item sex: sex of the mouse, blank, XX or XY
#'     \item stay1_id ID of the mouse's stay in the box
#'  }
#' @export
#' @seealso [mousebarn::get_readings]
get_reading <- function(
  apikey,
  reading_id,
  ...,
  base_url = default_base_url) {

  wrapr::stop_if_dot_args(substitute(list(...)), "get_reading")

  url <- paste(
    "/v1/reading/", reading_id, sep = ""
  )
  df <- apicall_as_df(apikey, url, base_url)
  parse_date_columns(df, c("event_time"))
}