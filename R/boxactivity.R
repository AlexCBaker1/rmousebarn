#' Fetches all events from a given box in the database
#'
#' @description
#' Get events in a specified nest box between two given dates as a
#' data frame.
#'
#' @param apikey Your personal API key for accessing the database
#' @param from_date the first date to return meetings for (inclusive), format
#'        yyyy-mm-dd as a string
#' @param to_date The last date to return meetings for (inclusive), format
#'        yyyy-mm-dd as a string
#' @param date_range_on What the date filter applies to, either "entry" or
#'                      "exit".  Default "entry"
#' @param box A box (eg 40) or a vector of boxes.  Default NA
#' @param base_url The base URL of the mousebarn server to connect to.
#'                 You can leave this blank to connect to UZH's mousebarn
#' @returns A data frame with the following columns
#'   \enumerate{
#'     \item X[box]: appended prefix specifiyng the box for the column refers to
#'     \item id: Unique identifier for the event type
#'     \item transponder: the hex string for the transponder of the mouse
#'     \item event_time: Date and time of the event, in Zurich time
#'     \item box: the box number that generated the event
#'     \item time_in_secs: time mouse stayed in a box in seconds
#'     \item num_partners_after_event: number of partners in the box after the event
#'     \item sex: sex of mouse, blank, XX or XY
#'     \item event_length: length of an event in seconds
#'     \item stay_id: ID of the mouse's stay in the box#'   
#'  }
#'@export
get_boxactivity <- function(
  apikey,
  from_date,
  to_date,
  ...,
  base_url = default_base_url,
  transponder = NA,
  box = NA) {

  wrapr::stop_if_dot_args(substitute(list(...)), "get_boxactivity")

  url <- paste(
    "/v1/boxactivity/", from_date, "/", to_date, sep = ""
  )
  args = make_common_args(
    transponder = transponder,
    box = box)
  if (length(args) > 0) {
    url <- paste(url, "?", sep = "")
  }
  url <- paste(url, args, sep = "")
  df <- apicall_as_df(apikey, url, base_url)
}