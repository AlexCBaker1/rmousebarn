#' Fetches meetings from the database
#'
#' @description
#' Get meetings between two mice in a nest box between two given dates as a
#' data frame.
#'
#' @param apikey Your personal API key for accessing the database
#' @param from_date the first date to return meetings for (inclusive), format
#'        yyyy-mm-dd as a string
#' @param to_date The last date to return meetings for (inclusive), format
#'        yyyy-mm-dd as a string
#' @param transponder A transponder (eg 00-08-2e-a3-ac) or a vector 
#'                    of transponders.  Default NA
#' @param date_range_on What the date filter applies to, either "entry" or
#'                      "exit".  Default "entry"
#' @param transponder_list_for If value is "either" and transponders is given, 
#'                             return meetings where either mouse is in the 
#'                             list. If value is "both", return values where 
#'                             both mice are in the list. Default "either"
#' @param box A box (eg 40) or a vector of boxes.  Default NA
#' @param base_url The base URL of the mousebarn server to connect to.
#'                 You can leave this blank to connect to UZH's mousebarn
#' @returns A data frame with the following columns
#'   \enumerate{
#'     \item id: Unique identifier for the meeting
#'     \item overlap_start_time: Date and time both mice started to be in the box, in Zurich time
#'     \item overlap_end_time: Date and time of both mice ceased to be in the box, in Zurich time
#'     \item time_in_secs: Number of seconds both mice were in the box
#'     \item transponder1: the hex string for the transponder for first mouse
#'     \item transponder2: the hex string for the transponder for second mouse
#'     \item box: the box number that generated the reading
#'     \item sex1: sex of mouse 1, blank, XX or XY
#'     \item sex2: sex of mouse 2, blank, XX or XY
#'     \item stay1_id ID of mouse 1's stay in the box
#'     \item stay2_id ID of mouse 2's stay in the box#'   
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