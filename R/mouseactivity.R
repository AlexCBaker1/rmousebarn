#' Fetches all events from a given box in the database
#'
#' @description
#' Get events in a specified nest box between two given dates as a
#' data frame.
#'
#' @import httpuv httr2 jsonlite lubridate scriptloc wrapr
#'
#' @param apikey Your personal API key for accessing the database
#' @param from_date the first date to return meetings for (inclusive), format
#'        yyyy-mm-dd as a string
#' @param to_date The last date to return meetings for (inclusive), format
#'        yyyy-mm-dd as a string
#' @param filter_partners If TRUE, also filter partner mice (the mice that a  
#'                        given mouse encountered in a box) by the transponder 
#'                        list).  Default FALSE
#' @param transponder A transponder (eg 00-08-2e-a3-ac) or a vector
#'                    of transponders.  Default NA
#' @param box A box (eg 40) or a vector of boxes.  Default NA
#' @param skip if given, skip this number of rows from the start.  Can be
#'             used together with take
#' @param take if given, only return this number of rows.  Can eb used 
#'             together with skip.
#' @param base_url The base URL of the mousebarn server to connect to.
#'                 You can leave this blank to connect to UZH's mousebarn
#' @param ... arguments after this one are optional
#' @returns A data frame with the following columns
#'   \enumerate{
#'     \item id: Unique identifier for the event type
#'     \item transponder: the hex string for the transponder for the mouse
#'     \item event_type: entry, exit, partner entry, partner exit
#'     \item event_time: Date and time of the event, in Zurich time
#'     \item box: the box number that generated the event
#'     \item time_in_secs: time mouse stayed in a box in seconds
#'     \item num_partners_after_event: number of partners
#'           in the box after the event
#'     \item sex: sex of mouse, blank, XX or XY
#'     \item event_length: length of an event in seconds
#'     \item stay_id: ID of the mouse's stay in the box#'
#'  }
#'@export
get_mouseactivity <- function(
  apikey,
  from_date,
  to_date,
  ...,
  base_url = default_base_url,
  transponder = NA,
  box = NA,
  filter_partners = NA,
  skip = NA,
  take = NA
  ) {

  wrapr::stop_if_dot_args(substitute(list(...)), "get_mouseactivity")

  url <- paste(
    "/v1/mouseactivity/", from_date, "/", to_date, sep = ""
  )
  args = make_common_args(
                          transponder = transponder,
                          box = box,
                          filter_partners = filter_partners,
                          skip = skip,
                          take = take
    )
  url <- paste(url, "?flat=t", sep = "")
  if (length(args) > 0) {
    url <- paste(url, "&", sep = "")
  }
  url <- paste(url, args, sep = "")
  df <- apicall_as_df(apikey, url, base_url)
  parse_date_columns(df, c("event_time"))
}