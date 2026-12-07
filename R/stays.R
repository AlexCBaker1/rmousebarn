#' Fetches stays from the database
#'
#' @description
#' Get stays of mice in a nest box between two given dates as a
#' data frame.
#'
#' @import httpuv httr2 jsonlite lubridate scriptloc wrapr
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
#' @param box A box (eg 40) or a vector of boxes.  Default NA
#' @param skip if given, skip this number of rows from the start.  Can be
#'             used together with take
#' @param take if given, only return this number of rows.  Can eb used 
#'             together with skip.
#' @param order_by What to sort results by. entry_time, exit_time, 
#'                 box,entry_time, box,exit_time or transponder,entry_time 
#'                 or transponder,exit_time. A - in front, eg box,-entry_time 
#'                 orders by that parameter in reverse
#' @param base_url The base URL of the mousebarn server to connect to.
#'                 You can leave this blank to connect to UZH's mousebarn
#' @param ... arguments after this one are optional
#' @returns A data frame with the following columns
#'   \enumerate{
#'     \item id: Unique identifier for the stay
#'     \item entry_time: Date and time the mouse started to be in the box, in Zurich time
#'     \item exit_time: Date and time of the mouse ceased to be in the box, in Zurich time
#'     \item entry_time: unique identifier for the entry event
#'     \item exit_time: unique identifier for the exit event
#'     \item time_in_secs: Number of seconds the mouse was in the box
#'     \item transponder: the hex string for the transponder for the mouse
#'     \item box: the box number that generated the reading
#'     \item sex: sex of the mouse, blank, XX or XY
#'     \item implicit: TRUE if the stay was inferred from other events, FALSE if it was directly observed
#' 
#'  }
#'@export
get_stays <- function(
  apikey,
  from_date,
  to_date,
  ...,
  base_url = default_base_url,
  transponder = NA,
  box = NA,
  date_range_on = NA,
  order_by = "entry_time",
  skip = NA,
  take = NA
  ) {

  wrapr::stop_if_dot_args(substitute(list(...)), "get_stays")

  url <- paste(
    "/v1/stays/", from_date, "/", to_date, sep = ""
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
  parse_date_columns(df, c("entry_time", "exit_time"))
}

#' Fetches a single stay
#'
#' @description
#' Returns a single stay for a mouse in a nest box as a data frame
#' 
#' @import httpuv httr2 jsonlite lubridate scriptloc wrapr
#'
#' @param apikey your personal API key for accessing the database
#' @param stay_id the ID of the stay to fetch
#' @param base_url The base URL of the mousebarn server to connect to.
#'                 You can leave this blank to connect to UZH's mousebarn
#' @param ... arguments after this one are optional
#' @returns a data frame with the following columns
#'   \enumerate{
#'     \item stay_id: Unique identifier for the stay
#'     \item overlap_start_time: Date and time the mouse started to be in the box, in Zurich time
#'     \item overlap_end_time: Date and time of the mouse ceased to be in the box, in Zurich time
#'     \item time_in_secs: Number of seconds the mouse was in the box
#'     \item transponder1: the hex string for the transponder for first mouse
#'     \item box: the box number that generated the reading
#'     \item sex1: sex of the mouse, blank, XX or XY#'  
#'  }
#' @seealso [mousebarn::get_stays]
#' @export
#'
get_stay <- function(
  apikey,
  stay_id,
  ...,
  base_url = default_base_url) {

  wrapr::stop_if_dot_args(substitute(list(...)), "get_stay")

  url <- paste(
    "/v1/stay/", stay_id, sep = ""
  )
  df <- apicall_as_df(apikey, url, base_url)
  parse_date_columns(df, c("entry_time", "exit_time"))  
}