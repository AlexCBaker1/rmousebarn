library(testthat)
library(httr2)

mock_url <- ""
mock_apilkey <- ""

mock_make_req <- function(req_url, apikey) {
  mock_url <<- req_url
  mock_apilkey <<- apikey
  '[{"id":3385764,"overlap_start_time":"2025-02-27T23:55:06.710000","overlap_end_time":"2025-02-28T00:28:42.184000","stay1_id":376322,"stay2_id":376568,"time_in_secs":2015.474,"transponder1":"00-08-22-bc-ec","transponder2":"00-08-2e-a3-69","box":40,"sex1":"","sex2":""}]'
}

test_that("get_meetings_correct_url", {
  local_mocked_bindings(make_req = mock_make_req)

  get_meetings("abc", "2025-02-27", "2025-02-28", transponder="00-08-2e-a3-ac", box=c(40,44), base_url = "https://a.org")

  expect_equal(mock_url, "https://a.org/v1/meetings/2025-02-27/2025-02-28?transponder=00-08-2e-a3-ac&box=40%2C44")
})

test_that("get_meeting_correct_url", {
  local_mocked_bindings(make_req = mock_make_req)

  get_meeting("abc", "3385764")

  expect_equal(mock_url, "https://mousebarn.mattbaker.ch/api/v1/meeting/3385764")
})
