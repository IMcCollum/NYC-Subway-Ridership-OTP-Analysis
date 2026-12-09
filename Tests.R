
library(testthat)


#ensure that sch_trips has no duplicate trip_ids 
test_that("sch_trips has no duplicate trip_ids", {
  unique <- length(unique(sch_trps$trip_id))
  rows <- nrow(sch_trps)
  
  expect_equal(rows, unique)
})



#inspect the trip IDs that don't match in sch_stps and sch_trps using setdiff 
#which takes all all elements present in x and not in y  
#they are either Saturday, Sunday, or planned work trips. These are all unplanned
#changes that won't be included in my analysis 
missing_trp_ids <- as.data.frame(setdiff(unique(sch_stps$trip_id), sch_trps$trip_id))


#store initial length to test later
sch_stps_initial_lng <- nrow(sch_stps)


#ensure no unexpected row changes occurred in sch_stps join
test_that("sch_stps had no row changes after inner_join", {
  sch_stps_final_lng <- nrow(sch_stps)
  
  expect_equal(sch_stps_final_lng, sch_stps_initial_lng)
})

#store initial length to test later
act_stps_initial_lng <- nrow(act_stps)

#ensure no unexpected changes occurred to act_stps rows
test_that("act_stps had no changes after inner_join", {
  act_stps_final_lng <- nrow(act_stps)
  
  expect_equal(act_stps_final_lng, act_stps_initial_lng)
})


#ensure there are no NA values in status column 
test_that("the status column has no NA values", {
  
  expect_equal(sum(is.na(trp_otp$status)), 0)
})