## IMOS metadata age classes in the AODN metadata table

test_that("every IMOS age class spelling is kept", {
  x <- c("juv", "juvenille", "juvenile", "subadult", "adult", "weaner", " adult ", NA, "pup")
  expect_equal(qc_age_class(x),
               c("juvenile", "juvenile", "juvenile", "subadult", "adult", "weaner", "adult",
                 NA, NA))
})
