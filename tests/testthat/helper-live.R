# Live tests talk to a real SENAITE instance. They run only when the
# SEN8R_TEST_PROFILE environment variable names a connection profile saved
# with senaite_set_profile(), for example in .Renviron:
#
#   SEN8R_TEST_PROFILE=lab-lan
#
# Use a test instance: later phases add live tests that create objects.
skip_if_no_live_senaite <- function() {
  skip_on_cran()
  profile <- Sys.getenv("SEN8R_TEST_PROFILE")
  if (!nzchar(profile)) {
    skip("Set SEN8R_TEST_PROFILE to run live SENAITE tests.")
  }
  profile
}

# A recognisable, unique prefix for objects that live tests create. SENAITE
# objects cannot be deleted through the API, so the prefix makes test
# objects easy to find and deactivate.
test_prefix <- function(time = Sys.time()) {
  paste0("zz-sen8r-test-", format(time, "%Y%m%d%H%M%S", tz = "UTC"))
}
