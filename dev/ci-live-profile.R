# Configure the profile used by the manually triggered live-test workflow.
#
# The workflow supplies the instance URL, account, password and keyring
# passphrase as repository secrets. Everything is stored in the same file
# keyring the package uses, so a later process can read it after unlocking
# with SEN8R_KEYRING_PASSPHRASE_FILE.
#
# This is a CI helper, not package code.

base_url <- Sys.getenv("SEN8R_TEST_URL")
username <- Sys.getenv("SEN8R_TEST_USERNAME")
password <- Sys.getenv("SEN8R_TEST_PASSWORD")
passphrase <- Sys.getenv("SEN8R_KEYRING_PASSPHRASE")
profile <- Sys.getenv("SEN8R_TEST_PROFILE_NAME", "ci")

if (!nzchar(base_url) || !nzchar(username) || !nzchar(password)) {
  stop("Set SEN8R_TEST_URL, SEN8R_TEST_USERNAME and SEN8R_TEST_PASSWORD.")
}
if (!nzchar(passphrase)) stop("Set SEN8R_KEYRING_PASSPHRASE.")
if (!startsWith(base_url, "https://")) {
  stop("The live-test instance must use HTTPS.")
}

base_url <- sub("/+$", "", base_url)
backend <- keyring::backend_file$new()
backend$keyring_unlock(password = passphrase)

config <- list(
  base_url = base_url,
  username = username,
  allow_http = FALSE,
  test_instance = TRUE
)
backend$set_with_value(
  service = paste0("sen8r:profile:", profile),
  username = "config",
  password = as.character(jsonlite::toJSON(config, auto_unbox = TRUE))
)
backend$set_with_value(
  service = paste0("sen8r:password:", base_url),
  username = username,
  password = password
)

cat("Configured profile '", profile, "' for ", base_url, ".\n", sep = "")
