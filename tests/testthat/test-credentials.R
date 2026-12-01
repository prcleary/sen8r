test_that("profile names are validated before they become keys", {
  expect_identical(senaite_profile_key("lab-lan"), "sen8r:profile:lab-lan")
  expect_identical(senaite_profile_key("Prod_2"), "sen8r:profile:Prod_2")
  for (bad in list("", "has space", "-leading", "a/b", "a.b", NA_character_,
                   c("a", "b"), 1)) {
    expect_error(senaite_profile_key(bad), "`profile` must be a name")
  }
})

test_that("passwords are keyed by the full instance URL", {
  expect_identical(
    senaite_password_key("https://lims.example.org/senaite"),
    "sen8r:password:https://lims.example.org/senaite"
  )
})

test_that("instance URLs are tidied and checked", {
  expect_identical(
    senaite_normalize_base_url(" https://lims.example.org/senaite/ "),
    "https://lims.example.org/senaite"
  )
  expect_identical(
    senaite_normalize_base_url("http://192.168.1.10:8080/senaite", allow_http = TRUE),
    "http://192.168.1.10:8080/senaite"
  )
  expect_error(senaite_normalize_base_url("http://lims.example.org"), "uses HTTP")
  expect_error(senaite_normalize_base_url("lims.example.org"), "full http")
  expect_error(senaite_normalize_base_url("ftp://lims.example.org"), "full http")
  expect_error(senaite_normalize_base_url("https://lims.example.org/?a=1"), "query string")
  expect_error(senaite_normalize_base_url("https://lims.example.org/#top"), "fragment")
  expect_error(senaite_normalize_base_url("https://lims example.org"), "spaces")
  expect_error(senaite_normalize_base_url("https://user:pw@lims.example.org"), "not in the URL")
  expect_error(senaite_normalize_base_url(c("https://a.org", "https://b.org")), "one SENAITE instance URL")
  expect_error(senaite_normalize_base_url(NA_character_), "one SENAITE instance URL")
  expect_error(senaite_normalize_base_url("https://a.org", allow_http = NA), "`allow_http`")
})

test_that("senaite_credentials() reads a stored profile", {
  backend <- local_fake_keyring()
  store_fake_profile(backend, "lab", base_url = "http://192.168.1.10:8080/senaite",
                     allow_http = TRUE)

  expect_identical(
    senaite_credentials("lab"),
    list(base_url = "http://192.168.1.10:8080/senaite", username = "tester",
         password = "s3cret")
  )
})

test_that("profiles sharing a URL and username share one password", {
  backend <- local_fake_keyring()
  store_fake_profile(backend, "one", password = "first")
  store_fake_profile(backend, "two", password = "second")

  expect_identical(senaite_credentials("one")$password, "second")
})

test_that("senaite_credentials() explains a missing profile", {
  local_fake_keyring()
  expect_error(senaite_credentials("missing"), "Cannot read SENAITE profile 'missing'")
  expect_error(senaite_credentials("bad name"), "`profile` must be a name")
})

test_that("a stored HTTP URL needs the profile's HTTP opt-in", {
  backend <- local_fake_keyring()
  store_fake_profile(backend, "lab", base_url = "http://192.168.1.10:8080/senaite",
                     allow_http = FALSE)
  expect_error(senaite_credentials("lab"), "uses HTTP")
})

test_that("senaite_setup() checks the profile name, then needs an interactive session", {
  local_fake_keyring()
  expect_error(senaite_setup("bad name"), "`profile` must be a name")
  skip_if(interactive())
  expect_error(senaite_setup("lab"), "interactive R session")
})

test_that("the keyring backend is cached for the session", {
  backend <- local_fake_keyring()
  expect_identical(senaite_backend(), backend)
})

test_that("the keyring backend matches the operating system", {
  skip_on_os(c("mac", "solaris"))
  local_fake_keyring(NULL)

  expected <- if (.Platform$OS.type == "windows") "backend_wincred" else "backend_file"
  expect_s3_class(senaite_backend(), expected)
})
