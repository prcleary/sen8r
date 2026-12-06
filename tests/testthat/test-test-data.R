test_that("test-data functions refuse a profile that is not a test instance", {
  local_fake_senaite(test_instance = FALSE,
                     get = function(path, query) collection_response(list()))
  expect_error(senaite_create_patient("M1"), "test_instance")
  expect_error(senaite_create_sample("C1", "Blood", "kw"), "test_instance")
  expect_error(senaite_do_transition("https://x/obj", "receive"), "test_instance")
  expect_error(senaite_set_results("ar1", list(kw = "1")), "test_instance")
  expect_error(senaite_generate_test_data(1), "test_instance")
})

test_that("a patient is created once and then matched by MRN", {
  state <- new.env(parent = emptyenv())
  state$patients <- list()
  local_fake_senaite(
    get = function(path, query) {
      if (path == "patient") return(collection_response(state$patients))
      collection_response(list())
    },
    rest = function(method, url, body, encoding) {
      expect_identical(method, "POST")
      expect_match(url, "/patients$")
      state$patients[[1L]] <- list(uid = "p1", id = "P000001", mrn = body$mrn)
      list(UID = "p1")
    })
  r <- senaite_create_patient("M1", firstname = "A", surname = "B")
  expect_identical(r$action, "create")
  expect_identical(r$uid, "p1")
  r2 <- senaite_create_patient("M1")
  expect_identical(r2$action, "unchanged")
})

test_that("a sample is created for a client with resolved services", {
  ar <- paste(rep("d", 32), collapse = "")
  local_fake_senaite(
    get = function(path, query) {
      if (path == "client") {
        return(collection_response(list(list(
          uid = "c1", id = "client-1", ClientID = "C1", title = "Client"))))
      }
      if (path == "sampletype") {
        return(collection_response(list(list(
          uid = "st1", title = "Blood", prefix = "BLD"))))
      }
      if (path == "analysisservice") {
        return(collection_response(list(list(
          uid = "s1", Keyword = "kw", title = "Test"))))
      }
      if (path == "contact") {
        return(collection_response(list(list(
          uid = "ct1", email_address = "a@example.org", parent_uid = "c1"))))
      }
      if (path == ar) {
        return(list(uid = ar, getId = "BLD-0001", review_state = "sample_due"))
      }
      collection_response(list())
    },
    post = function(path, body, encoding) {
      expect_identical(path, "create")
      expect_identical(body$Client, "c1")
      expect_identical(body$Analyses, list("s1"))
      list(items = list(list(uid = ar, getId = "BLD-0001",
                             url = "https://x/ar1", review_state = "sample_due")))
    })
  s <- senaite_create_sample("C1", "Blood", "kw", date_sampled = "2026-01-01")
  expect_identical(s$uid, ar)
  expect_identical(s$getId, "BLD-0001")
})

test_that("a transition is checked against the available ones", {
  local_fake_senaite(
    rest = function(method, url, body, encoding) {
      if (method == "GET") {
        return(list(transitions = list(
          list(`@id` = "https://x/obj/@workflow/receive"),
          list(`@id` = "https://x/obj/@workflow/cancel"))))
      }
      list(review_state = "sample_received")
    })
  expect_identical(senaite_do_transition("https://x/obj", "receive"),
                   "sample_received")
  expect_error(senaite_do_transition("https://x/obj", "verify"), "not available")
})

test_that("results are written to the matching analyses", {
  an <- paste(rep("2", 32), collapse = "")
  log <- local_fake_senaite(
    get = function(path, query) {
      if (path == an) {
        return(list(uid = an, getKeyword = "kw", Keyword = "kw",
                    review_state = "registered", ResultType = "string",
                    url = "https://x/an1"))
      }
      collection_response(list())
    },
    post = function(path, body, encoding) NULL)
  sample <- list(uid = paste(rep("1", 32), collapse = ""),
                 Analyses = list(list(uid = an)))
  res <- senaite_set_results(sample, list(kw = "positive"))
  expect_identical(res$keyword, "kw")
  expect_identical(res$result, "positive")
  expect_true(any(vapply(log$post, function(p)
    identical(p$path, paste0("update/", an)), logical(1))))
})

test_that("test data is generated from patients, samples and results", {
  ar_uid <- paste(rep("a", 32), collapse = "")
  an1_uid <- paste(rep("b", 32), collapse = "")
  an2_uid <- paste(rep("c", 32), collapse = "")
  state <- new.env(parent = emptyenv())
  state$patients <- list()
  state$transitions <- list(
    "https://x/ar1" = "receive",
    "https://x/an1" = "submit", "https://x/an2" = "submit")
  local_fake_senaite(
    get = function(path, query) {
      if (path == "patient") return(collection_response(state$patients))
      if (path == "sampletype") {
        return(collection_response(list(list(uid = "st1", title = "Blood"))))
      }
      if (path == "analysisservice") {
        return(collection_response(list(
          list(uid = "s1", Keyword = "gram_stain", title = "Gram stain",
               ResultType = "string"),
          list(uid = "s2", Keyword = "colony_count", title = "Colony count",
               ResultType = "numeric"))))
      }
      if (path == "client") {
        return(collection_response(list(list(
          uid = "c1", id = "client-1", ClientID = "C1", title = "Client"))))
      }
      if (path == "contact") {
        return(collection_response(list(list(
          uid = "ct1", email_address = "a@example.org", parent_uid = "c1"))))
      }
      if (path == ar_uid) {
        return(list(uid = ar_uid, getId = "BLD-0001", url = "https://x/ar1",
                    review_state = "to_be_verified",
                    Analyses = list(list(uid = an1_uid), list(uid = an2_uid))))
      }
      if (path == an1_uid) {
        return(list(uid = an1_uid, getKeyword = "gram_stain",
                    review_state = "registered", ResultType = "string",
                    url = "https://x/an1"))
      }
      if (path == an2_uid) {
        return(list(uid = an2_uid, getKeyword = "colony_count",
                    review_state = "registered", ResultType = "numeric",
                    url = "https://x/an2"))
      }
      collection_response(list())
    },
    post = function(path, body, encoding) {
      if (path == "create") {
        return(list(items = list(list(uid = ar_uid, getId = "BLD-0001",
                                      url = "https://x/ar1",
                                      review_state = "sample_due"))))
      }
      NULL
    },
    rest = function(method, url, body, encoding) {
      if (method == "POST" && grepl("/patients$", url)) {
        state$patients[[1L]] <- list(uid = "p1", id = "P000001", mrn = body$mrn)
        return(list(UID = "p1"))
      }
      if (method == "GET") {
        key <- sub("/@workflow$", "", url)
        action <- state$transitions[[key]]
        return(list(transitions = lapply(action, function(a)
          list(`@id` = paste0(key, "/@workflow/", a)))))
      }
      list(review_state = "ok")
    })
  out <- senaite_generate_test_data(n = 1, seed = 7)
  expect_identical(nrow(out), 1L)
  expect_match(out$patient_mrn, "^SEN8R-7-0001$")
  expect_identical(out$sample_id, "BLD-0001")
})
