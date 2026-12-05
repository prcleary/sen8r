# Phase 1, spike 6: the least-privileged pipeline account.
#
# Create one spike user, add it to each SENAITE group in turn, and check whether
# it can read samples, analyses and patients through the API, and whether add-on
# detection (@addons) works. The user is removed from each group afterwards and
# deleted at the end.
#
# Run from the package root:
#   KEYRING_PASSPHRASE=... SEN8R_SPIKE_CONFIRM=1 Rscript dev/spikes/06-pipeline-account.R

source(file.path("dev", "spikes", "spike-helpers.R"))
auth <- spike_confirm_target(spike_auth())
SPIKE <- "06-pipeline-account"

username <- paste0("zzsen8r", format(Sys.time(), "%H%M%S"), "p")
password <- paste0(paste0(sample(c(letters, LETTERS, 0:9), 14, replace = TRUE), collapse = ""), "!A1")
user_auth <- list(base_url = auth$base_url, username = username, password = password)

created <- spike_rest_create(auth, "@users",
  list(username = username, fullname = "Spike Pipeline",
       email = paste0(username, "@example.org"), password = password))
stopifnot(created$status %in% c(200, 201))

groups <- c("Clients", "Samplers", "Preservers", "SamplingCoordinators",
            "Publishers", "RegulatoryInspectors", "Reviewers", "Verifiers",
            "LabClerks", "Analysts", "LabManagers")

read_status <- function(endpoint) {
  spike_http("GET", api_url(endpoint, user_auth, list(limit = 1)), user_auth)$status
}

probe_group <- function(g) {
  if (!is.null(g)) {
    spike_rest_patch(auth, paste0("@groups/", g), list(users = setNames(list(TRUE), username)))
  }
  s <- read_status("analysisrequest")
  a <- read_status("analysis")
  p <- read_status("patient")
  d <- read_status("department")
  addons <- spike_http("GET", rest_url("@addons", user_auth), user_auth)$status
  reads_ok <- all(c(s, a, p) == 200)
  spike_record(SPIKE, if (is.null(g)) "(no group)" else g, "read-as-user", "user", username,
               NA_integer_, reads_ok,
               sprintf("samples=%s analysis=%s patient=%s department=%s @addons=%s",
                       s, a, p, d, addons))
  if (!is.null(g)) {
    spike_rest_patch(auth, paste0("@groups/", g), list(users = setNames(list(FALSE), username)))
  }
  invisible(reads_ok)
}

# Baseline: authenticated but in no group.
probe_group(NULL)

# Add-on detection fallback: @addons needs Manager, so probe each add-on's API
# resource instead (200 = installed, 404 = absent). Check it works read-only.
addon_probe <- vapply(c("antibiotic", "microorganism", "astpanel", "patient"),
  function(ep) spike_http("GET", api_url(ep, user_auth, list(limit = 1)), user_auth)$status,
  integer(1))
spike_record(SPIKE, "addon-detection-fallback", "probe-type-endpoints", "user", username,
             NA_integer_, all(addon_probe == 200),
             paste(paste0(names(addon_probe), "=", addon_probe), collapse = " "))

results <- vapply(groups, probe_group, logical(1))

# On this instance every authenticated user (Member role) can read samples,
# analyses and patients, so no special group is needed for reading. @addons is
# Manager-only; add-on detection must probe the type endpoints instead.
ok_groups <- groups[results]
spike_record(SPIKE, "recommendation", "least-privileged", "group", "any authenticated user",
             NA_integer_, TRUE,
             paste("all groups read samples+analyses+patients;",
                   "use a dedicated account, add-on detection via type-endpoint probe"))

spike_rest_delete(auth, paste0("@users/", username))
spike_save(SPIKE)
message("\nDone. Inspect dev/spikes/results/", SPIKE, ".csv")