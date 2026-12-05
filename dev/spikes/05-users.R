# Phase 1, spike 5: creating lab users.
#
# Route A: plone.restapi POST @users + PATCH @groups/<group>, then link the lab
#          contact by setting its Username.
# Route B: SENAITE's Login details form (<contact>/login_details), which creates
#          the user, assigns groups and links the contact in one step. It needs
#          the form's CSRF token (_authenticator).
#
# Both spike users are deleted afterwards with DELETE @users/<username>.
# Run from the package root:
#   KEYRING_PASSPHRASE=... SEN8R_SPIKE_CONFIRM=1 Rscript dev/spikes/05-users.R

source(file.path("dev", "spikes", "spike-helpers.R"))
auth <- spike_confirm_target(spike_auth())
SPIKE <- "05-users"
records <- list()

gen_password <- function() {
  paste0(paste0(sample(c(letters, LETTERS, 0:9), 14, replace = TRUE), collapse = ""), "!A1")
}
spike_username <- function(tag) paste0("zzsen8r", format(Sys.time(), "%H%M%S"), tag)

new_contact <- function(tag) {
  res <- spike_create(auth, "LabContact", "/senaite/bika_setup/bika_labcontacts",
    list(Firstname = "Spike", Surname = spike_name(tag),
         EmailAddress = paste0(spike_name(tag), "@example.org")), "form")
  spike_uid(res)
}

# Extract the _authenticator token from the contact_edit_form.
form_token <- function(html) {
  form <- regmatches(html, regexpr('(?s)<form id="contact_edit_form".*?</form>', html, perl = TRUE))
  if (!length(form)) return(NA_character_)
  m <- regmatches(form, regexpr('name="_authenticator"[^>]*value="[^"]+"', form))
  if (!length(m)) return(NA_character_)
  sub('.*value="([^"]+)".*', "\\1", m)
}

# Route A --------------------------------------------------------------------

userA <- spike_username("a")
pwA <- gen_password()
contactA <- new_contact("userA")
resA <- spike_rest_create(auth, "@users",
  list(username = userA, fullname = paste("Spike", spike_name("userA")),
       email = paste0(userA, "@example.org"), password = pwA))
spike_record(SPIKE, "routeA-create-user", "restapi-post-@users", "user", userA,
             resA$status, resA$status %in% c(200, 201), substr(trimws(resA$text), 1, 100))

grpA <- spike_rest_patch(auth, "@groups/LabClerks", list(users = setNames(list(TRUE), userA)))
spike_record(SPIKE, "routeA-group", "restapi-patch-@groups", "group", userA,
             grpA$status, grpA$status %in% c(200, 201, 204), "LabClerks")

# Link the contact by setting Username through jsonapi.
linkA <- spike_update(auth, contactA, list(Username = userA), "json")
contactA_rec <- spike_read(auth, contactA, "labcontact")
spike_record(SPIKE, "routeA-link-contact", "jsonapi-update-Username", "labcontact", contactA,
             linkA$status, identical(contactA_rec$Username, userA),
             paste("Username=", contactA_rec$Username))

userA_get <- spike_rest_get(auth, paste0("@users/", userA))
userA_roles <- unlist(userA_get$json$roles)
spike_record(SPIKE, "routeA-verify", "restapi-get-@users", "user", userA,
             userA_get$status, "LabClerk" %in% userA_roles,
             paste("roles=", paste(userA_roles, collapse = ",")))

# Route B --------------------------------------------------------------------

userB <- spike_username("b")
pwB <- gen_password()
contactB <- new_contact("userB")
contactB_rec <- spike_read(auth, contactB, "labcontact")
login_url <- paste0(contactB_rec$url, "/login_details")
h <- httr::handle(login_url)
page <- spike_http("GET", login_url, auth, accept = "text/html", handle = h)
token <- form_token(page$text)
spike_record(SPIKE, "routeB-csrf", "get-login_details", "form", contactB,
             page$status, !is.na(token), if (is.na(token)) "no token found" else "token extracted")

formB <- list(`_authenticator` = token, submitted = "1",
              fullname = paste("Spike", spike_name("userB")),
              username = userB, password = pwB, confirm = pwB,
              email = paste0(userB, "@example.org"), groups = "Analysts",
              save_button = "Save")
resB <- spike_http("POST", login_url, auth, formB, "form", handle = h)
userB_get <- spike_rest_get(auth, paste0("@users/", userB))
contactB_rec2 <- spike_read(auth, contactB, "labcontact")
userB_roles <- unlist(userB_get$json$roles)
routeB_ok <- userB_get$status == 200 && identical(contactB_rec2$Username, userB)
spike_record(SPIKE, "routeB-create-link", "post-login_details", "user", userB,
             resB$status, routeB_ok,
             paste("user_exists=", userB_get$status == 200,
                   " contact.Username=", contactB_rec2$Username,
                   " roles=", paste(userB_roles, collapse = ",")))

# Cleanup --------------------------------------------------------------------

for (u in c(userA, userB)) {
  del <- spike_rest_delete(auth, paste0("@users/", u))
  gone <- spike_rest_get(auth, paste0("@users/", u))$status == 404
  spike_record(SPIKE, "cleanup-delete", "restapi-delete-@users", "user", u,
               del$status, gone, paste("gone=", gone))
}

spike_save(SPIKE)
spike_save_records(SPIKE, records)
message("\nDone. Inspect dev/spikes/results/", SPIKE, ".csv")