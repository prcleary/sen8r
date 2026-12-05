# Fetch one JSON response from a relative SENAITE API path.
# Internal: no @export. A thin adapter over senaite_request().
senaite_get_json <- function(path, auth, query = list()) {
  url <- construct_senaite_url(
    endpoint = path,
    params = query,
    base_url = auth$base_url
  )
  senaite_request("GET", url, auth)
}