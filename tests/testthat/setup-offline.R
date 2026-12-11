# Tests never download: a missing fixture fails immediately instead of
# waiting in the CDS request queue
options(".__gxc_fail_on_request__." = TRUE)
withr::defer(options(".__gxc_fail_on_request__." = NULL), teardown_env())

# Dummy CDS key for all tests; tests read from fixtures only
if (!nzchar(Sys.getenv("ecmwfr_PAT"))) {
  withr::local_envvar(ecmwfr_PAT = "test", .local_envir = teardown_env())
}
