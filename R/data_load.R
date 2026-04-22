# ============================================================
# NRMSampling -- Package startup message
# ============================================================

# NRMSampling — startup message only
.onAttach <- function(libname, pkgname) {
  packageStartupMessage(
    "NRMSampling v", utils::packageVersion("NRMSampling"), " loaded."
  )
}
