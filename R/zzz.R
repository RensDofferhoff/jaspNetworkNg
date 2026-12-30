#' Module descriptor for `jaspNetworkNg` (discovered by `jaspNg`).
#' @export
MODULE <- jaspNg::jasp_module(
  name     = "jaspNetworkNg",
  version  = "0.1.0",
  analyses = list(
    NetworkAnalysis         = NetworkAnalysis,
    BayesianNetworkAnalysis = BayesianNetworkAnalysis
  )
)

.onLoad <- function(libname, pkgname) {
  jaspNg::jasp_bind_package_metadata(asNamespace(pkgname), pkgname)
}
