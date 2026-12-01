# =============================================================
#  Optional local build of the static (shinylive) site.
#  Not needed for deployment — GitHub Actions does this for you.
#
#  Run from the project root:
#      source("build.R")
# =============================================================

if (!requireNamespace("shinylive", quietly = TRUE)) {
  install.packages("shinylive")
}

shinylive::export(appdir = "app", destdir = "docs")

cat("\nDone.\n",
    "Preview locally with:  httpuv::runStaticServer('docs')\n\n")
