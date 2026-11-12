# Release a new version of the feature table.
#
# Every import is stored unchanged as an
# immutable pin version in `inst/board` together with a semantic version
# label, release notes and its SHA-256, and is then selectable in the app.
#
# Usage (from the package root):
#   Rscript data-raw/import_features.R <path/to/features.csv> <version> "<notes>"
#
# Bump the version following semver:
#   major - columns renamed/removed or metric definitions changed
#   minor - samples or drugs added
#   patch - corrections of individual values or metadata

args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3) {
  stop(
    "Usage: Rscript data-raw/import_features.R <file> <version> <notes>",
    call. = FALSE
  )
}

pkgload::load_all(quiet = TRUE)
board <- board_features("inst/board")
import_features(
  args[[1]],
  version = args[[2]],
  notes = args[[3]],
  board = board
)
print(list_feature_versions(board))
