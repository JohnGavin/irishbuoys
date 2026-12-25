# Runs the data pipeline for data-update.yml.
#
# One home for the tar_make() call, so the dry-run step (no secrets) and the
# live step (Gmail secrets) cannot drift apart. Whether mail may be sent is
# decided by the environment of the calling step, not by this script.
#
# Excluded from the data pipeline:
# - vignette_*: rendered separately by the workflow
# - qa_*: covr takes 50+ min; QA runs in R-CMD-check
# - pkgctx_*: builds a Rust tool from source (~20 min); dev-only
# - pkgdown_*: pkgdown::build_site() calls quarto render on all vignettes,
#   which fails in CI; vignettes are rendered explicitly in a later step

targets::tar_config_set(store = "_targets")
targets::tar_make(
  names = !tidyselect::starts_with("vignette_") &
    !tidyselect::starts_with("qa_") &
    !tidyselect::starts_with("pkgctx_") &
    !tidyselect::starts_with("pkgdown_")
)
