#' Update the website of a package from GitHub
#'
#' Adds a workflow for GitHub Actions to a package. It runs [send_package()] after each
#' push to the main branch and after each release, so the version in development
#' and the released one are always online. Pull requests don't change the website.
#'
#' It needs a key of your Substance account: make one under Settings, Advanced, Keys on
#' Substance, let agents publish under Settings, AI, Permissions, and add it to the repository on GitHub as a secret named
#' `SUBSTANCE_API_KEY`. The function shows the address where you do that.
#'
#' @inheritParams send_package
#' @return The path of the workflow, invisibly.
#' @seealso [send_package()] for what is sent.
#' @export
#' @examples
#' package <- file.path(tempdir(), "mypackage")
#' dir.create(package)
#' writeLines(c("Package: mypackage", "Version: 0.0.1", "Title: Mine"),
#'            file.path(package, "DESCRIPTION"))
#' use_package_action(package)
#' unlink(package, recursive = TRUE)
use_package_action <- function(path = ".", how = NULL) {
  about <- about_package(path)
  how <- chosen_way(about$dir, how, NULL)
  file <- file.path(about$dir, ".github", "workflows", "substance.yaml")
  text <- package_workflow(how)
  if (file.exists(file) && !identical(trimws(normal_lines(read_text(file))), trimws(text)) &&
      !grepl(MADE_HERE, read_text(file), fixed = TRUE)) {
    cli::cli_abort(c(
      "There is another {.file .github/workflows/substance.yaml} already.",
      "i" = "Rename or delete it first."
    ), call = NULL)
  }
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  write_utf8(text, file)
  ignore_in_build(about$dir, "^\\.github$")
  save_way(about$dir, how)
  secrets <- if (!is.null(about$source) && grepl("^https?://github\\.com/", about$source)) {
    paste0(about$source, "/settings/secrets/actions/new")
  }
  cli::cli_inform(c(
    "v" = "Wrote {.file .github/workflows/substance.yaml}.",
    "*" = "Make a key at {.url https://app.substance.page/settings#advanced/keys}, and let agents publish.",
    "*" = if (is.null(secrets)) "Add it to the repository on GitHub, under Settings, Secrets and variables, Actions, as {.field SUBSTANCE_API_KEY}."
          else "Add it at {.url {secrets}} as {.field SUBSTANCE_API_KEY}.",
    "*" = "Commit the workflow and {.file _substance.yml}, and push."
  ))
  invisible(file)
}

MADE_HERE <- "# Made by substancer::use_package_action()"

package_workflow <- function(how) {
  paste(c(
    paste0(MADE_HERE, "."),
    "# Updates the website of this package on Substance.",
    "name: Package website",
    "on:",
    "  push:",
    "    branches: [main, master]",
    "  release:",
    "    types: [published]",
    "  workflow_dispatch:",
    "permissions:",
    "  contents: read",
    "# A newer push stops the older run, so the last one sent is the newest. The",
    "# website stays as it was until a run has sent everything.",
    "concurrency:",
    "  group: package-website-${{ github.ref }}",
    "  cancel-in-progress: true",
    "jobs:",
    "  website:",
    "    runs-on: ubuntu-latest",
    "    # GitHub's own limit is six hours. Raise it if the vignettes take longer.",
    "    timeout-minutes: 60",
    "    steps:",
    "      - uses: actions/checkout@v4",
    if (how == "hosted") "      - uses: r-lib/actions/setup-pandoc@v2",
    "      - uses: r-lib/actions/setup-r@v2",
    "        with:",
    "          use-public-rspm: true",
    "      - uses: r-lib/actions/setup-r-dependencies@v2",
    "        with:",
    "          extra-packages: |",
    "            github::bob-rietveld/substancer",
    if (how == "hosted") "            any::pkgdown",
    if (how == "hosted") "            local::.",
    "          needs: website",
    "      - name: Send it to Substance",
    sprintf("        run: substancer::send_package(how = \"%s\")", how),
    "        shell: Rscript {0}",
    "        env:",
    "          SUBSTANCE_API_KEY: ${{ secrets.SUBSTANCE_API_KEY }}",
    ""
  ), collapse = "\n")
}
