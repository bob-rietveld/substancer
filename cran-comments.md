## New submission

This is the first submission of this package.

## Notes for the reviewer

* The examples of `send()`, `send_package()` and `sign_in()` are in \dontrun{} because they need an account on Substance, open a browser to sign in, and create something there. The example of `use_package_action()` runs, in `tempdir()`.
* `send()` runs the user's file in a separate R process (callr). The code that changes the global environment (R/controls.R, R/run.R) runs only in that process, never in the user's session.
* `send()` writes one small file, `_substance.yml`, next to the file that the user passes to it, to update the same document the next time. This is documented in `?send`. The sign-in is kept in `tools::R_user_dir("substancer", "config")`, and `sign_out()` removes it.
* `send_package()` and `use_package_action()` write in the folder of the package that the user passes to them, as usethis does: `_substance.yml`, a line in `.Rbuildignore`, and a workflow for GitHub Actions. This is what they are for, and nothing is written without a call. `send_package()` installs that package in a temporary library, which it removes.
* No test uses the internet.

## Test environments

GitHub Actions: Ubuntu and Windows with R release and R-devel, macOS with R release.
