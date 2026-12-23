## New submission

This is the first submission of this package.

## Notes for the reviewer

* The examples are in \dontrun{} because they need an account on Substance, open a browser to sign in, and create a document there.
* `send()` runs the user's file in a separate R process (callr). The code that changes the global environment (R/controls.R, R/run.R) runs only in that process, never in the user's session.
* `send()` writes one small file, `_substance.yml`, next to the file that the user passes to it, to update the same document the next time. This is documented in `?send`. The sign-in is kept in `tools::R_user_dir("substancer", "config")`, and `sign_out()` removes it.
* No test uses the internet.

## Test environments

GitHub Actions: Ubuntu and Windows with R release and R-devel, macOS with R release.
