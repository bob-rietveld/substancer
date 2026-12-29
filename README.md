# substancer <img src="man/figures/logo.svg" align="right" height="139" alt="The substancer logo: a dark drop in orange and yellow rings" />

Send a Quarto or R Markdown file to [Substance](https://substance.page) from RStudio, Positron or any R session.

R runs on your own computer. Your data files stay there, unless you let readers use them: Substance gets the text, the code, and the tables, plots and values the code gives.

## Install

```r
# install.packages("pak")
pak::pak("bob-rietveld/substancer")
```

## Sign In

```r
# sign in it opens an authentication window
sign_in()
```

## Use

```r
library(substancer)

send("report.qmd")                   # a private draft
send("report.qmd", publish = TRUE)   # an article everyone can read
```

There is a [short guide](https://substance.page/r) too.

The first time, your browser opens and asks whether R may write and publish documents as you. Then the file runs in a fresh R session, and a private draft opens in Substance. Nobody else sees it until you share or publish it. To publish, set up your publication in Substance once, under Settings, Publishing.

### From the menu

Two menu items send the file you have open, and save it first: **Send draft to Substance** and **Publish to Substance**, which asks before it publishes.

- RStudio: open **Addins** in the toolbar. **Tools > Modify Keyboard Shortcuts** gives them keys.
- Positron: open the Command Palette and run **R: Run RStudio Addin**.

For R Markdown files, RStudio's Knit button can send too. Run `substancer::sign_in()` once, and put this at the top of the file:

```yaml
knit: substancer::knit_and_send
```

## Sending a file again

This updates the same document. `send()` remembers it in `_substance.yml` next to the file; keep that with your file. An article keeps its address.

Your file stays the original. If someone changed the text in Substance since you last sent it, `send()` stops and says so. `overwrite = TRUE` replaces their changes, and the document's history keeps them.

If the document was imported from GitHub or committed to it, its text comes from there. `send()` then adds only the results, for the code that is the same.

## What the top of the file can say

```yaml
title: Fuel use
subtitle: What cars need     # or description
slug: fuel-use               # the end of the address; otherwise the file's name
image: cover.png             # the cover
execute:
  echo: false                # readers don't see the code
```

`echo: false` and `include: false` on one chunk hide the code of that chunk. If you hide the code in Substance's Publish tab, it stays hidden. If you let readers run the code there, they can see all of it.

## Sliders and other controls

A setting with an `input` becomes a control that readers can move:

```yaml
params:
  rate: {value: 5, input: slider, min: 1, max: 10, step: 1, label: Rate in percent}
  region: {value: North, input: select, choices: [North, South]}   # or radio
  bars: {value: true, input: checkbox}
```

Your code reads it as `params$rate`, in chunks and in the text. When you publish, `send()` works out what every position gives, on your computer, so readers need no R. It runs only the code that depends on the control.

An article can have 200 positions, and 100 for controls that change the same results: two sliders with 10 steps that both change one plot are 100. A control can't decide which chunks run (`eval`).

## Letting readers run your code

```r
send("report.qmd", publish = TRUE, data = TRUE)
```

Readers can now change the code of the article and run it in their own browser. The files your code reads go along: `send()` finds them, shows them with their sizes, and asks before anything goes. In a script, name them instead, as your code writes them: `data = c("data/sales.csv", "helpers.R")`.

- Everyone who can read the article can download the files, and sees all of its code, also chunks with `echo: false`.
- The files can be 25 MB together, and 20 MB each. Your code has to name them from the document's folder, such as `data/sales.csv`.
- `send()` says which packages R in a browser doesn't have.
- To take the files back, publish without `data`, or remove a file in the document's Data tab. Copies that readers downloaded stay with them.

## The website of an R package

```r
substancer::send_package()        # in the folder of the package
```

This makes a website of the package on your publication: a page for each help page with the results of its examples, the vignettes, the README and the news. It has the theme of your publication, the logo in `man/figures`, a search, and examples that readers can change and run in their own browser. The groups in `_pkgdown.yml` count here too.

Do you have a pkgdown website that you want to keep? `send_package(how = "hosted")` builds it and puts it there, with its own layout. You can go from one to the other later, at the same address.

A version such as 1.2.0 is a release. One such as 1.2.0.9000 is in development, and is under `/dev` once there is a release.

Vignettes become articles. [This one](https://bob-rietveld.substance.page/substancer/articles/interactive-results) has charts, tables and a map that readers can use, and code they can run.

To update it from GitHub after each push to the main branch and each release:

```r
substancer::use_package_action()
```

It writes `.github/workflows/substance.yaml`, and tells you where to make a key and where to put it.

Not on GitHub? For a converted website, Substance looks at CRAN every day, and updates the website when a new version of your package is there. You can turn that off in Substance, under Settings, Publishing, R packages.

## What is sent

- The file, the files it includes, its bibliography and the images it shows.
- What the R code prints and plots, and the values of `` `r x` `` in the text. A table your code prints is part of that, so print only what readers may see.
- For a file in a repository on GitHub: the names of the repository and the file, to find the document that was imported from it.

- For a package: what is in its help pages, vignettes, README and news, its name, version, license and authors (not their addresses), its logo, and for a package without compiled code the installed package, so that readers can run its examples.

Data files that the code reads are sent only with `data`. If you change R code in Substance and run it there, add the data to the document there first.

Interactive tables, maps and charts come along and work for readers: DT, reactable, leaflet, plotly and other htmlwidgets of up to 6 MB. Plots over 10 MB don't. Code in other languages is shown, not run.

## Without a browser

On RStudio Server and Posit Workbench, `sign_in()` gives you a code to confirm in the browser. For scripts, make an API key in Substance under Settings, Agents, and set it as `SUBSTANCE_API_KEY`. A key can publish only if you let agents publish there.

## Development

`inst/tables.R`, `inst/style.R` and `inst/analyse.R` come from the Substance repository; `data-raw/tables.mjs` makes them. To try the package against a local Substance, set `SUBSTANCE_URL` to the address of its HTTP actions, such as `http://127.0.0.1:3211`.
