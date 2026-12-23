# substancer

Send a Quarto or R Markdown file to [Substance](https://substance.page) from RStudio, Positron or any R session.

R runs on your own computer. Your data files stay there: Substance gets the text, the code, and the tables, plots and values the code gives.

## Install

```r
# install.packages("pak")
pak::pak("bob-rietveld/substancer")
```

## Use

```r
library(substancer)

send("report.qmd")
```

The first time, your browser opens and asks whether R may write documents as you. Then the file runs in a fresh R session, and a private draft opens in Substance. Nobody else sees it until you share or publish it.

Sending a file again makes another document. Updating one, and publishing from R, come next.

## What is sent

- The file, the files it includes, its bibliography and the images it shows.
- What the R code prints and plots, and the values of `` `r x` `` in the text. A table your code prints is part of that, so print only what readers may see.

Data files that the code reads are never sent. So if you change R code in Substance and run it there, add the data to the document first.

Interactive widgets (htmlwidgets) and plots over 10 MB are not supported yet. Code in other languages is shown, not run.

## Without a browser

On RStudio Server and Posit Workbench, `sign_in()` gives you a code to confirm in the browser. For scripts, make an API key in Substance under Settings, Agents, and set it as `SUBSTANCE_API_KEY`.

## Development

`inst/tables.R` comes from the Substance repository; `data-raw/tables.mjs` makes it. To try the package against a local Substance, set `SUBSTANCE_URL` to the address of its HTTP actions, such as `http://127.0.0.1:3211`.
