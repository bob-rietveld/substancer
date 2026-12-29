# substancer 0.1.0

First version.

* `send()` turns a Quarto or R Markdown file into a document on Substance, publishes it, and updates it when you send it again.
* Settings in the file's `params` become sliders, choices and switches for readers.
* `data = TRUE` lets readers change and run the code in their own browser.
* Menu items for RStudio and Positron, and `knit: substancer::knit_and_send` for the Knit button.
* `send_package()` makes the website of an R package on your publication: a page for each help page with the results of its examples, the vignettes, the README and the news. It takes the theme of your publication and the logo of the package. With `how = "hosted"`, the website that pkgdown builds goes there instead.
* `use_package_action()` adds a workflow for GitHub Actions that updates that website after each push and each release. A run that hangs stops after an hour, and a newer push replaces it. Without GitHub, Substance updates a converted website when CRAN has a new version.
* Interactive tables, maps and charts (plotly and htmlwidgets such as DT, reactable and leaflet) come along with `send()` and `send_package()`, and work for readers. A ggplot becomes interactive with the chunk option `interactive: true`, if ggiraph is installed.
* Plots and charts are drawn in Substance's standard design, whose colours change along with those of your site or document. Colours and themes that your code chooses stay. For a ggplot this needs ggplot2 4.0 or later.
