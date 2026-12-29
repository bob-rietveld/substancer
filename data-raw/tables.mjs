// Writes the R code that this package shares with Substance: inst/tables.R, which
// makes tables of data frames and models so that a file sent from R looks the
// same, inst/style.R, which draws plots and charts in Substance's standard design,
// and inst/analyse.R, which finds what a piece of code reads and sets. Run it from
// this folder after src/lib/rTables.ts, src/lib/rStyle.ts, convex/docStyleConfig.ts
// or src/lib/pipeline/rHelpers.ts changes, with a checkout of bob-rietveld/substance next to this repository:
//   ../../substance/node_modules/.bin/tsx tables.mjs
import { writeFileSync } from "node:fs";
import styles from "../../substance/convex/docStyleConfig.ts";
import helpers from "../../substance/src/lib/pipeline/rHelpers.ts";
import plots from "../../substance/src/lib/plotSvg.ts";
import look from "../../substance/src/lib/rStyle.ts";
import tables from "../../substance/src/lib/rTables.ts";

const write = (name, from, code) =>
  writeFileSync(
    new URL(`../inst/${name}`, import.meta.url),
    `# Made by data-raw/tables.mjs from Substance's ${from}. Don't edit.\n${code}\n`
  );
write("tables.R", "src/lib/rTables.ts", tables.rTablesCode({ sinks: 1, on: true }));
write("analyse.R", "src/lib/pipeline/rHelpers.ts", helpers.R_PIPELINE_HELPERS);

// The design that the server says a chart came in (convex/sentWidget.ts), and
// that of the site takes the place of when it is shown. A plot says so itself: the
// options are what to write in its file, and what it is drawn on.
const style = styles.resolveStyle(styles.DEFAULT_DOC_STYLE, "light");
const mark = plots.markPlot("<svg>", style).slice("<svg>".length);
write(
  "style.R",
  "src/lib/rStyle.ts",
  `${look.rStyleCode(style, "r")}
options(substancer.paper = ${JSON.stringify(style.colors.paper)}, substancer.mark = ${JSON.stringify(mark)})`
);
