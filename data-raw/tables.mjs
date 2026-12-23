// Writes the R code that this package shares with Substance: inst/tables.R, which
// makes tables of data frames and models so that a file sent from R looks the
// same, and inst/analyse.R, which finds what a piece of code reads and sets. Run
// it from this folder after src/lib/rTables.ts or src/lib/pipeline/rHelpers.ts
// changes, with a checkout of bob-rietveld/substance next to this repository:
//   ../../substance/node_modules/.bin/tsx tables.mjs
import { writeFileSync } from "node:fs";
import helpers from "../../substance/src/lib/pipeline/rHelpers.ts";
import tables from "../../substance/src/lib/rTables.ts";

const write = (name, from, code) =>
  writeFileSync(
    new URL(`../inst/${name}`, import.meta.url),
    `# Made by data-raw/tables.mjs from Substance's ${from}. Don't edit.\n${code}\n`
  );
write("tables.R", "src/lib/rTables.ts", tables.rTablesCode({ sinks: 1, on: true }));
write("analyse.R", "src/lib/pipeline/rHelpers.ts", helpers.R_PIPELINE_HELPERS);
