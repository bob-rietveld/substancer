// Writes inst/tables.R: the R code with which Substance makes tables of data
// frames and models, so that a file sent from R looks the same. Run it from
// this folder after src/lib/rTables.ts changes, with a checkout of
// bob-rietveld/substance next to this repository:
//   ../../substance/node_modules/.bin/tsx tables.mjs
import { writeFileSync } from "node:fs";
import tables from "../../substance/src/lib/rTables.ts";

const code = tables.rTablesCode({ sinks: 1, on: true });
writeFileSync(
  new URL("../inst/tables.R", import.meta.url),
  `# Made by data-raw/tables.mjs from Substance's src/lib/rTables.ts. Don't edit.\n${code}\n`
);
