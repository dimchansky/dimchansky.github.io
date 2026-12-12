// Renders TeX formulas with KaTeX for the site build (site.hs, katexMath).
// stdin: formulas separated by NUL, each prefixed with "D" (display) or
// "I" (inline); stdout: the HTML for each, separated by NUL, in order.
// A formula KaTeX cannot parse comes out as its source in red, with the
// error in the tooltip, as the browser renderer used to show it.
"use strict";
const katex = require((process.env.KATEX_PATH || "/opt/katex") + "/dist/katex.js");

const chunks = [];
process.stdin.on("data", (c) => chunks.push(c));
process.stdin.on("end", () => {
  const input = Buffer.concat(chunks).toString("utf8");
  const items = input === "" ? [] : input.split("\0");
  const out = items.map((item) =>
    katex.renderToString(item.slice(1), {
      displayMode: item[0] === "D",
      throwOnError: false,
      output: "htmlAndMathml",
    })
  );
  process.stdout.write(out.join("\0"));
});
