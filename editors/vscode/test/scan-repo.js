// Tokenizes every .stag and .stagi file of the repository (outside editors/)
// and every stag code block in docs/learn_stag.md, and fails if a token is
// invalid or a region (comment, string, quote, ...) is left open at the end:
// signs that the grammar drifted from the lexer.
const { execFileSync } = require("child_process");
const fs = require("fs");
const path = require("path");
const { extractDocBlocks } = require("./doc-blocks");
const { loadGrammar, tokenize } = require("./tokenize");

const repo = execFileSync("git", ["rev-parse", "--show-toplevel"], {
  cwd: __dirname,
  encoding: "utf8",
}).trim();

const files = execFileSync("git", ["ls-files", "--", "*.stag", "*.stagi"], {
  cwd: repo,
  encoding: "utf8",
})
  .split("\n")
  .filter((file) => file && !file.startsWith("editors/"));

const sources = [
  ...files.map((file) => ({
    name: file,
    lineOffset: 0,
    text: fs.readFileSync(path.join(repo, file), "utf8"),
  })),
  ...extractDocBlocks(repo, "docs/learn_stag.md"),
];

loadGrammar().then((grammar) => {
  let failures = 0;
  for (const { name, lineOffset, text } of sources) {
    const { lines, stack } = tokenize(grammar, text);
    lines.forEach((tokens, i) => {
      for (const t of tokens) {
        const invalid = t.scopes.find((s) => s.startsWith("invalid"));
        if (invalid) {
          failures++;
          console.log(
            `${name}:${lineOffset + i + 1}:${t.start}: ${invalid} ${JSON.stringify(t.text)}`,
          );
        }
      }
    });
    if (stack.depth !== 1) {
      failures++;
      const scopes = lines.at(-1).at(-1)?.scopes.slice(1).join(" ");
      console.log(`${name}: ends inside ${scopes}`);
    }
  }
  const stagiCount = files.filter((f) => f.endsWith(".stagi")).length;
  const docCount = sources.length - files.length;
  console.log(
    `${files.length} files (${stagiCount} .stagi) + ${docCount} doc blocks, ${failures} failure(s)`,
  );
  if (failures > 0 || files.length === 0 || stagiCount === 0 || docCount === 0) {
    process.exit(1);
  }
});
