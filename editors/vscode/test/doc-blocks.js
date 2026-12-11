// Extracts fenced stag code blocks from a markdown document (such as
// docs/learn_stag.md): ```stag, ```stag modes, ```stag-error,
// ```stag-error modes, and the .stag / .stagi files of ```stag-project blocks.
// Matches lib/driver/doc_blocks/doc_blocks.ml.
const fs = require("fs");
const path = require("path");

function kindOfInfo(info, relPath, line) {
  const tokens = info.trim().split(/\s+/).filter(Boolean);
  if (tokens.length === 0) return null;
  if (tokens.length === 1 && tokens[0] === "stag") return "program";
  if (tokens.length === 2 && tokens[0] === "stag" && tokens[1] === "modes") {
    return "program";
  }
  if (tokens.length === 1 && tokens[0] === "stag-error") return "error";
  if (
    tokens.length === 2 &&
    tokens[0] === "stag-error" &&
    tokens[1] === "modes"
  ) {
    return "error";
  }
  if (tokens.length === 1 && tokens[0] === "stag-project") return "project";
  if (tokens[0].startsWith("stag")) {
    throw new Error(`${relPath}:${line}: unknown code block \`\`\`${info}`);
  }
  return null;
}

function extractDocBlocks(repo, relPath) {
  const fullPath = path.join(repo, relPath);
  if (!fs.existsSync(fullPath)) return [];
  const lines = fs.readFileSync(fullPath, "utf8").split(/\r?\n/);
  const blocks = [];
  for (let i = 0; i < lines.length; i++) {
    const open = lines[i].match(/^```(.*)$/);
    if (!open) continue;
    const info = open[1].trim();
    const fenceLine = i + 1; // 1-based line number of opening fence
    const startLine = i + 2; // 1-based line number of first line inside fence
    const body = [];
    i++;
    while (i < lines.length && !/^```\s*$/.test(lines[i])) {
      body.push(lines[i]);
      i++;
    }
    if (i >= lines.length) {
      throw new Error(`${relPath}:${fenceLine}: unclosed \`\`\`${info} fence`);
    }
    const kind = kindOfInfo(info, relPath, fenceLine);
    if (!kind) continue;
    if (kind === "project") {
      let currentPath = null;
      let currentStart = startLine;
      let currentLines = [];
      const flush = () => {
        if (currentPath && /\.(stag|stagi)$/.test(currentPath)) {
          blocks.push({
            name: `${relPath} (${currentPath})`,
            lineOffset: currentStart - 1,
            text: currentLines.join("\n"),
          });
        }
      };
      body.forEach((line, idx) => {
        const header = line.match(/^-- (.+)$/);
        if (header) {
          flush();
          currentPath = header[1].trim();
          currentStart = startLine + idx + 1;
          currentLines = [];
        } else {
          currentLines.push(line);
        }
      });
      flush();
    } else {
      blocks.push({
        name: `${relPath}:${fenceLine}`,
        lineOffset: startLine - 1,
        text: body.join("\n"),
      });
    }
  }
  return blocks;
}

module.exports = { extractDocBlocks };
