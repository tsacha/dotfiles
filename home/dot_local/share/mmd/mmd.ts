import { renderMermaidASCII } from "beautiful-mermaid";
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const usage = `usage: mmd [--place auto|inline|split|tab] [FILE]

Draw a Mermaid diagram as text. Reads FILE, or stdin without one.

  auto    print it when it fits this terminal, otherwise show it in a Rex pane (default)
  inline  always print it
  split   show it in a pane beside this one, or below it when too wide
  tab     show it in a new Rex tab

MMD_PLACE sets the default. Outside Rex the diagram is always printed.`;

// The agent's reply indents code blocks, so a diagram as wide as the pane wraps.
const INLINE_MARGIN = 4;
// Columns the agent pane keeps when the viewer opens to its right.
const MIN_AGENT_COLUMNS = 60;
// Cells the border between two panes takes from them.
const BORDER_CELLS = 3;

type Place = "auto" | "inline" | "split" | "tab";
const places: Place[] = ["auto", "inline", "split", "tab"];

function parseArgs(argv: string[]): { place: Place; file?: string } {
  let place = (process.env.MMD_PLACE || "auto") as Place;
  let file: string | undefined;
  for (let i = 0; i < argv.length; i++) {
    const arg = argv[i];
    if (arg === "-h" || arg === "--help") {
      console.log(usage);
      process.exit(0);
    } else if (arg === "--place") {
      place = argv[++i] as Place;
    } else if (arg.startsWith("--place=")) {
      place = arg.slice("--place=".length) as Place;
    } else if (!file && !arg.startsWith("-")) {
      file = arg;
    } else {
      fail(`unexpected argument: ${arg}`);
    }
  }
  if (!places.includes(place)) fail(`unknown place: ${place}`);
  return { place, file };
}

function fail(message: string): never {
  console.error(`mmd: ${message}\n\n${usage}`);
  process.exit(2);
}

function rex(...args: string[]): string {
  const result = Bun.spawnSync(["rex", ...args], { stderr: "pipe" });
  if (!result.success) {
    throw new Error(`rex ${args.join(" ")}: ${result.stderr.toString().trim()}`);
  }
  return result.stdout.toString();
}

function openViewer(block: string, place: Place, text: string, width: number, height: number): string {
  const dir = join(tmpdir(), "mmd");
  mkdirSync(dir, { recursive: true });
  const file = join(dir, `${Date.now()}.txt`);
  writeFileSync(file, text + "\n");

  // One viewer per agent pane: the previous diagram is replaced, not stacked.
  const stateFile = join(dir, `${block.replace(/\W/g, "_")}.viewer`);
  if (existsSync(stateFile)) {
    try {
      rex("block", "close", readFileSync(stateFile, "utf8").trim());
    } catch {
      // The user already closed it.
    }
  }

  const { columns, rows } = JSON.parse(rex("block", "call", "-b", block, "size"));
  const viewer = ["--shell=none", "--", "less", "-RS", file];
  let where: string;
  let viewerBlock: string;
  const viewerColumns = width + BORDER_CELLS;
  const viewerRows = height + BORDER_CELLS;
  if (place !== "tab" && columns - viewerColumns >= MIN_AGENT_COLUMNS) {
    where = "in a pane on the right";
    viewerBlock = split(block, "right", 1 - viewerColumns / columns, viewer);
  } else if (place !== "tab" && width <= columns) {
    where = "in a pane below";
    viewerBlock = split(block, "below", 1 - Math.min(0.6, Math.max(0.2, viewerRows / rows)), viewer);
  } else {
    where = "in a new tab";
    viewerBlock = JSON.parse(rex("window", "new", "Diagram", "--json", ...viewer)).block_ids[0];
  }
  writeFileSync(stateFile, viewerBlock);
  return `mmd: ${width}x${height} diagram shown ${where} (${viewerBlock}); q closes it.`;
}

type LayoutNode = {
  block_id?: string;
  split?: { split_id: string; direction: string; ratio: number; before: LayoutNode; after: LayoutNode };
};
type Border = { direction: string; ratio: number; before: string; after: string };

function firstBlock(node: LayoutNode): string {
  return node.block_id ?? firstBlock(node.split!.before);
}

function windowBorders(sessionId: string, block: string): Map<string, Border> {
  const view = JSON.parse(rex("session", "inspect", sessionId, "--json"));
  const borders = new Map<string, Border>();
  const walk = (node: LayoutNode): boolean => {
    if (node.block_id) return node.block_id === block;
    const { split_id, direction, ratio, before, after } = node.split!;
    const inBefore = walk(before);
    const inAfter = walk(after);
    // A border is named by one block on each side; the first block of each
    // subtree has this split as its nearest common ancestor.
    borders.set(split_id, { direction, ratio, before: firstBlock(before), after: firstBlock(after) });
    return inBefore || inAfter;
  };
  for (const window of view.windows) {
    for (const layer of window.layers) {
      borders.clear();
      if (walk(layer.layout)) return new Map(borders);
    }
  }
  return new Map();
}

function resizeBorder(sessionId: string, border: Border) {
  rex("api", "call", "session.resize_pane", JSON.stringify({
    session_id: sessionId,
    direction: border.direction,
    before_block_id: border.before,
    after_block_id: border.after,
    ratio: border.ratio,
  }));
}

// Rex evens out panes that sit side by side when a split is added, and
// `rex split --ratio` leaves the new split at 50% (both seen on 1.0.2-preview.1).
// The other borders of the window are put back where they were, then the new
// one is moved so the agent pane keeps agentShare of its space.
function split(block: string, side: "right" | "below", agentShare: number, viewer: string[]): string {
  const sessionId: string = JSON.parse(rex("block", "inspect", block, "--json")).session_id;
  const before = windowBorders(sessionId, block);
  const created = JSON.parse(rex("split", "-b", block, `--split=${side}`, "--focus=false", "--label=diagram", "--json", ...viewer));
  const viewerBlock: string = created.block_ids[0];
  for (const [splitId, border] of windowBorders(sessionId, block)) {
    const old = before.get(splitId);
    if (old && old.ratio !== border.ratio) resizeBorder(sessionId, old);
  }
  resizeBorder(sessionId, {
    direction: side === "right" ? "horizontal" : "vertical",
    ratio: agentShare,
    before: block,
    after: viewerBlock,
  });
  return viewerBlock;
}

const { place, file } = parseArgs(process.argv.slice(2));
const source = file ? readFileSync(file, "utf8") : await Bun.stdin.text();
let rendered: string;
try {
  rendered = renderMermaidASCII(source, { paddingX: 2, colorMode: "none" });
} catch (error) {
  console.error(`mmd: ${(error as Error).message}`);
  process.exit(1);
}
const text = rendered
  .split("\n")
  .map((line) => line.trimEnd())
  .join("\n")
  .trimEnd();
const lines = text.split("\n");
const width = Math.max(...lines.map((line) => Bun.stringWidth(line)));
const block = process.env.REX_BLOCK;

if (!block || place === "inline") {
  console.log(text);
} else if (place === "auto") {
  const { columns } = JSON.parse(rex("block", "call", "-b", block, "size"));
  console.log(width <= columns - INLINE_MARGIN ? text : openViewer(block, "split", text, width, lines.length));
} else {
  console.log(openViewer(block, place, text, width, lines.length));
}
