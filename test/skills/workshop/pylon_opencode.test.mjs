import assert from "node:assert/strict"
import test from "node:test"
import plugin, { insertWorkshop } from "../../../skills/workshop/scripts/pylon-opencode.js"

const prefix = "# Demo\n\ndemo is a workshop. Follow the global `workshop` skill."
const context = "BEGIN_WORKSHOP version\n# Workshop $& $1\nEND_WORKSHOP"
const entry = { root: "/repo", prefix, context }
const prefs = "Instructions from: /policy/preferences.md\nGlobal preferences\n\n\n"
const sub = "Instructions from: /repo/sub/AGENTS.md\nSubdirectory instructions\n\n"
const root = "Instructions from: /repo/AGENTS.md\n" + prefix

function part(rules) {
  const instructions = [{ key: "core/instructions", text: rules }]
  return { type: "text", text: "Tools\n" + rules + "\nDate", metadata: { experimental: { instructions } } }
}

test("only registers for regular requests", async () => {
  const hooks = []
  await plugin.setup({ session: { hook: event => hooks.push(event) } })
  assert.deepEqual(hooks, ["context"])
})

test("inserts once after preferences, ahead of nested paths, without touching metadata", () => {
  const target = part(prefs + sub + root)
  insertWorkshop([{ type: "text", text: "Other" }, target], entry, prefs)
  assert.deepEqual(target, { ...part(prefs + sub + root),
    text: "Tools\n" + prefs + context + "\n\n" + sub + root + "\nDate" })
})

test("appends once without metadata when the preferences boundary is lost", () => {
  for (const before of [sub, prefs + sub, ""]) {
    const original = { type: "text", text: before + root }
    const system = [structuredClone(original)]
    insertWorkshop(system, entry, "new preferences")
    assert.deepEqual(system, [original, { type: "text", text: context }])
  }
})

test("skips stale or ambiguous native instructions and preserves other plugins' edits", () => {
  const plain = root.replace(prefix, "Ordinary repository")
  const example = root.replace(prefix, "Example\n```\n" + prefix + "\n```")
  for (const system of [[part(sub)], [part(sub + prefix + "\n\n" + plain)], [part(example)],
                        [part(root), part(root)], [part(root + "\n\n" + root)],
                        [{ ...part(root), text: "Another plugin's text" }]]) {
    const original = structuredClone(system)
    insertWorkshop(system, entry, prefs)
    assert.deepEqual(system, original)
  }
})
