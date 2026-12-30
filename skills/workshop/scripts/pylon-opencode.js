// OpenCode rebuilds system context on each request. Leave summaries to session-notes.
import { execFile } from "node:child_process"
import { readFile, realpath } from "node:fs/promises"
import os from "node:os"
import path from "node:path"
import { promisify } from "node:util"

const run = promisify(execFile)
const policy = "/run/box-agent-policy/current"
const script = path.join(os.homedir(), ".agents/skills/workshop/scripts/workshop_context.py")
const heading = "Instructions from: "

async function preferences() {
  try {
    const file = await realpath(policy + "/preferences.md")
    return heading + file + "\n" + await readFile(file, "utf8") + "\n\n"
  } catch {
    return ""
  }
}

function unique(text, block) {
  const i = text.indexOf(block)
  return i === text.lastIndexOf(block) ? i : -1
}

export function insertWorkshop(system, { root, prefix, context }, prefs) {
  // The client can retain earlier instructions. Check the current root
  // declaration against the outgoing text, even when metadata is missing.
  const header = heading + root + "/AGENTS.md\n"
  const parts = system.filter(p => p.type === "text" && p.text.includes(header))
  if (parts.length !== 1) return
  const part = parts[0]
  const start = unique(part.text, header)
  if (start < 0 || !part.text.startsWith(header + prefix, start)) return
  const next = part.text[start + header.length + prefix.length]
  if (next && !/\s/.test(next)) return

  // Global preferences precede subdirectory and root rules in OpenCode
  // 2.5.1. If we cannot locate that boundary, preserve the original text.
  const boundary = prefs ? unique(part.text, prefs + heading) : -1
  if (boundary < 0 || boundary + prefs.length > start) {
    system.push({ type: "text", text: context })
    return
  }
  const at = boundary + prefs.length
  part.text = part.text.slice(0, at) + context + "\n\n" + part.text.slice(at)
}

export default {
  id: "pylon-workshop",
  async setup(api) {
    await api.session.hook("context", async ctx => {
      const cwd = api.location.project.directory
      try {
        const { stdout } = await run("/usr/bin/python3", ["-I", script, "--opencode"],
                                     { cwd, timeout: 5000 })
        if (stdout) insertWorkshop(ctx.system, JSON.parse(stdout), await preferences())
      } catch {
        // A removed or broken adapter must not prevent ordinary requests.
      }
    })
  },
}
