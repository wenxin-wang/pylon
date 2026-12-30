// OpenCode v2 builds a fresh system prompt for each request, including summaries.
import { execFile } from "node:child_process"
import os from "node:os"
import path from "node:path"
import { promisify } from "node:util"

const run = promisify(execFile)
const skills = path.join(os.homedir(), ".agents/skills")

async function read(script, args, options) {
  try {
    const { stdout } = await run("/usr/bin/python3", ["-I", skills + "/" + script, ...args],
                                 { timeout: 5000, ...options })
    return stdout.trim()
  } catch (error) {
    return error.stdout?.trim() || "! Failed to load " + script
  }
}

export default {
  id: "pylon-session-notes",
  async setup(api) {
    for (const event of ["context", "compaction"]) {
      await api.session.hook(event, async ctx => {
        const cwd = api.location.project.directory
        const [notes, index] = await Promise.all([
          read("session-notes/scripts/session_notes.py", ["--start", "opencode"],
               { cwd, env: { ...process.env, OPENCODE_SESSION_ID: ctx.sessionID || "" } }),
          read("workshop/scripts/llm_wiki_index.py", [], { cwd }),
        ])
        ctx.system.push({ type: "text", text: [notes, index].filter(Boolean).join("\n") })
      })
    }
  },
}
