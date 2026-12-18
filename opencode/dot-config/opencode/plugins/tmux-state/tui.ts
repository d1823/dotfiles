import { spawn } from "node:child_process"
import { homedir } from "node:os"
import { join } from "node:path"
import { createEffect, createRoot } from "solid-js"
import type { Plugin } from "@opencode/plugin/tui"

// Shared with Claude Code so both tools record the same tmux session metadata.
const script = join(homedir(), ".config/opencode/hooks/tmux-state.sh")

type State = "working" | "done" | "waiting"
type HookState = State | "workspace"

// Runs in the terminal rather than the shared server, because only the
// terminal knows its TMUX_PANE.
const plugin: Plugin.Definition = {
  id: "d1823.tmux-state",
  setup(context) {
    if (process.env.TMUX_PANE === undefined) return

    const fail = (message: string) =>
      context.ui.toast.show({ title: "tmux-state.sh", message, variant: "error" })

    const runHook = (state: HookState, event: object = {}) =>
      new Promise<void>((resolve) => {
        try {
          const child = spawn(script, [state], { stdio: ["pipe", "ignore", "pipe"] })
          let stderr = ""
          child.stderr.on("data", (chunk) => (stderr += chunk))
          child.on("error", (error) => {
            fail(error.message)
            resolve()
          })
          child.on("close", (code) => {
            if (code !== 0) fail(stderr.trim() || `exited with ${code}`)
            resolve()
          })
          child.stdin.end(JSON.stringify(event))
        } catch (error) {
          fail(error instanceof Error ? error.message : String(error))
          resolve()
        }
      })

    const shownSession = () => {
      const route = context.ui.router.current()
      return route.type === "session" ? context.data.session.get(route.sessionID) : undefined
    }

    let workspaceQueue = Promise.resolve()
    const queueWorkspace = (directory: string) => {
      workspaceQueue = workspaceQueue
        .then(() => runHook("workspace", { cwd: directory }))
        .catch((error) => fail(error instanceof Error ? error.message : String(error)))
    }
    const recordWorkspace = () => {
      const directory = shownSession()?.location?.directory
      if (directory !== undefined) queueWorkspace(directory)
    }

    const report = (state: State, event: object = {}) => {
      const directory = shownSession()?.location?.directory
      runHook(state, directory === undefined ? event : { ...event, cwd: directory })
    }

    // One server serves every terminal, so only the session this terminal shows counts.
    const shownRoot = () => {
      const route = context.ui.router.current()
      return route.type === "session" ? context.data.session.root(route.sessionID) : undefined
    }
    const inShownFamily = (sessionID: string) => context.data.session.root(sessionID) === shownRoot()

    // Subagent sessions finish while their parent still works.
    const finished = (event: { data: { sessionID: string } }) => {
      if (event.data.sessionID === shownRoot()) report("done")
    }

    const disposeRoute = createRoot((dispose) => {
      createEffect(() => {
        const route = context.ui.router.current()
        if (route.type === "session") recordWorkspace()
      })
      return dispose
    })

    const unsubscribe = [
      context.data.on("session.execution.started", (event) => {
        if (inShownFamily(event.data.sessionID)) report("working")
      }),
      context.data.on("session.execution.succeeded", finished),
      context.data.on("session.execution.failed", finished),
      context.data.on("session.execution.interrupted", finished),
      context.data.on("permission.asked", (event) => {
        if (!inShownFamily(event.data.sessionID)) return
        report("waiting", { message: event.data.message ?? `Asks to use ${event.data.action}` })
      }),
      context.data.on("form.created", (event) => {
        if (inShownFamily(event.data.form.sessionID)) report("waiting", { message: event.data.form.title })
      }),
      context.data.on("session.moved", (event) => {
        if (event.data.sessionID === shownRoot()) {
          queueWorkspace(event.data.location.directory)
        }
      }),
      context.data.on("tui.session.select", (event) => {
        if (inShownFamily(event.data.sessionID)) recordWorkspace()
      }),
    ]

    return () => {
      disposeRoute()
      unsubscribe.forEach((stop) => stop())
    }
  },
}

export default plugin
