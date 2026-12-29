// Copyright (C) 2026 Akira Komamura
// SPDX-License-Identifier: MIT
type StopPayload = {
  cwd: string
  hook_event_name: "Stop"
  last_assistant_message: string | null
}

const payload: StopPayload = await new Response(Deno.stdin.readable).json()
const message = [
  `From an agent running in: ${payload.cwd}`,
  "",
  payload.last_assistant_message ?? "(no assistant message)",
].join("\n")

const command = new Deno.Command(@notifyDesktop@, {
  args: ["Stopped the codex session", message],
})
const status = await command.spawn().status
Deno.exit(status.code)
