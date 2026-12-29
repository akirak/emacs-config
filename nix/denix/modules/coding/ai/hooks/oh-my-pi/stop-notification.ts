// Copyright (C) 2026 Akira Komamura
// SPDX-License-Identifier: MIT
const notifyDesktop = @notifyDesktop@

type MessageBlock = {
  type?: string
  text?: string
}

type AssistantMessage = {
  content?: string | MessageBlock[]
}

type SessionStopEvent = {
  last_assistant_message?: AssistantMessage
}

type ExtensionAPI = {
  on(
    event: "session_stop",
    handler: (event: SessionStopEvent, ctx: { cwd: string }) => Promise<void>,
  ): void
  exec(command: string, args: string[], options?: { timeout?: number }): Promise<{ code: number }>
}

function extractText(message: AssistantMessage | undefined): string {
  if (!message) return "(no assistant message)"
  if (typeof message.content === "string") return message.content
  if (!Array.isArray(message.content)) return "(no assistant message)"
  const text = message.content
    .filter((block) => block.type === "text" && typeof block.text === "string")
    .map((block) => block.text)
    .join("\n")
  return text || "(no assistant message)"
}

export default function (pi: ExtensionAPI) {
  pi.on("session_stop", async (event, ctx) => {
    const message = [
      "From an agent running in: " + ctx.cwd,
      "",
      extractText(event.last_assistant_message),
    ].join("\n")
    await pi.exec(notifyDesktop, ["Stopped the oh-my-pi session", message], {
      timeout: 10000,
    })
  })
}
