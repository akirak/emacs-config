{
  delib,
  lib,
  pkgs,
  host,
  ...
}:
let
  script = pkgs.writeText "stop-notification.ts" ''
    type StopPayload = {
      cwd: string
      hook_event_name: "Stop"
      last_assistant_message: string | null
    }

    const payload: StopPayload = await new Response(Deno.stdin.readable).json()
    const message = [
      `From an agent running in: ''${payload.cwd}`,
      "",
      payload.last_assistant_message ?? "(no assistant message)",
    ].join("\n")

    const command = new Deno.Command(${builtins.toJSON (lib.getExe pkgs.notify-desktop)}, {
      args: ["Stopped the codex session", message],
    })
    const status = await command.spawn().status
    Deno.exit(status.code)
  '';

  stopNotification = pkgs.writeShellApplication {
    name = "stop-notification";
    text = ''
      exec ${lib.getExe pkgs.deno} run \
        --allow-run=${lib.getExe pkgs.notify-desktop} \
        ${script}
    '';
  };

  ompExtension = pkgs.writeText "omp-stop-notification.ts" ''
    const notifyDesktop = ${builtins.toJSON (lib.getExe pkgs.notify-desktop)}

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
  '';
in
delib.module {
  name = "agent-hooks.stop-notification";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.guiFeatured;
    };

  myconfig.ifEnabled = {
    codex.hooks.Stop = [
      {
        hooks = [
          {
            type = "command";
            async = true;
            timeout = 10;
            command = lib.getExe stopNotification;
          }
        ];
      }
    ];

    oh-my-pi.extensions."stop-notification.ts".source = ompExtension;
  };
}
