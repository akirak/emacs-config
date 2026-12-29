{
  delib,
  lib,
  pkgs,
  host,
  ...
}:
let
  notifyDesktop = lib.getExe pkgs.notify-desktop;

  renderScript =
    name: path:
    pkgs.writeText name (
      lib.replaceStrings [ "@notifyDesktop@" ] [ (builtins.toJSON notifyDesktop) ] (
        builtins.readFile path
      )
    );

  script = renderScript "stop-notification.ts" ./codex/stop-notification.ts;

  stopNotification = pkgs.writeShellApplication {
    name = "stop-notification";
    text = ''
      exec ${lib.getExe pkgs.deno} run \
        --allow-run=${notifyDesktop} \
        ${script}
    '';
  };

  ompExtension = renderScript "omp-stop-notification.ts" ./oh-my-pi/stop-notification.ts;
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
