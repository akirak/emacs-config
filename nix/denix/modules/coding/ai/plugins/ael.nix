{
  delib,
  pkgs,
  host,
  ...
}:
let
  manifest = pkgs.writeText "plugin.json" (
    builtins.toJSON {
      name = "ael";
      description = "Agentic Engineering Language (AEL) skills";
    }
  );

  plugin = pkgs.runCommand "ael-plugin" { } ''
    mkdir -p $out/.claude-plugin $out/skills
    cp ${manifest} $out/.claude-plugin/plugin.json
    cp -r --no-preserve=mode ${pkgs.ael-skills}/* $out/skills/
  '';
in
delib.module {
  name = "agent-plugins.ael";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.codingFeatured;

      src = pathOption "${plugin}";
    };

  myconfig.ifEnabled =
    { cfg, ... }:
    {
      ael.enable = true;

      agent-plugins.sources.ael = {
        path = cfg.src;
        default = false;
      };
    };
}
