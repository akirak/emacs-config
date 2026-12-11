{
  delib,
  pkgs,
  lib,
  host,
  ...
}:
delib.module {
  name = "pstack";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.codingFeatured;

      src = pathOption pkgs.agent-plugins.pstack-claude;

      claude = {
        enable = boolOption true;
      };

      omp = {
        enable = boolOption true;
      };

      pi = {
        enable = boolOption true;
      };
    };

  myconfig.ifEnabled =
    { cfg, ... }:
    let
      pluginDir = cfg.src + "/plugins/pstack";
      skillsDir = pluginDir + "/skills";
    in
    {
      pi = lib.mkIf cfg.pi.enable {
        extensions.pstack.source = cfg.src;
        skills.pstack.source = skillsDir;
      };

      # The package manifest in the plugin directory declares the OMP
      # extension, which adds the routing instruction before each main-agent
      # turn.
      oh-my-pi = lib.mkIf cfg.omp.enable {
        extensions.pstack.source = pluginDir;
      };
    };

  home.ifEnabled =
    { cfg, ... }:
    let
      skillsDir = cfg.src + "/plugins/pstack/skills";

      skills = lib.filterAttrs (_name: type: type == "directory") (builtins.readDir skillsDir);

      # Unlike Pi, which discovers skills recursively, Claude Code and OMP only
      # look one level below their skills directory. So install the skills in
      # the shared skills tree one by one.
      skillRoots =
        lib.optional cfg.claude.enable ".claude/skills" ++ lib.optional cfg.omp.enable ".omp/agent/skills";
    in
    {
      home.file = lib.listToAttrs (
        lib.concatMap (
          root:
          lib.mapAttrsToList (
            name: _type:
            lib.nameValuePair "${root}/${name}" {
              source = skillsDir + "/${name}";
            }
          ) skills
        ) skillRoots
      );
    };
}
