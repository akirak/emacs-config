# SPDX-License-Identifier: MIT
{
  delib,
  pkgs,
  host,
  ...
}:
let
  source = pkgs.agent-plugins.security-audit-skill;

  manifest = pkgs.writeText "plugin.json" (
    builtins.toJSON {
      name = "security-audit";
      description = "Coding-agent skill that turns your agent into a security auditor, auditing a whole codebase and reviewing changes in CI.";
    }
  );

  plugin = pkgs.runCommand "security-audit-plugin" { } ''
    mkdir -p "$out/.claude-plugin" "$out/skills"

    skill_root=""
    for candidate in ${source}/skills/*; do
      if [ -f "$candidate/SKILL.md" ]; then
        skill_root="${source}/skills"
        break
      fi
    done

    if [ -z "$skill_root" ]; then
      for candidate in ${source}/*; do
        if [ -f "$candidate/SKILL.md" ]; then
          skill_root="${source}"
          break
        fi
      done
    fi

    if [ -z "$skill_root" ]; then
      echo "error: no skill directory containing SKILL.md found in ${source}" >&2
      exit 1
    fi

    copied=0
    for skill in "$skill_root"/*; do
      if [ -d "$skill" ] && [ -f "$skill/SKILL.md" ]; then
        cp -r --no-preserve=mode "$skill" "$out/skills/"
        copied=1
      fi
    done

    if [ "$copied" -eq 0 ]; then
      echo "error: no skill directories found under $skill_root" >&2
      exit 1
    fi

    cp ${manifest} "$out/.claude-plugin/plugin.json"
  '';
in
delib.module {
  name = "agent-plugins.security-audit";

  options =
    with delib;
    moduleOptions {
      enable = boolOption host.codingFeatured;

      src = pathOption "${plugin}";
    };

  myconfig.ifEnabled =
    { cfg, ... }:
    {
      agent-plugins.sources.security-audit = {
        path = cfg.src;
        default = false;
      };
    };
}
