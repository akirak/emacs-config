---
name: add-skills-repo-plugin
description: Use when the user wants to add a repository of agent skills as an agent plugin in this emacs-config Nix configuration. Inspect the upstream skills repository, wire it into the configs flake input and agent-plugins overlay, create or update the matching denix plugin module, support both existing Claude-plugin manifests and bare skill collections, and verify the home configuration build.
metadata:
  short-description: Add a skills repository as an agent plugin
---

<!-- Copyright (C) 2026 Akira Komamura
SPDX-License-Identifier: MIT
-->

# Add Skills Repository as Agent Plugin

Use this skill to add a GitHub repository containing agent skills to this
`emacs-config` repository's Nix agent-plugin setup.

## Inputs and Constraints

- Accept a GitHub repository URL or `owner/repo`.
- Reject a new local filesystem path as a flake input. If the path is already a
  configured flake input, reuse it; otherwise ask the user for the remote URL.
- Default the new plugin source to `default = false` (available under
  `~/.config/agents/plugins`, not linked into agent-specific plugin roots).
  Set `default = true` only when the user explicitly asks for it.
- Do not create git commits unless the user asks.

## Workflow

1. Inspect the existing wiring before editing.

   Read:
   - `nix/flake-parts/partitions/configs/flake.nix`
   - `nix/flake-parts/partitions/configs/flake-module.nix`
   - `nix/denix/modules/coding/ai/agent-plugins.nix`
   - Existing modules under `nix/denix/modules/coding/ai/plugins/`

   Check whether the repository is already declared. Reuse matching input,
   overlay attribute, module, and source entries in place. If a name already
   belongs to a different repository or incompatible layout, stop and report
   the conflict instead of overwriting it.

2. Determine the upstream layout and plugin metadata.

   Inspect the upstream repository (a checkout, GitHub API, or a prefetched
   source tree).

   - If `.claude-plugin/plugin.json` exists, treat the repository as a
     plugin-ready source and use its path directly. Reuse its `name` and
     `description`.
   - Otherwise, the repository is a bare skill collection. It must contain
     either:
     - a top-level `skills/` directory with child skill directories containing
       `SKILL.md`, or
     - skill directories at the repository root containing `SKILL.md`.
   - If neither layout exists, stop with a clear error rather than guessing.

   Pick names deliberately:
   - `input`: a repo-derived, recognizable flake input/overlay name, such as
     `owner-skills` when `skills` alone is too generic or collides.
   - `key`: the plugin identity. Use the upstream manifest `name` when present;
     otherwise use a distinctive repo slug, or `owner-repo` if the slug is
     generic or collides. If still unclear, ask the user.
   - For bare skill collections, use `key` as the plugin directory name.
   - Use `key` for the source attribute, module filename, and module name.

   When generating `.claude-plugin/plugin.json`, reuse upstream package
   metadata or a concise README summary for `description`. If no clear
   description exists, ask the user instead of inventing marketing text.

3. Wire the flake input and raw overlay entry.

   In `nix/flake-parts/partitions/configs/flake.nix`, add a non-flake input
   unless the repository is already wired through an existing Nix package:

   ```nix
   # Agent skills and extensions
   <input> = {
     url = "github:<owner>/<repo>";
     flake = false;
   };
   ```

   In `nix/flake-parts/partitions/configs/flake-module.nix`, add the locked
   source path to the `agent-plugins` overlay attribute map:

   ```nix
   agent-plugins = {
     ...
     <input> = inputs.<input>.outPath;
   };
   ```

4. Create or update the plugin module.

   Add `nix/denix/modules/coding/ai/plugins/<key>.nix`, following the pattern
   of the existing plugin modules. Keep the module enabled through
   `host.codingFeatured`.

   For a plugin-ready repository with `.claude-plugin/plugin.json`, use the
   locked source path directly:

   ```nix
   {
     delib,
     pkgs,
     host,
     ...
   }:
   delib.module {
     name = "agent-plugins.<key>";

     options =
       with delib;
       moduleOptions {
         enable = boolOption host.codingFeatured;

         src = pathOption pkgs.agent-plugins.<input>;
       };

     myconfig.ifEnabled =
       { cfg, ... }:
       {
         agent-plugins.sources.<key> = {
           path = cfg.src;
           default = false;
         };
       };
   }
   ```

   For a bare skill collection, build the wrapper derivation inline, reading
   the raw source from the overlay. Copy only directories containing
   `SKILL.md`, generate the manifest, and fail the build if no skill
   directories are found:

   ```nix
   {
     delib,
     pkgs,
     host,
     ...
   }:
   let
     source = pkgs.agent-plugins.<input>;

     manifest = pkgs.writeText "plugin.json" (
       builtins.toJSON {
         name = "<key>";
         description = "<description>";
       }
     );

     plugin = pkgs.runCommand "<key>-plugin" { } ''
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
     name = "agent-plugins.<key>";

     options =
       with delib;
       moduleOptions {
         enable = boolOption host.codingFeatured;

         src = pathOption "${plugin}";
       };

     myconfig.ifEnabled =
       { cfg, ... }:
       {
         agent-plugins.sources.<key> = {
           path = cfg.src;
           default = false;
         };
       };
   }
   ```

   If the user explicitly requests root linking, change `default` to `true`.
   Keep existing unrelated modules and entries untouched.

5. Lock the new input.

   Update only the configs partition lock file:

   ```sh
   nix flake lock --flake path:./nix/flake-parts/partitions/configs
   ```

   If re-locking an existing input rather than adding a new one, prefer:

   ```sh
   nix flake update <input> --flake path:./nix/flake-parts/partitions/configs
   ```

6. Format and verify.

   ```sh
   nix fmt
   nix build .#checks.x86_64-linux.homeConfiguration -L
   ```

   For a bare-skill wrapper, the wrapper derivation is built as part of this
   check. Use `-L` to inspect wrapper discovery/copy failures, fix the module,
   and rerun. If a failed derivation log is needed, use `nix log` on that
   derivation path before retrying.

   Treat the task as complete only after the home-configuration build succeeds.
   Report the changed files, plugin name, source key, and whether the plugin
   was registered as default.
