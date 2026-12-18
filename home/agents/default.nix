# Codex と Claude Code が共通に讀む指示・自作 skill の置き場。
# settings.json / config.toml / plugins はアプリが書くので管理しない。
{ lib, ... }:
let
  skillsDir = ./skills;
  skillNames = builtins.attrNames (
    lib.filterAttrs (_: type: type == "directory") (builtins.readDir skillsDir)
  );
  skillFiles = lib.listToAttrs (
    lib.concatMap (name: [
      {
        name = ".claude/skills/${name}";
        value.source = skillsDir + "/${name}";
      }
      {
        name = ".codex/skills/${name}";
        value.source = skillsDir + "/${name}";
      }
    ]) skillNames
  );
in
{
  home.file = {
    ".codex/AGENTS.md".source = ./AGENTS.md;
    ".claude/CLAUDE.md".source = ./AGENTS.md;
  }
  // skillFiles;
}
