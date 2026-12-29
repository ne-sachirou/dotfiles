# Codex と Claude Code が共通に讀む指示・自作 skill の置き場。
# settings.json / config.toml / plugins はアプリが書くので管理しない。
{ lib, pkgs, ... }:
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
        name = "${if name == "segzi-seg-kana" then ".codex-utakata.c4se" else ".codex"}/skills/${name}";
        value.source = skillsDir + "/${name}";
      }
    ]) skillNames
  );
in
{
  # Claude Code の typescript-lsp plugin(plugin 自體は管理しない)が PATH から呼ぶ。
  # Nix 版 typescript-language-server は typescript を同梱しないので、tsserver の爲に typescript も入れる。
  # typescript-language-server は emacs(eglot)用にも入れてゐる。
  home.packages = with pkgs; [
    typescript
    typescript-language-server
  ];

  home.file = {
    ".codex/AGENTS.md".source = ./AGENTS.md;
    ".codex-utakata.c4se/AGENTS.md".source = ./AGENTS-utakata.c4se.md;
    ".claude/CLAUDE.md".source = ./AGENTS.md;
  }
  // skillFiles;
}
