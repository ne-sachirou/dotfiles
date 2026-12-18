# zsh(旧 roles/zsh)。
# plugin は zi(實行時に clone)ではなく、flake の input として固定する(flake.lock)。
{
  config,
  inputs,
  lib,
  pkgs,
  ...
}:
{
  programs.zsh = {
    enable = true;
    enableCompletion = true;
    autosuggestion.enable = true;
    syntaxHighlighting.enable = true;

    # `bindkey -v`
    defaultKeymap = "viins";

    history = {
      # 舊設定のまま(履歴を引き繼ぐ)。
      path = "${config.home.homeDirectory}/.bash_history";
      size = 10000;
      save = 100000;
      ignoreAllDups = true;
      ignoreDups = true;
      ignoreSpace = true;
      share = true;
    };

    plugins = [
      {
        name = "abbrev-alias";
        src = inputs.zsh-abbrev-alias;
      }
      {
        name = "anyframe";
        src = inputs.zsh-anyframe;
      }
      {
        name = "enhancd";
        src = inputs.zsh-enhancd;
        file = "init.sh";
      }
    ];

    initContent = lib.mkMerge [
      # compinit より前: zsh-completions を fpath へ
      (lib.mkOrder 550 ''
        fpath=(${pkgs.zsh-completions}/share/zsh/site-functions $fpath)
      '')

      (lib.mkOrder 1000 ''
        . ${pkgs.git}/share/git/contrib/completion/git-prompt.sh
        ${builtins.readFile ./zshrc}
      '')
    ];
  };
}
