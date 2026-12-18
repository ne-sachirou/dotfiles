# git(旧 roles/git)。
{ ... }:
let
  # git-secrets の hook。`git init` / `git clone` 時に、この template から各 repo へ複寫される。
  hook = name: opt: {
    ".git-templates/git-secrets/hooks/${name}" = {
      executable = true;
      text = ''
        #!/bin/sh
        exec git secrets --${opt} -- "$@"
      '';
    };
  };
in
{
  programs.git = {
    enable = true;
    lfs.enable = true;

    settings = {
      user = {
        name = "井上幸亨郎";
        email = "ne-sachirou@hatena.ne.jp";
        # 1Password の SSH agent にある鍵(id_ed25519)。commit は此の鍵で署名する。
        signingkey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBsyRKxoaO6xthoCslV9zZWg8E4rNEcPIA5ruL9INuce";
      };

      alias = {
        br = "branch";
        ci = "commit";
        co = "checkout";
        graph = "log --decorate=full --graph --oneline";
        pull-p = "!git pull -p --all && git submodule update && git gone && etags-of";
        push-f = "push --force-if-includes --force-with-lease";
        st = "status -sb";
        sw = "switch";
      };

      color.ui = true;
      commit.gpgsign = true;
      core.quotepath = false;
      gpg.format = "ssh";
      gpg.ssh.program = "/Applications/1Password.app/Contents/MacOS/op-ssh-sign";
      init.defaultBranch = "main";
      init.templateDir = "~/.git-templates/git-secrets";
      pull.rebase = false;
      push.default = "simple";
      # git-secrets: AWS の鍵・account ID の混入を commit 時に止める(`git secrets --register-aws` 相當)。
      secrets.providers = "git secrets --aws-provider";
      secrets.patterns = [
        "(A3T[A-Z0-9]|AKIA|AGPA|AIDA|AROA|AIPA|ANPA|ANVA|ASIA)[A-Z0-9]{16}"
        "(\"|')?(AWS|aws|Aws)?_?(SECRET|secret|Secret)?_?(ACCESS|access|Access)?_?(KEY|key|Key)(\"|')?\\s*(:|=>|=)\\s*(\"|')?[A-Za-z0-9/\\+=]{40}(\"|')?"
        "(\"|')?(AWS|aws|Aws)?_?(ACCOUNT|account|Account)_?(ID|id|Id)?(\"|')?\\s*(:|=>|=)\\s*(\"|')?[0-9]{4}\\-?[0-9]{4}\\-?[0-9]{4}(\"|')?"
      ];
      url."git@github.com:".insteadOf = "https://github.com/";
    };
  };

  home.file =
    hook "pre-commit" "pre_commit_hook"
    // hook "commit-msg" "commit_msg_hook"
    // hook "prepare-commit-msg" "prepare_commit_msg_hook";

  # global の ignore。内容は舊 roles/git/files/.gitignore のまま。
  xdg.configFile."git/ignore".source = ./ignore;
}
