# git(旧 roles/git)。
{ ... }:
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
      pull.rebase = false;
      push.default = "simple";
      url."git@github.com:".insteadOf = "https://github.com/";
    };
  };

  # global の ignore。内容は舊 roles/git/files/.gitignore のまま。
  xdg.configFile."git/ignore".source = ./ignore;
}
