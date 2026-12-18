{ pkgs, ... }:
{
  programs.emacs = {
    enable = true;
    package = pkgs.emacs;
    # init.el の use-package と對にして保守する。package.el / straight は使はない。
    extraPackages =
      epkgs: with epkgs; [
        add-node-modules-path
        ag
        cider
        clojure-mode
        company
        company-terraform
        company-web
        consult
        csv-mode
        diminish
        dockerfile-mode
        doom-themes
        editorconfig
        elscreen # evil-tabs が要る
        embark
        erlang
        evil
        evil-indent-textobject
        evil-leader
        evil-matchit
        evil-smartparens
        evil-surround
        evil-tabs
        flycheck
        github-browse-file
        go-mode
        magit
        marginalia
        markdown-mode
        nix-mode
        nixpkgs-fmt
        orderless
        origami
        osx-clipboard
        prettier-js
        projectile
        quickrun
        rust-mode
        smartparens
        terraform-mode
        transient
        typescript-mode
        use-package
        vertico
        vimrc-mode
        web-mode
        yaml-mode
      ];
  };

  # emacsclient 用の daemon(旧 emacsserver script の代はり)
  services.emacs = {
    enable = true;
    client.enable = false;
  };

  home.file.".emacs.d/init.el".source = ./init.el;

  # eglot が呼ぶ language server
  home.packages = with pkgs; [
    clojure-lsp
    gopls
    nil
    typescript-language-server
  ];
}
