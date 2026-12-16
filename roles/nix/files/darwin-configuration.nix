{ config, pkgs, ... }:

{
  # List packages installed in system profile. To search by name, run:
  # $ nix-env -qaP | grep wget
  environment.systemPackages =
    [ # pkgs.vim
    ];

  # Use a custom configuration.nix location.
  # $ darwin-rebuild switch -I darwin-config=$HOME/.config/nixpkgs/darwin/configuration.nix
  # environment.darwinConfig = "$HOME/.config/nixpkgs/darwin/configuration.nix";

  # Auto upgrade nix package and the daemon service.
  services.nix-daemon.enable = true;
  # nix.package = pkgs.nix;

  # Create /etc/zshrc that loads the nix-darwin environment.
  programs.zsh.enable = true;  # default shell on catalina
  # programs.fish.enable = true;

  # Used for backwards compatibility, please read the changelog before changing.
  # $ darwin-rebuild changelog
  system.stateVersion = 4;

  # Home Manager Manual#nix-darwin module https://nix-community.github.io/home-manager/index.xhtml#sec-install-nix-darwin-module
  imports = [ <home-manager/nix-darwin> ];
  users.users.nesachirou = {
    name = "ne-sachirou";
    home = "/Users/ne-sachirou";
  };
  home-manager.users.nesachirou = { pkgs, ... }: {
    home.packages =
      [ pkgs.babashka
        pkgs.clj-kondo
        pkgs.direnv
        pkgs.emacs
        pkgs.fzy
        pkgs.gh
        pkgs.hadolint
        pkgs.jq
        pkgs.kustomize
        pkgs.leiningen
        pkgs.libyaml
        pkgs.mkcert
        pkgs.nss
        pkgs.peco
        pkgs.pipenv
        pkgs.rlwrap
        pkgs.shellcheck
        pkgs.silver-searcher
        pkgs.sshuttle
        pkgs.topgrade
        pkgs.yamllint
      ];
    programs.bash.enable = true;

    # The state version is required and should stay at the version you originally installed.
    home.stateVersion = "24.05";
  };
}
