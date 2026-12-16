#!/bin/bash
set -eu
shellcheck "$0"
set -x

sudo nix-channel --add https://channels.nixos.org/nixpkgs-26.05-darwin nixpkgs
sudo nix-channel --add https://github.com/nix-community/home-manager/archive/release-26.05.tar.gz home-manager
sudo nix-channel --add https://github.com/nix-darwin/nix-darwin/archive/nix-darwin-26.05.tar.gz darwin
sudo nix-channel --update

sudo darwin-rebuild switch
