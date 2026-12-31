{
  description = "ne-sachirou's MacBook (nix-darwin + home-manager)";

  inputs = {
    # nixpkgs は特定の release に固定する(D1)。新しい release が出たら
    # nixpkgs / nix-darwin / home-manager の 3 つの version を揃えて更新する。
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-26.11";

    nix-darwin = {
      url = "github:nix-darwin/nix-darwin/nix-darwin-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    home-manager = {
      url = "github:nix-community/home-manager/release-26.11";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # 祕密(D2)。暗號文は公開 repo に置かず、非公開 repo を別 input にする(6.3)。
    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # 暗號文を置く非公開 repo(手元の clone)。更新は
    # `git -C <clone> commit` の後に `nix flake update secrets`。
    secrets = {
      url = "git+file:///Users/ne-sachirou/dev/ne-sachirou/dotfiles-secrets";
      flake = false;
    };

    # zsh の plugin(nixpkgs に無い物)。flake.lock で固定し、`nix flake update` で更新する。
    zsh-abbrev-alias = {
      url = "github:momo-lab/zsh-abbrev-alias";
      flake = false;
    };
    zsh-anyframe = {
      url = "github:mollifier/anyframe";
      flake = false;
    };
    zsh-enhancd = {
      url = "github:babarot/enhancd";
      flake = false;
    };

    # vim の plugin(nixpkgs の vimPlugins に無い物)。
    vim-align = {
      url = "github:vim-scripts/Align";
      flake = false;
    };
    vim-hatena = {
      url = "github:motemen/hatena-vim";
      flake = false;
    };
    vim-json5 = {
      url = "github:gutenye/json5.vim";
      flake = false;
    };
    vim-perl = {
      url = "github:vim-perl/vim-perl";
      flake = false;
    };
    vim-qutefinger = {
      url = "github:LeafCage/qutefinger.vim";
      flake = false;
    };
    vim-textobj-indent = {
      url = "github:kana/vim-textobj-indent";
      flake = false;
    };
    vim-yankround = {
      url = "github:LeafCage/yankround.vim";
      flake = false;
    };

    # Emacs の Svelte Tree-sitter mode(nixpkgs に無い物)。
    svelte-ts-mode = {
      url = "github:leafOfTree/svelte-ts-mode";
      flake = false;
    };

    # agenix(D2)は Phase 6 で追加する。
  };

  outputs =
    inputs@{
      nixpkgs,
      nix-darwin,
      home-manager,
      ...
    }:
    {
      # 適用: darwin-rebuild switch --flake .#ne-sachirou-hatena(D4)
      darwinConfigurations."ne-sachirou-hatena" = nix-darwin.lib.darwinSystem {
        specialArgs = { inherit inputs; };
        modules = [
          ./machines/ne-sachirou-hatena
          home-manager.darwinModules.home-manager
        ];
      };

      formatter.aarch64-darwin = nixpkgs.legacyPackages.aarch64-darwin.nixfmt-tree;

      # project 每の開發環境。project の `.envrc` に
      # `use flake ~/dotfiles#elixir` と書くと direnv(nix-direnv)が有效にする。
      devShells.aarch64-darwin =
        let
          pkgs = nixpkgs.legacyPackages.aarch64-darwin;
          beam = pkgs.beam.packages.erlang_29;
        in
        {
          elixir = pkgs.mkShell {
            packages = [
              beam.erlang
              beam.elixir_1_20
              beam.rebar3
            ];
            # mix / hex の cache を project 內に置かず、$HOME の既定を使ふ。
            shellHook = ''
              export MIX_HOME="$HOME/.mix"
              export HEX_HOME="$HOME/.hex"
            '';
          };
        };
    };
}
