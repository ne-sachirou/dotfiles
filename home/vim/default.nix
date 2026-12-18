# vim(旧 roles/vim)。plugin は vim-plug ではなく Nix で入れる。
# nixpkgs の vimPlugins に無い物は flake の input(flake = false)から作る(flake.lock で固定)。
{
  inputs,
  pkgs,
  ...
}:
let
  fromInput =
    name: src:
    pkgs.vimUtils.buildVimPlugin {
      pname = name;
      version = "git";
      inherit src;
    };

  # nixpkgs に無い plugin
  extra = with inputs; [
    (fromInput "Align" vim-align)
    (fromInput "hatena-vim" vim-hatena)
    (fromInput "json5-vim" vim-json5)
    (fromInput "qutefinger-vim" vim-qutefinger)
    (fromInput "vim-perl" vim-perl)
    (fromInput "vim-textobj-indent" vim-textobj-indent)
    (fromInput "yankround-vim" vim-yankround)
  ];
in
{
  programs.vim = {
    enable = true;

    plugins =
      with pkgs.vimPlugins;
      [
        # 言語
        rust-vim
        vim-elixir
        vim-terraform # tf file の syntax highlight

        # 操作
        camelcasemotion
        emmet-vim
        vim-operator-user
        vim-repeat
        vim-surround
        vim-textobj-user

        # 見た目
        lightline-vim
        molokai
        vim-hier
        vim-indent-guides
        quickfixstatus

        # 道具
        editorconfig-vim
        vim-dispatch
        vim-fugitive
        vim-quickrun
        vimproc-vim
      ]
      ++ extra;

    extraConfig = builtins.readFile ./vimrc;
  };

  # set backupdir / directory / undodir が ~/.vim/tmp を指す。
  home.file.".vim/tmp/.keep".text = "";
}
