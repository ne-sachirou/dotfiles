# AGENTS.md

この repo は、ne-sachirou の MacBook を宣言的に管理する dotfiles である。nix-darwin と home-manager(flake)で、システム設定とユーザー環境を一つの flake にまとめる。詳しい手順は `README.md` を參照する。

## 構成

| 場所                                                              | 內容                                                                                                                                          |
| ----------------------------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------- |
| `flake.nix`                                                       | input(nixpkgs / nix-darwin / home-manager / agenix / 非公開 repo / zsh・vim の plugin)と output(darwinConfigurations / formatter / devShells) |
| `machines/<host>/`                                                | システム設定(Homebrew cask・launchd・agenix の宣言)。現在の host は `ne-sachirou-hatena` のみ                                                 |
| `home/`                                                           | ユーザー環境(zsh・git・vim・emacs・ssh・karabiner・terminal・mise・direnv など)。`home/default.nix` が各 module を import する                |
| `home/agents/`                                                    | Codex と Claude Code が共通に讀む指示 `AGENTS.md` と、自作 skill(`skills/<name>/SKILL.md`)の置き場                                            |
| `bin/`                                                            | 自作 script(Babashka)。`git-gone`・`docker-gc`・`ag-godef` など                                                                               |
| `home/karabiner/karabiner.json`・`home/terminal/Molokai.terminal` | GUI で設定した app の設定。`task karabiner:save` / `task terminal:save` で repo へ取り込む                                                    |

`home/agents/AGENTS.md` は、`~/.claude/CLAUDE.md` と `~/.codex/AGENTS.md` へ symlink される **個人の全 project 共通の指示** である。この repo の作業指示は、この `AGENTS.md`(repo 直下)に書く。兩者を混同しない。

## 作業の原則

- 「PCに〜を設定したい」「Macで〜を有效にしたい」等の依賴は、システムを直接いぢる指示ではなく、この repo の Nix を書く指示として扱ふ。變更後は `task build` まで行ひ、`task switch` の實行は依賴された時だけにする。
- 設定は宣言的に書く。手で `~/` を編輯して濟ませず、對應する `*.nix` を直す。
- 新しい host を足す時は `machines/<host>/` を作り、`flake.nix` の `darwinConfigurations` に加へる。
- 新しい module を足す時は `home/<name>/default.nix`(または `home/<name>.nix`)を作り、`home/default.nix` の `imports` に加へる。
- nixpkgs に無い zsh・vim の plugin は、`flake.nix` の input(`flake = false`)として固定する。
- `settings.json`・`config.toml`・plugin など、アプリ自身が書き換へる file は管理しない(`home/agents/default.nix` の註記を參照)。
- 自作 skill は `home/agents/skills/<name>/` に置く。`home/agents/default.nix` が `~/.claude/skills/` と `~/.codex/skills/` へ配る。
- 文章・コメントは日本語で書く。旣存の文體に合はせて、歷史的假名遣ひと舊字體(讀・祕・暗號・實など)を使ふ。

## 祕密

- 祕密は agenix で暗號化する。暗號文(`*.age`)は公開 repo に置かず、非公開 repo `dotfiles-secrets` へ置く。`.gitignore` で `*.age` を除外してゐる。
- 復號鍵は 1Password に保管する。鍵そのもの、平文の token、API key を repo へ commit しない。
- 祕密を參照する時は、`machines/*/secrets.nix` で宣言された `/run/agenix/<name>` を使ふ(`home/secret-files.nix` が symlink する)。

## 確認と適用

作業後は次の順で確認する。

```sh
task fmt      # nix fmt(Nix file の整形)
task check    # nix flake check
task build    # darwin-rebuild build(適用しない)
```

- `task fmt`・`task check`・`task build` が sandbox の制限で失敗した時は、Nix の cache や必要な資源への access を許可付きで再試行する。ユーザーはこの 3 task の實行を許可してゐる。都度の承認操作が求められた場合は、その承認を求めて完了させる。

`task switch`(`sudo darwin-rebuild switch`)は system 全體を書き換へる。實行するのは、ユーザーが明示的に依賴した時だけにする。`task update`(`nix flake update`)も、lock が大きく動くため依賴された時だけ實行する。

release の更新(nixpkgs / nix-darwin / home-manager の branch 名)は手動で行ふ。`flake.nix` の 3 つの version を揃へて書き換へ、`nix flake update` で lock を更新する。`machines/*/default.nix` の `system.stateVersion` と `home/default.nix` の `home.stateVersion` は、移行手順を讀まずに上げない。

## 注意

- `bin/` の script は Babashka(`#!/usr/bin/env bb`)である。Clojure として書き、`babashka.process` などを使ふ。
- `.clj-kondo/`・`.cljstyle`・`.editorconfig`・`.yamllint` は、各 file の整形と lint の設定である。
- `result` は `nix build` の symlink で、git 管理外(`.gitignore`)。
- `dotfiles.png` と `dotfiles.svg` は README の圖である。
