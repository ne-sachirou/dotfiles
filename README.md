![dotfiles](dotfiles.png)

nix-darwin + home-manager(flake)で、MacBook を宣言的に管理する。

| 場所               | 內容                                                        |
| ------------------ | ----------------------------------------------------------- |
| `flake.nix`        | 入力(nixpkgs / nix-darwin / home-manager / agenix 等)と出力 |
| `machines/<host>/` | システム設定(Homebrew cask・launchd・agenix の宣言)         |
| `home/`            | ユーザー環境(zsh・git・vim・emacs・ssh・各種 tool)          |
| `bin/`             | 自作 script(Babashka)                                       |

祕密は agenix で暗號化し、暗號文は非公開 repo(`dotfiles-secrets`)に置く。鍵は 1Password に保管する。

## 手で入れる物

- [1Password](https://1password.com/jp/)(SSH agent・祕密鍵の保管)
- Nix(Determinate Systems の installer 等)

## 初回(新しい PC)

```sh
# 1. dotfiles と、暗號文の非公開 repo を clone する
git clone https://github.com/ne-sachirou/dotfiles ~/dotfiles
git clone <dotfiles-secrets の URL> ~/dev/ne-sachirou/dotfiles-secrets

# 2. 1Password から agenix の鍵を取り出して置く(root 所有・0600)
sudo install -d -m 700 /var/lib/agenix
op read '<1Password の secret reference>' | sudo tee /var/lib/agenix/key.txt >/dev/null
sudo chmod 600 /var/lib/agenix/key.txt

# 3. 適用する
cd ~/dotfiles
sudo nix run nix-darwin/nix-darwin-26.05#darwin-rebuild -- switch --flake .#ne-sachirou-hatena
```

適用後に手で行ふ設定。

- 1Password の設定で SSH agent を有效にする(`~/.ssh/config` が `IdentityAgent` で參照する)。
- `gh auth login`(GitHub CLI の認證。Nix では管理しない)。
- Hex への publish: API key は 1Password に置き、publish の時だけ讀む。
  `HEX_API_KEY="$(op read '<secret reference>')" mix hex.publish`

- 旣存の repo に `git-secrets` の hook を入れる: その repo で `git init`(新規の `git init` / `git clone` には自動で入る)。

host を增やす時は `machines/<host>/` を作り、`flake.nix` の `darwinConfigurations` に足す。

## 日常

[go-task](https://taskfile.dev) の task を使ふ(`task --list`)。

```sh
task switch    # 適用(darwin-rebuild switch)
task build     # 適用せずに build
task check     # nix flake check
task fmt       # nix fmt
task update    # nix flake update(release 內の更新)
```

- 暗號文を更新したら、非公開 repo で commit し、`nix flake update secrets` で lock を更新する。
- GUI で設定する app(Karabiner・Terminal)は、`task karabiner:save` / `task terminal:save` で repo へ取り込む。

## 更新

- release 內の更新: `task update` → `task check` → `task switch`。
- 新しい nixpkgs release へ: `flake.nix` の `nixpkgs` / `nix-darwin` / `home-manager` の branch 名を、同じ release に揃へて書き換へ、`nix flake update` して適用する。

## 戾す

```sh
darwin-rebuild --list-generations
sudo darwin-rebuild switch --rollback   # 一つ前の世代へ
```
