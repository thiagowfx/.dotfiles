# ~/src

[ghq](https://github.com/x-motemen/ghq) root (`ghq.root` in `~/.gitconfig`).
Cloned repos live here in ghq's canonical `<host>/<owner>/<repo>` layout.

## Layout

- `github.com/thiagowfx/` — personal repos.
  `.dotfiles` there is a symlink to `~/.dotfiles`, so `cd ~thiagowfx/.dotfiles`
  works and `ghq list` sees the repo. `perrotta.dev` is a symlink alias for
  `thiagowfx.github.io`. The `Justfile` here recreates both links (`just`).

## Usage

- Clone: `ghq get <owner>/<repo>` (or a full URL).
- Jump: `cd ~thiagowfx/<repo>` (zsh named dir, see `zsh/.zshrc.d/dirs.zsh` in
  `~/.dotfiles`).
- List: `ghq list`, full paths with `ghq list -p`.
- Migrate an existing checkout: `ghq migrate <dir>`.

## Notes

- `~/Workspace` is scratch only (`tries/`, `tries-ai/`).
- mr (`~/.mrconfig`) entries point at ghq paths; both tools coexist.
