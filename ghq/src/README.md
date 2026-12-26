# ~/src

[ghq](https://github.com/x-motemen/ghq) root (`ghq.root` in `~/.gitconfig`).
Cloned repos live here in ghq's canonical `<host>/<owner>/<repo>` layout.

## Usage

- Clone: `ghq get <owner>/<repo>` (or a full URL).
- Jump: `cd ~thiagowfx/<repo>` (zsh named dir, see `zsh/.zshrc.d/dirs.zsh` in
  `~/.dotfiles`).
- List: `ghq list`, full paths with `ghq list -p`.
- Migrate an existing checkout: `ghq migrate <dir>`.

## Notes

- mr (`~/.mrconfig`) entries point at ghq paths; both tools coexist.
