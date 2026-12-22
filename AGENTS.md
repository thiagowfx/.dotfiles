# AGENTS.md

Instructions for coding agents working in this repository.

## Commands

### Build/Lint/Test

- Install dotfiles: `just install`
- Stow symlinks: `just stow`
- Remove dotfiles: `just unstow`
- Check for dangling symlinks: `just stow-lint`
- Update git submodules and pre-commit hooks: `just update`
- Run prek hooks: `prek run --all-files`
- Run specific prek hook: `prek run --all-files <hook-id>`

### Vim Plugin Management

- Vim plugins are managed with vim-plug (<https://github.com/junegunn/vim-plug>)
- Install plugins: Open vim and run `:PlugInstall`
- Update plugins: `:PlugUpdate`
- Remove unused plugins: `:PlugClean`
- Upgrade vim-plug itself: `:PlugUpgrade`
- Plugin configuration is in `vim/.vimrc` (lines 177-233) - <https://github.com/junegunn/vim-plug>

## Gotchas

### zsh: startup order

`zsh/.zshrc` is the grml config. Its order is `.zshrc.pre`, then grml (which runs `compinit`),
then `.zshrc.local`. `.zshrc.local` sources `~/.profile.d` and `~/.zshrc.d`, so those files run
after `compinit`.

- Add to `fpath` only in `zsh/.zshrc.pre`. An `fpath` or `FPATH` change in `.zshrc.local`,
  `.profile.d`, or `.zshrc.d` is too late. Completions from that directory are not registered,
  and zsh falls back to file completion.
- Do not add a second `compinit`. It costs start-up time and discards earlier `compdef` calls.
- To check: `print $_comps[just]` prints `_just`. After a change, run `rm -f ~/.zcompdump* && exec zsh`.

## Code Style Guidelines

### General

- Follow shell best practices; code is linted with shellcheck
- Maintain alphabetical ordering for lists with `keep-sorted` markers
- Use ShellCheck for shell script linting (excluding .zsh files)
- Use 2 space indentation for YAML files
- No trailing whitespace
- Properly format JSON files

### Git Practices

- Use descriptive commit messages
- Ensure submodules are updated with `just update`
- All GitHub Actions workflows should pin dependencies to specific commit hashes
