#!/usr/bin/env sh

ln -s ~/.dotconfigs/doom.d/ ~/.config/doom
ln -s ~/.dotconfigs/zathura ~/.config/
ln -s ~/.dotconfigs/picom ~/.config/
ln -s ~/.dotconfigs/kitty ~/.config/
ln -s ~/.dotconfigs/dunst ~/.config/
ln -s ~/.dotconfigs/i3status-rust/ ~/.config/
ln -s ~/.dotconfigs/i3/ ~/.config/
ln -s ~/.dotconfigs/.zshrc ~/.zshrc
ln -s ~/.dotconfigs/.oh-my-zsh ~/
ln -s ~/.dotconfigs/nvim ~/.config
mkdir ~/.local/
ln -s ~/.dotconfigs/scripts/ ~/.local/bin/
ln -s ~/.dotconfigs/nemo/ ~/.local/share/
ln -s ~/.dotconfigs/deadd ~/.config
ln -s ~/.dotconfigs/pandoc ~/.pandoc
ln -s ~/.dotconfigs/kanshi ~/.config/
ln -s ~/.dotconfigs/hypr ~/.config/

# --- Claude Code ---
# ~/.claude holds machine-local runtime state (sessions, history, caches), so we
# do NOT symlink the whole dir — only the portable config files/dirs below.
mkdir -p ~/.claude
ln -sfn ~/.dotconfigs/.claude/CLAUDE.md     ~/.claude/CLAUDE.md
ln -sfn ~/.dotconfigs/.claude/settings.json ~/.claude/settings.json
ln -sfn ~/.dotconfigs/.claude/commands      ~/.claude/commands
ln -sfn ~/.dotconfigs/.claude/hooks         ~/.claude/hooks
