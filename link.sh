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

# pi-coding-agent (safe config only — auth.json/sessions/ stay local in ~/.pi/agent/)
mkdir -p ~/.pi/agent
ln -s ~/.dotconfigs/pi-agent/settings.json ~/.pi/agent/settings.json
ln -s ~/.dotconfigs/pi-agent/goal-evaluator.json ~/.pi/agent/goal-evaluator.json
ln -s ~/.dotconfigs/pi-agent/agents ~/.pi/agent/agents
ln -s ~/.dotconfigs/pi-agent/extensions ~/.pi/agent/extensions
ln -s ~/.dotconfigs/pi-agent/prompts ~/.pi/agent/prompts
