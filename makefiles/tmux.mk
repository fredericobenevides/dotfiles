TMUX_CONF := $(HOME)/.tmux.conf

tmux-all: tmux-install tmux-pkgs

tmux-install:
	@pacman -Q tmux > /dev/null 2>&1 && echo "#### Tmux already installed!" || $(MAKE) tmux-setup

tmux-setup:
	@echo "#### Installing Tmux"
	sudo pacman -S --needed --noconfirm tmux

	@echo "-- Linking files"
	ln -sf $(DOTS_DIR)/.tmux.conf $(TMUX_CONF)

tmux-pkgs:
	@echo "#### Configuring Tmux plugins"
	git clone https://github.com/tmux-plugins/tpm ~/.config/tmux/plugins/tpm

