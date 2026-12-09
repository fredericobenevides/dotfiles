NVIM_CONFIG_DIR := $(HOME)/.config/nvim

neovim-all: neovim-install neovim-pkgs

neovim-install:
	@pacman -Q neovim > /dev/null 2>&1 && echo "#### Neovim already installed!" || $(MAKE) neovim-setup

neovim-setup:
	@echo "#### Installing Neovim"
	sudo pacman -S --needed --noconfirm neovim

neovim-pkgs:
	@echo "#### Linking Neovim configuration"
	ln -sfn $(DOTS_DIR)/.config/nvim $(NVIM_CONFIG_DIR)
