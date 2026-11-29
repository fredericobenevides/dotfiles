python-all: python-install

python-install:
	@pacman -Q uv > /dev/null 2>&1 || sudo pacman -S --needed --noconfirm uv
	@echo "#### Installing the latest Python managed by uv"
	uv python install --default
	@echo "#### Open a new shell (or run 'rehash') to use uv's python command"
