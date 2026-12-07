SKILLS := $(wildcard claude/.claude/skills/*)

.PHONY: default alacritty git tmux nvim emacs zsh ideavim lazygit claude $(SKILLS)
default: alacritty git tmux nvim emacs zsh ideavim lazygit claude

# Only symlinks are replaced: overwriting a real file or directory would lose its contents.
link = @test ! -e "$(HOME)/$(1)" -o -L "$(HOME)/$(1)" \
	|| { echo "refusing to replace $(HOME)/$(1): not a symlink" >&2; exit 1; }; \
	mkdir -p "$(dir $(HOME)/$(1))" \
	&& ln -sfn "$(CURDIR)/$(2)" "$(HOME)/$(1)" \
	&& echo "~/$(1) -> $(2)"

alacritty:
	$(call link,.config/alacritty,alacritty/dot-config/alacritty)

git:
	$(call link,.gitconfig,git/dot-gitconfig)
	$(call link,.gitignore,git/dot-gitignore)

tmux:
	$(call link,.config/tmux,tmux/dot-config/tmux)

nvim:
	$(call link,.config/nvim,nvim/dot-config/nvim)

emacs:
	$(call link,.config/emacs,emacs/dot-config/emacs)

zsh:
	$(call link,.zshrc,zsh/dot-zshrc)

ideavim:
	$(call link,.config/ideavim,ideavim/dot-config/ideavim)

lazygit:
	$(call link,.config/lazygit,lazygit/dot-config/lazygit)

claude: $(SKILLS)
	$(call link,.claude/CLAUDE.md,claude/.claude/CLAUDE.md)
	$(call link,.claude/hooks,claude/.claude/hooks)
	$(call link,.claude/rules,claude/.claude/rules)

# Each skill is linked on its own so installers can write other skills into ~/.claude/skills.
$(SKILLS):
	$(call link,.claude/skills/$(notdir $@),$@)
