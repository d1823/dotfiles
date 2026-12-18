SKILLS := $(wildcard claude/.claude/skills/*)

.PHONY: default alacritty git tmux nvim emacs zsh ideavim lazygit claude claude-settings claude-skills-prune opencode $(SKILLS)
default: git tmux nvim emacs zsh ideavim lazygit claude opencode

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
	$(call link,.config/git/hooks,git/dot-config/git/hooks)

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

claude: claude-skills-prune $(SKILLS) claude-settings
	$(call link,.claude/CLAUDE.md,claude/.claude/CLAUDE.md)
	$(call link,.claude/hooks,claude/.claude/hooks)
	$(call link,.claude/rules,claude/.claude/rules)
	$(call link,.claude/statusline.sh,claude/.claude/statusline.sh)

# Entries are linked one by one because opencode keeps its own files in
# ~/.config/opencode. Skills come from ~/.claude/skills, which opencode reads.
opencode: claude
	$(call link,.config/opencode/opencode.json,opencode/dot-config/opencode/opencode.json)
	$(call link,.config/opencode/AGENTS.md,claude/.claude/CLAUDE.md)
	$(call link,.config/opencode/rules,claude/.claude/rules)
	$(call link,.config/opencode/hooks,claude/.claude/hooks)
	$(call link,.config/opencode/commands,opencode/dot-config/opencode/commands)
	$(call link,.config/opencode/instructions,opencode/dot-config/opencode/instructions)
	$(call link,.config/opencode/plugins/tmux-state,opencode/dot-config/opencode/plugins/tmux-state)

# Merged rather than linked: Claude Code writes its own keys into settings.json,
# so the repo holds only the keys it owns. See claude/settings-merge.jq for how
# arrays such as hooks combine.
claude-settings:
	@target="$(HOME)/.claude/settings.json"; \
	mkdir -p "$(HOME)/.claude"; \
	test -e "$$target" || echo '{}' > "$$target"; \
	jq --slurpfile ours claude/settings.json -f claude/settings-merge.jq "$$target" > "$$target.tmp" \
		|| { rm -f "$$target.tmp"; echo "refusing to update $$target: merge failed" >&2; exit 1; }; \
	mv "$$target.tmp" "$$target"; \
	echo "~/.claude/settings.json <- merged claude/settings.json"

# Each skill is linked on its own so installers can write other skills into ~/.claude/skills.
$(SKILLS):
	$(call link,.claude/skills/$(notdir $@),$@)

# A skill deleted from the repo leaves its link dangling. Only links into this repo's
# skills are removed, so skills that installers wrote into ~/.claude/skills stay.
claude-skills-prune:
	@for link in "$(HOME)"/.claude/skills/*; do \
		test -L "$$link" || continue; \
		case "$$(readlink "$$link")" in "$(CURDIR)/claude/.claude/skills/"*) ;; *) continue ;; esac; \
		test -e "$$link" || { rm "$$link" && echo "removed stale ~/.claude/skills/$$(basename "$$link")"; }; \
	done
