# Deploy only the files in dots/ to $HOME.
# Run from this directory:  make deploy   (or just `make`)
# Run from the repo root:   make dots
# ':' in a filename maps to '/' in the target name, e.g.
# codex:config.toml -> ~/.codex/config.toml. Subdirectories are linked whole.
LINK_CMD := ln -s -f

.PHONY: deploy

deploy:
	gpg -d notmuch-config.gpg > notmuch-config 2>/dev/null
	@-for file in *; do \
		if [ "$$file" = "Makefile" ]; then continue; fi; \
		link_name=$$(echo "$$file" | tr ':' '/'); \
		rm -rf ~/.$$link_name ;\
		$(LINK_CMD) $(CURDIR)/$$file ~/.$$link_name ;\
	done
	@-rm -f ~/.notmuch-config.gpg
