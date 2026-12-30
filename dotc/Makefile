# Deploy only the files in dotc/ to $HOME by copying instead of linking.
# dotc/ holds dotfiles fx refuses to load through a link (~/.fx/settings.json
# is rejected as durable_path_unsafe), so they are copied instead of linked.
# fx rewrites ~/.fx/settings.json when you change settings inside fx; run
# `make fx-settings-save` from the repo root to copy the current file back.
# Run from this directory:  make deploy   (or just `make`)
# Run from the repo root:   make dotc
# ':' in a filename maps to '/' in the target name.
.PHONY: deploy

deploy:
	@-for file in *; do \
		if [ "$$file" = "Makefile" ]; then continue; fi; \
		name=$$(echo "$$file" | tr ':' '/') ;\
		rm -rf ~/.$$name ;\
		mkdir -p "$$(dirname ~/.$$name)" ;\
		cp $$file ~/.$$name ;\
		chmod 600 ~/.$$name ;\
	done
