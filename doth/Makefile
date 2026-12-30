# Deploy only the files in doth/ to $HOME as hard links.
# Run from this directory:  make deploy   (or just `make`)
# Run from the repo root:   make doth
# ':' in a filename maps to '/' in the target name.
LINK_CMD_HARD := ln -f

.PHONY: deploy

deploy:
	@-for file in *; do \
		if [ "$$file" = "Makefile" ]; then continue; fi; \
		link_name=$$(echo "$$file" | tr ':' '/'); \
		rm -rf ~/.$$link_name ;\
		$(LINK_CMD_HARD) $(CURDIR)/$$file ~/.$$link_name ;\
	done
