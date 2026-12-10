.PHONY: all emacs-compile elisp-compile deploy pi-exts fx-settings-save
# build-mac:
# 	 ./configure --disable-ns-self-contained  --with-ns  --with-modules --with-tree-sitter;make -j 4;sudo make install

PWD := `pwd`
LINK_CMD := ln -s -f
LINK_CMD_HARD := ln -f
NORMAL_FILES_COMMON := `echo ssh password-store pam-gnupg gnupg mitmproxy authinfo.gpg gitconfig gitattributes gitignore  vimrc  zshenv zshrc   bashrc  fzf.zsh  mbsyncrc mailrc msmtprc`
default:
	sudo make sudo
	make deploy
	make -C config/emacs


deploy:
	@-unlink ~/.gnupg
	mkdir -p ~/.gnupg
	for file in ~/Documents/jianguo/jianguo/keepass/gnupg/*; do \
		name="$$(basename $$file)"; \
		if [ ! "$$name" = "private-keys-v1.d" ]; then \
			$(LINK_CMD) $$file ~/.gnupg/$$name; \
		fi; \
	done
	@if [ `uname -s` = "Linux" ] ; then \
		ln -sf ~/Documents/jianguo/jianguo/keepass/gnupg/gpg-agent.conf  ~/.gnupg/gpg-agent.conf ; \
		cd linux && $(MAKE) ; \
	fi
	@if [ `uname -s` = "Darwin" ] ; then \
		ln -sf ~/Documents/jianguo/jianguo/keepass/gnupg/gpg-agent-mac.conf  ~/.gnupg/gpg-agent.conf ; \
		cd mac && $(MAKE) ; \
	fi
	make -C ~/Documents/jianguo/jianguo/keepass/gpg-backup restore
	gpg -d dots/notmuch-config.gpg > dots/notmuch-config 2>/dev/null
	@-for file in dots/*; do \
		link_name=$$(echo "$$file" | tr ':' '/'); \
		name="$${link_name#"dots/"}";\
		rm -rf ~/.$$name ;\
		$(LINK_CMD) $(PWD)/$$file ~/.$$name ;\
	done
	@-for file in dotc/*; do \
		name=$$(echo "$${file#"dotc/"}" | tr ':' '/') ;\
		rm -rf ~/.$$name ;\
		mkdir -p "$$(dirname ~/.$$name)" ;\
		cp $(PWD)/$$file ~/.$$name ;\
		chmod 600 ~/.$$name ;\
	done
	@-rm -f ~/.notmuch-config.gpg
	@-for file in doth/*; do \
		link_name=$$(echo "$$file" | tr ':' '/'); \
		name="$${link_name#"doth/"}";\
		rm -rf ~/.$$name ;\
		$(LINK_CMD_HARD) $(PWD)/$$file ~/.$$name ;\
	done
	@-rm -rf ~/.pi/agent/sessions
	@-mkdir -p ~/.pi/agent/
	@-ln -fs ~/Documents/jianguo/Daedalus/sessions ~/.pi/agent/sessions
	@-gpg -d ~/.pi/agent/auth.json.gpg > ~/.pi/agent/auth.json
	$(MAKE) pi-exts


	@-gpg -d ~/.ssh/id_rsa.gpg > ~/.ssh/id_rsa 2>/dev/null
	@-gpg -d ~/.ssh/config.gpg > ~/.ssh/config 2>/dev/null
	@-gpg -d ~/.ssh/authorized_keys.gpg > ~/.ssh/authorized_keys 2>/dev/null
	chmod 600 ~/.ssh/id_rsa
	chmod 600 ~/.ssh/config
	chmod 600 ~/.ssh/authorized_keys
	@-mkdir -p ~/.config/
	@-for file in config/*; do \
		link_name=$$(echo "$$file" | tr ':' '/'); \
		mkdir -p "$$HOME/.$$(dirname "$$link_name")"; \
		if [ -h ~/.$$link_name ]; then \
			rm -rf ~/.$$link_name ;\
        fi;\
		$(LINK_CMD) $(PWD)/$$file ~/.$$link_name ;\
	done


	@if [ ! -d ~/.cache/.vimbackup ]; then\
		mkdir -p ~/.cache/.vimbackup;\
	fi

	make -C rime

# dotc/ holds dotfiles fx refuses to load through a link (~/.fx/settings.json
# is rejected as durable_path_unsafe), so they are copied instead of linked.
# fx rewrites ~/.fx/settings.json when you change settings inside fx; run
# `make fx-settings-save` to copy the current file back into dotc/.
fx-settings-save:
	cp ~/.fx/settings.json 'dotc/fx:settings.json'
	chmod 600 'dotc/fx:settings.json'

sudo:

	@if [ `uname -s` = "Linux" ] ; then \
	  cd linux && $(MAKE)  sudo; \
	fi
	@if [ `uname -s` = "Darwin" ] ; then \
	  cd mac && $(MAKE)  sudo; \
	fi
	for file in bin/*; do \
		if [ -h /usr/local/$$file ]; then \
		rm -rf /usr/local/$$file ;\
		fi;\
		if	[ -f $$file ]; then \
			$(LINK_CMD) $(PWD)/$$file /usr/local/$$file ;\
		fi;\
	done;
# ── npm project dependencies ──
# Auto-discovers all subdirs under mcp-servers/ and extensions/ that have
# package.json and runs npm install in each when deps change.
# To add a new npm project: just put it under one of these dirs and done.
NPM_PARENT_DIRS := \
	dots/pi/agent/mcp-servers \
	dots/pi/agent/extensions

# Find all directories containing package.json under any parent dir
NPM_DIRS := $(sort $(foreach dir,$(NPM_PARENT_DIRS),$(dir $(wildcard $(dir)/*/package.json))))
# Build target list: each dir/<name>/ → dir/<name>/node_modules
NPM_TARGETS := $(addsuffix node_modules,$(NPM_DIRS))

pi-exts: $(NPM_TARGETS)

%/node_modules: %/package.json %/package-lock.json
	cd $* && npm install

meow:
	make -C config/emacs meow
