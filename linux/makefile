# -*- coding:utf-8 -*-
.PHONY: deploy
PWD := `pwd`
DIR := `pwd`
DATE := `date +%Y-%m-%d_%H-%M-%S`
LINK_CMD := ln -s -f
default:
	sudo make sudo
	make deploy

deploy:
# gpg -d config/rbw/config.json.gpg > config/rbw/config.json 2>/dev/null
	@-make -C local/share:fcitx5/rime/
	@-mkdir -p ~/bin ~/.cargo/ ~/go/ /usr/local/bin/ ~/.config
	@-ln -sf  /usr/bin/pinentry /usr/local/bin/pinentry
	@-rm -rf ~/.cargo/bin ~/go/bin
	ln -fs /usr/local/bin/ ~/.cargo/bin
	ln -fs /usr/local/bin/  ~/go/bin
# @-for file in bin/*; do \
#	if [ -h ~/$$file ]; then \
#	unlink ~/$$file ;\
#     fi;\
#	if	[ -f $$file ]; then \
#		$(LINK_CMD) $(PWD)/$$file ~/$$file ;\
#	fi;\
# done
	@-for file in bin/*; do \
		if [ -h /usr/local/$$file ]; then \
		rm -rf /usr/local/$$file ;\
        fi;\
		if	[ -f $$file ]; then \
			$(LINK_CMD) $(PWD)/$$file /usr/local/$$file ;\
		fi;\
	done
	@-for file in lib/*; do \
		if [ -h /usr/local/$$file ]; then \
		rm -rf /usr/local/$$file ;\
        fi;\
		if	[ -f $$file ]; then \
			$(LINK_CMD) $(PWD)/$$file /usr/local/$$file ;\
		fi;\
	done


	@-for file in local/*; do \
		link_name=$$(echo "$$file" | tr ':' '/'); \
		mkdir -p "$$HOME/.$$(dirname "$$link_name")"; \
		if [ -h ~/.$$link_name ]; then \
			rm -rf ~/.$$link_name ;\
        fi;\
		$(LINK_CMD) $(PWD)/$$file ~/.$$link_name ;\
	done
	@-mkdir -p ~/.config/
	@-for file in config/*; do \
		link_name=$$(echo "$$file" | tr ':' '/'); \
		mkdir -p "$$HOME/.$$(dirname "$$link_name")"; \
		if [ -h ~/.$$link_name ]; then \
			rm -rf ~/.$$link_name ;\
        fi;\
		$(LINK_CMD) $(PWD)/$$file ~/.$$link_name ;\
	done
#	@-mkdir -p ~/.local/share/gnome-shell/extensions
#	if [ ! -d ~/.local/share/gnome-shell/extensions/gnome-magic-window@adrienverge ]; then \
#		git clone git@github.com:jixiuf/gnome-magic-window.git  ~/.local/share/gnome-shell/extensions/gnome-magic-window@adrienverge ;\
#	fi
#	gnome-extensions enable gnome-magic-window@adrienverge

sudo:
# ln -sf udevmon_$$HOSTNAME.yaml etc/interception/udevmon.yaml
	@-for file in etc/*; do \
		link_name=$$(echo "$$file" | tr ':' '/'); \
		mkdir -p "/$$(dirname "$$link_name")"; \
		if [ -h /$$link_name ]; then \
			rm -rf /$$link_name ;\
        fi;\
		$(LINK_CMD) $(PWD)/$$file /$$link_name ;\
	done
	# 用符号链接而不是 cp：cp 出来的是快照，改完 ~/.ssh/config 忘了重新部署
	# 就会出现“两份配置、以旧的为准”的诡异现象（Match 门控失效）。
	$(LINK_CMD) $(abspath ../dots/ssh/config) /etc/ssh/ssh_config.d/1config.conf
	mkdir -p /usr/local/{bin,lib}
	chown jixiuf:users /usr/local  -R
	$(PWD)/bin/on-keyboard-update >/dev/null 2>/dev/null
	find /usr/local/bin/ -xtype l -delete
	systemctl daemon-reload
