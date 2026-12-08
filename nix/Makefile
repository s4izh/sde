.DEFAULT_GOAL := help

.PHONY: src-dependencies softlinks-create softlinks-remove

-include config.mk

ifeq ($(SDE_DIR),)
  $(error SDE_DIR is not set. Please define it before running this Makefile.)
endif

ifeq ($(LINKS_FROM_SDE_TO_HOME),)
  $(error LINKS_FROM_SDE_TO_HOME is not set. Please define it before running this Makefile.)
endif

ifeq ($(DIRS_TO_CREATE_IN_HOME),)
  $(error DIRS_TO_CREATE_IN_HOME is not set. Please define it before running this Makefile.)
endif

ifeq ($(GIT_SRCS),)
  $(error GIT_SRCS is not set. Please define it before running this Makefile.)
endif

STATE_FILE := $(HOME)/.cache/sde/links

# Private config, imported by flake.nix when cloned here (keep both paths in sync).
PRIVATE_DIR := $(HOME)/personal/sde-private
PRIVATE_REPO := git@github.com:s4izh/sde-private.git
SWITCH_LOG := $(HOME)/.cache/sde/switch.log
# Agent system: the hub owns the repo list (repos.toml) and the setup (hub bootstrap).
HUB_DIR := $(HOME)/hub
HUB_REPO ?= git@github.com:s4izh/hub.git

# REPO_NAMES := $(notdir $(basename $(GIT_SRCS)))

help:
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(filter-out config.mk, $(MAKEFILE_LIST)) \
	| sort \
	| awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-30s\033[0m %s\n", $$1, $$2}'

repl: ## Start a nix repl with the flake loaded
	nix repl --expr 'builtins.getFlake (toString ./.)'

test: ## Test the flake
	sudo nixos-rebuild test --flake .# --impure

switch: src-dependencies ## Switch to the flake (log in $(SWITCH_LOG))
	@mkdir -p $(dir $(SWITCH_LOG))
	set -o pipefail; sudo nixos-rebuild switch --flake .\?submodules=1# --impure 2>&1 | tee $(SWITCH_LOG)
	@#nh os switch --ask .\?submodules=1 -- --impure

boot:
	sudo nixos-rebuild boot --flake .\?submodules=1# --impure

bootstrap: src-dependencies softlinks-create private ## First bootstrap, specify NIX_HOSTNAME as env variable
	sudo nixos-rebuild switch --flake .#$(NIX_HOSTNAME) --impure

build:
	nixos-rebuild build --flake .\?submodules=1# --impure

update: ## Update the flake
	nix flake update

npm-update: ## Update global npm CLIs in ~/.npm (claude, claude-agent-acp, ...)
	npm install -g $(addsuffix @latest,$(NPM_GLOBALS))
	@npm ls -g --depth=0

gc: ## Run garbage collection
	sudo nix-store --gc
	sudo nix-collect-garbage -d
	nix-store --gc
	nix-collect-garbage -d

gc-docker: ## Run docker gc TODO
	docker builder prune

user: ## Switch to the flake as a user
	nix build ".#homeManagerConfigurations.sergio.activationPackage" --impure
	./result/activate
	rm -rf result

deploy-thinkcenter: ## Deploy thinkcenter machine
	sudo nixos-rebuild switch --flake ".#thinkcenter" --impure \
		--target-host root@192.168.1.176 --build-host root@192.168.1.176

deploy-jsc: ## Deploy jsc machine
	sudo nixos-rebuild switch --flake ".#jsc" --impure \
		--target-host root@192.168.1.133 --build-host root@192.168.1.133

boot-jsc: ## Boot jsc machine
	sudo nixos-rebuild boot --flake ".#jsc" --impure \
		--target-host root@192.168.1.133 --build-host root@192.168.1.133

private: ## Clone sde-private if missing (needs a GitHub SSH key; skipped otherwise)
	@if [ -d "$(PRIVATE_DIR)/.git" ]; then \
		echo "sde-private: already cloned at $(PRIVATE_DIR)"; \
	elif GIT_SSH_COMMAND="ssh -o BatchMode=yes -o ConnectTimeout=10" git ls-remote $(PRIVATE_REPO) >/dev/null 2>&1; then \
		git clone $(PRIVATE_REPO) "$(PRIVATE_DIR)"; \
	else \
		echo "sde-private: no access to $(PRIVATE_REPO) (no GitHub SSH key yet?)."; \
		echo "sde-private: building without it; run 'make private' once the key is on GitHub."; \
	fi

ai: ## Clone the hub if missing and run hub bootstrap (repos, agent links, skills)
	@if [ ! -d "$(HUB_DIR)/.git" ]; then \
		if GIT_SSH_COMMAND="ssh -o BatchMode=yes -o ConnectTimeout=10" git ls-remote $(HUB_REPO) >/dev/null 2>&1; then \
			git clone $(HUB_REPO) "$(HUB_DIR)"; \
		else \
			echo "hub: no access to $(HUB_REPO) (no remote yet, or no GitHub SSH key)."; exit 1; \
		fi; \
	fi
	"$(HUB_DIR)/tools/hub" bootstrap $(AI_ARGS)

src-dependencies: ## Download impure source dependencies
	@if [ ! -d $(SRC_DIR) ]; then mkdir -p $(SRC_DIR); fi
	@for repo in $(GIT_SRCS); do \
		repo_name=$$(echo $$repo | sed 's/.*\/\(.*\)\.git/\1/'); \
		if [ ! -d $(SRC_DIR)/$$repo_name ]; then \
			git clone $$repo $(SRC_DIR)/$$repo_name; \
		fi; \
	done

dirs-create: ## Create expected directories
	@for dir in $(DIRS_TO_CREATE_IN_HOME); do \
		mkdir -pv $(HOME)/$$dir; \
	done

softlinks-create: softlinks-remove dirs-create ## Create all softlinks
	@rm -f $(STATE_FILE); \
	for pair in $(LINKS_FROM_SDE_TO_HOME); do \
		src=$${pair%%:*}; \
		dest=$${pair##*:}; \
		ln -svf $(SDE_DIR)/$$src $(HOME)/$$dest; \
		echo $(HOME)/$$dest >> $(STATE_FILE); \
	done

softlinks-remove: ## Remove all softlinks
	@if [ -f $(STATE_FILE) ]; then \
		while IFS= read -r dest; do \
			if [ -h "$$dest" ]; then \
				rm -v "$$dest"; \
			fi; \
		done < $(STATE_FILE); \
		rm -f $(STATE_FILE); \
	else \
		for pair in $(LINKS_FROM_SDE_TO_HOME); do \
			dest=$${pair##*:}; \
			if [ -h $(HOME)/$$dest ]; then \
				rm -v $(HOME)/$$dest; \
			fi; \
		done \
	fi
