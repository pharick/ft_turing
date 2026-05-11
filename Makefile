.DEFAULT_GOAL := help

help: ## Display this help message
	@echo "Usage: make [target]"
	@echo ""
	@echo "Available targets:"
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "  %-15s %s\n", $$1, $$2}'
	@echo ""
	@echo 'Example how to run:'
	@echo -e '  1. source shell.sh'
	@echo -e '  2. dune exec ft_turing ./res/palindrome.json "aabaa"'

NAME = ft_turing
OPAMROOT := $(PWD)/.opam
OPAM = $(shell if command -v opam > /dev/null; then echo "opam"; else echo "./.opam/opam"; fi)
DUNE = $(OPAM) exec -- dune  

all: byte native ## Build native and bytecode

byte: ## Compile with ocamlc (bytecode)
	@$(DUNE) build bin/main.bc
	@rm -f $(NAME).bc
	@cp _build/default/bin/main.bc $(NAME).bc

native: ## Compile with ocamlopt (native)
	@$(DUNE) build bin/main.exe
	@rm -f $(NAME)
	@cp _build/default/bin/main.exe $(NAME)

clean: ## Clean build artifacts
	@$(DUNE) clean

fclean: clean ## Clean everything including binaries
	@rm -f $(NAME) $(NAME).bc

re: fclean all

test: ## Run all tests
	@$(DUNE) test

format: ## Format all files
	@$(DUNE) build @fmt --auto-promote

install_opam: ## Install opam
	@if command -v opam > /dev/null; then \
		echo "OPAM found in system PATH."; \
		elif [ -f "./.opam/opam" ] && [ -x "./.opam/opam" ] && ./.opam/opam --version > /dev/null 2>&1; then \
		echo "OPAM binary already exists locally and is functional."; \
	else \
		mkdir -p ./.opam; \
		echo "OPAM not found or local binary broken. Downloading..."; \
		curl -fsSL https://raw.githubusercontent.com/ocaml/opam/master/shell/install.sh > install.sh; \
		chmod +x install.sh; \
		./install.sh --download-only; \
		mv opam-* ./.opam/opam; \
		chmod +x ./.opam/opam; \
		rm install.sh; \
		echo "OPAM local installation complete."; \
	fi

init_env: install_opam ## Create environment .opam and switch _opam
	@if  [ -d ./.opam/default/ ] || [ -d ./_opam/ ]; then \
		echo "Environment already exists. Skipping initialization."; \
	else \
		echo "Initializing new local opam environment..."; \
		$(OPAM) init --disable-sandboxing --no-setup --yes --root $(OPAMROOT); \
		$(OPAM) switch create ./ ocaml-base-compiler.5.4.1 --no-install --yes --root $(OPAMROOT); \
	fi

install_deps: init_env ## Install all required packages to a local switch _opam
	@if ! ls ./?*.opam >/dev/null 2>&1; then \
		echo "Error: No .opam file found. Create one first!"; \
	else \
		$(OPAM) install . --deps-only --with-test --with-doc --with-dev-setup --yes --root $(OPAMROOT); \
		echo "export OPAMROOT=$(PWD)/.opam; export PATH=\$$OPAMROOT:\$$PATH; eval \$$(opam env)" > ./shell.sh; \
		echo "To enter project shell run:"; \
		echo "		source shell.sh"; \
	fi

init: install_deps ## Install and setup everything required to run a project

clean_env: ## Delete project environment .opam and _opam
	@rm -rf .opam _opam

.PHONY: all help byte native clean fclean re test format install_opam init_environment install_deps init clean_env
