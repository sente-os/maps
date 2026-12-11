OPAM := opam exec --switch=maps --

.PHONY: setup build test lint

setup:
	@opam switch list --short | grep -qx maps || opam switch create maps --empty -y
	opam repo add open-opam https://github.com/open-opam/opam-repository.git --switch=maps --rank=1
	opam install . --switch=maps --deps-only --with-test --with-dev-setup -y

build:
	$(OPAM) dune build @all

test:
	$(OPAM) dune test --force

lint:
	$(OPAM) dune build @all
	$(OPAM) dune build --profile release @all
	$(OPAM) dune build @fmt
	$(OPAM) litany check
