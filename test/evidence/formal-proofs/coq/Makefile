COQC ?= coqc
COQDEP ?= coqdep
VFILES = $(shell cat _CoqProject | grep '\.v$$')
VOFILES = $(VFILES:.v=.vo)

# Files that import coqprime require -native-compiler no
# (workaround for coq-bignums findlib plugin issue in nixpkgs Rocq 9.1.1)
COQPRIME_FILES = Ed25519GroupUniversal.v Ed25519AssocUniversal.v Ed25519CongruenceUniversal.v Ed25519CongruenceRight.v Ed25519PointAdd.v Ed25519ScalarMultCongruence.v Ed25519Encoding.v Ed25519ExtendedEncoding.v Ed25519ExtendedCofactor.v Ed25519ScalarMultPreserves.v Ed25519ScalarMultAddUniversal.v

all: $(VOFILES)
	@echo "Coq proofs: all checked."

# A file that coqc does not accept fails the build (UVX-SEC-001 D6): there is
# no SKIP.  A missing library (coqprime, ZArith) is a build that did not
# happen, which is a failure; build in the dev VM, where they are installed:
#   ./uv exec make -C test/evidence/formal-proofs/coq
%.vo: %.v
	@echo "Checking $<..."
	@if echo "$(COQPRIME_FILES)" | grep -qw "$<"; then \
		$(COQC) -native-compiler no -R . UmbraVox $< 2>&1; \
	else \
		$(COQC) -R . UmbraVox $< 2>&1; \
	fi

depend:
	$(COQDEP) -R . UmbraVox $(VFILES) > .depend 2>/dev/null || true

clean:
	rm -f *.vo *.vok *.vos *.glob .*.aux .depend

-include .depend

.PHONY: all clean depend
