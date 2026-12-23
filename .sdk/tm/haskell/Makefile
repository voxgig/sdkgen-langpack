# ProjectName SDK — Haskell build/test.
# Requires GHC (`ghc`) on PATH. No third-party dependencies (only the GHC
# boot libraries: base, containers, array, text, time). The vendored voxgig struct
# port lives under src/ (VoxgigStruct.hs + Vregex.hs).

.PHONY: test build clean

BUILDDIR := .hsbuild
# A feature may add include paths, and C sources that link a system library.
HSPATH := -isrc -itest -itest/vendor/omni
HSLINK :=
# #SecretsMake

# The compiler's own heap cap, so a module too large to compile fails with a
# heap overflow rather than taking the machine. GHC_HEAP=<size> raises it.
GHC_HEAP ?= 3g
GHC := ghc +RTS -M$(GHC_HEAP) -RTS

# Build and run the full SDK test suite + vendored struct corpus. The runner
# reads the shared spec at ../.sdk/test/test.json (run from this directory).
# The corpus can be newer than the struct port, and a case the port cannot
# settle may allocate without bound: under the heap cap it fails as one case.
# GHCRTS=-M<size> raises the cap.
test:
	@mkdir -p $(BUILDDIR)
	$(GHC) -O0 -rtsopts -with-rtsopts=-M512m $(HSPATH) -outputdir $(BUILDDIR) -o $(BUILDDIR)/runner test/Runner.hs $(HSLINK)
	$(BUILDDIR)/runner

# Type-check only (a clean compile = pass).
build:
	$(GHC) -fno-code $(HSPATH) test/Runner.hs

clean:
	rm -rf $(BUILDDIR) src/*.hi src/*.o test/*.hi test/*.o
