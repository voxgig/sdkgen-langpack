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

# Heap caps, so a compile or a test that runs away fails with a heap overflow
# instead of swapping. Raise either in the environment or on the command line
# (make test GHC_HEAP=6g); GHCRTS=-M<size> raises the runner's too.
GHC_HEAP ?= 3g
RUNNER_HEAP ?= 512m

# Build and run the full SDK test suite + vendored struct corpus. The runner
# reads the shared spec at ../.sdk/test/test.json (run from this directory).
# The corpus can be newer than the struct port, and a case the port cannot
# settle may allocate without bound: under the heap cap it fails as one case.
test:
	@mkdir -p $(BUILDDIR)
	ghc +RTS -M$(GHC_HEAP) -RTS -O0 -rtsopts -with-rtsopts=-M$(RUNNER_HEAP) $(HSPATH) -outputdir $(BUILDDIR) -o $(BUILDDIR)/runner test/Runner.hs $(HSLINK)
	$(BUILDDIR)/runner

# Type-check only (a clean compile = pass).
build:
	ghc +RTS -M$(GHC_HEAP) -RTS -fno-code $(HSPATH) test/Runner.hs

clean:
	rm -rf $(BUILDDIR) src/*.hi src/*.o test/*.hi test/*.o
