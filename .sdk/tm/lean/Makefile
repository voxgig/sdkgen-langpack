.PHONY: test build lint clean corpus smoke ffi exe

# Build every lean_lib and lean_exe declared in lakefile.toml. `ffi` first:
# the secrets feature's plugin groups bind libcurl through two C stubs that
# Lake's TOML manifest cannot compile itself (see the SECRETS FFI note at the
# bottom); with no plugin group selected it is a no-op.
build: ffi
	lake build

# Run the generated test suites. `corpus omnismoke` proves the VENDORED
# @voxgig/omni engine itself is alive (and can still FAIL), `runner` drives
# the SDK pipeline and the generated entity/direct tests, `clean` the
# secret-redaction sweep, `feature` the feature suite, `pipeline` the
# request-shaping utilities driven directly, `call` whole calls over a
# transport of its own, `construction` a client built without a credential,
# `memory` what an operation leaves on the struct heap, `corpus primary` the
# shared primary-utility corpus, and `corpus structcorpus` the vendored
# voxgig/struct corpus. Any one exiting non-zero fails the target.
# The smoke test runs FIRST: a corpus suite that went green
# on a broken engine would prove nothing. When the model ships the secrets
# feature, `secrets` (test/feature/secrets/TSecrets.lean) runs last.
test: ffi
	@status=0; for exe in 'corpus omnismoke' 'runner' 'clean' 'feature' 'pipeline' 'call' 'construction' 'memory' 'corpus primary' 'corpus structcorpus'; do echo "lake exe $$exe"; lake exe $$exe || status=1; done; exit $$status
# #SecretsTest

corpus: ffi
	lake exe corpus structcorpus

# One executable by name, under the same environment `test` runs in
# (`make exe EXE=secrets`, `make exe EXE=corpus ARGS=primary`): the secrets
# ffi, when present, sets LEAN_CC for every lake invocation below, and a bare
# `lake exe` would not see it.
exe: ffi
	lake exe $(EXE) $(ARGS)

smoke: ffi
	lake exe corpus omnismoke

# "Lint": a clean build means the code type-checks.
lint: ffi
	lake build

clean:
	rm -rf .lake $(SECRETS_FFI)

# SECRETS FFI. The vendored sekreto plugins reach the network through
# `@[extern "sekreto_curl_fetch"]` (SekretoPlugins.Httpjson) and the wall
# clock through `@[extern "sekreto_epoch_seconds"]` (SekretoPlugins.Clock),
# both bound in src/feature/secrets/ffi/*.c. Lake's TOML manifest has no
# extern_lib, and its bundled clang compiles under -nostdinc so it cannot see
# <curl/curl.h>; the stubs are therefore compiled HERE with the system C
# compiler against the toolchain's own <lean/lean.h> - exactly upstream
# sekreto's recipe - and lakefile.toml's `moreLinkArgs` reads ONE response
# file, src/feature/secrets/ffi/link.rsp, that the rules below write with
# the objects, the machine's library directories and -lcurl -lssl -lcrypto:
# a lakefile is static, and where libcurl lives is not. The link itself runs
# through the SYSTEM compiler (LEAN_CC): the bundled clang links against the
# toolchain's own, older glibc, and the system libcurl needs the system one.
# Main_lean fills the marker below only when a plugin group is active, so an
# SDK without secrets, or with the four built-in kinds alone, defines nothing
# here and links neither the stubs nor -lcurl.
# #SecretsFfi
ffi: $(SECRETS_FFI)
