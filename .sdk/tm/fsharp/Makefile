.PHONY: test build clean publish

SUITE := test/bin/Debug/net8.0/ProjectNameSDKTest.dll

# No build server outlives a recipe.
test:
	dotnet build --disable-build-servers test/ProjectNameSDKTest.fsproj
	dotnet $(SUITE)

build:
	dotnet build --disable-build-servers ProjectNameSDK.fsproj

clean:
ifeq ($(OS),Windows_NT)
	-dotnet clean ProjectNameSDK.fsproj
	-dotnet clean test/ProjectNameSDKTest.fsproj
else
	rm -rf bin obj test/bin test/obj
endif

# A version is published by its git tag: there is no step here that packs it and
# uploads it to NuGet. Under the boru vault, which injects the GitHub token so that
# nothing lands on disk or in an argument:
#   boru vault exec --for=github=<alias> -- make publish
# boru's `--dry-run` injects a filler token, for a run that pushes nothing.
VERSION = $(shell cat VERSION)
TAG := RELEASETAG
BORU_DRY_RUN_FILLER := BORU-DRY-RUN-FILLER-NOT-A-REAL-SECRET
publish: test
	@if git rev-parse -q --verify "refs/tags/$(TAG)" >/dev/null; then \
	  echo "tag $(TAG) already exists: raise VERSION first"; exit 1; fi
	@set -e; \
	token="$${GITHUB_TOKEN:-$$GH_TOKEN}"; \
	if [ "$$token" = "$(BORU_DRY_RUN_FILLER)" ]; then \
	  echo "[dry-run] boru filler token detected: would tag $(TAG); nothing pushed."; \
	  exit 0; \
	fi; \
	if [ -z "$(TAG)" ]; then echo "No release tag: the model cuts none for this package."; exit 0; fi; \
	git tag -a "$(TAG)" -m "fsharp v$(VERSION)"; \
	url=$$(git remote get-url origin | sed -E 's#^git@github.com:#https://github.com/#'); \
	if [ -n "$$token" ] && printf '%s' "$$url" | grep -q '^https://github.com/'; then \
	  hdr="AUTHORIZATION: basic $$(printf 'x-access-token:%s' "$$token" | base64 | tr -d '\n')"; \
	  git -c http.extraheader="$$hdr" push "$$url" "$(TAG)"; \
	else \
	  git push origin "$(TAG)"; \
	fi; \
	echo "Tagged $(TAG)."
