# Patches awaiting a push with the `workflow` scope

A change under `.github/workflows/` can only be pushed by a credential
that holds GitHub's `workflow` scope. When a writing session does not
have that scope, the change travels here instead as a patch against
`main`, for a maintainer to apply and push.

Remove the patch in the same change that applies it, so this folder
holds only what is still pending.

## Pending patches

### `sdks-lean-libcurl.patch`

Installs the libcurl and OpenSSL development files in the lean job of the
`sdks` workflow, `.github/workflows/sdks.yml`, before that job generates,
and sets `SDKS_LIBCURL=required` on its Generate step.

`test/sdks.js` generates every SDK with every secrets plugin group on, so
each suite compiles the vendored sekreto and plugin sources those groups
ship. lean's groups compile C against libcurl, and the runner image carries
no libcurl development files. Until this patch lands, the lean job builds
lean without its groups and warns that their sources went uncompiled, so the
job stays green; dart and haskell build theirs either way. With the patch,
the lean job compiles and tests them, and a lean SDK generated without them
fails the job instead of warning.

Apply it with:

```sh
git am patch/sdks-lean-libcurl.patch
```

Then delete this folder, which holds nothing else, and fold the deletion
into the applied commit with `git commit --amend`.
