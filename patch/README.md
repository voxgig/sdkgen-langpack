# Patches awaiting a push with the `workflow` scope

A change under `.github/workflows/` can only be pushed by a credential
that holds GitHub's `workflow` scope. When a writing session does not
have that scope, the change travels here instead as a patch against
`main`, for a maintainer to apply and push.

Remove the patch in the same change that applies it, so this folder
holds only what is still pending.

## Pending patches

### `sdks-pair-basic.patch`

Adds the `pair` and `basic` models to the matrix of the `sdks` workflow,
`.github/workflows/sdks.yml`, so each target's job runs all five models
`test/sdks.js` generates, in place of three.

Both models put the API under HTTP Basic: `basic` sends the apikey and
the secret as one encoded pair, and `pair` also requires both. The
workflow left them out while their generated suites failed, on tests
that expected a raw token in the header. Those tests now expect what
HTTP Basic sends. In the change that carries this patch, `pair` and
`basic` pass for dart, haskell and lean where it was made, and the
other three models pass in its CI.

The matrix grows from nine jobs to fifteen. No test in this repository
reads the matrix, so nothing fails while the patch waits; the two models
are run by hand until it lands:

```sh
npm run sdks -- generate /tmp/sdks-pair pair
npm run sdks -- run dart /tmp/sdks-pair
```

Apply the patch with:

```sh
git switch main && git pull --ff-only
git am patch/sdks-pair-basic.patch
git rm -rq patch
git commit --amend --no-edit
git push origin main
```

The `git rm` and the amend delete this folder, which holds nothing else,
and fold the deletion into the applied commit.
