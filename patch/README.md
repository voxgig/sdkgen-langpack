# Patches awaiting a push with the `workflow` scope

A change under `.github/workflows/` can only be pushed by a credential
that holds GitHub's `workflow` scope. When a writing session does not
have that scope, the change travels here instead as a patch against
`main`, for a maintainer to apply and push.

Remove the patch in the same change that applies it, so this folder
holds only what is still pending.

## Pending patches

### `sdks-pair-basic.patch`

Adds the `pair`, `basic` and `bare` models to the matrix of the `sdks`
workflow, `.github/workflows/sdks.yml`, so each target runs all
seventeen models that `test/sdks.js` generates, in place of fourteen.

`pair` and `basic` put the API under HTTP Basic alone: `basic` sends the
username and the password as one encoded pair, and `pair` also requires
both. No other model does: `signing` and `signing-required` have HTTP
Basic beside a signer. `bare` is the smallest project there is, with no
feature beside `test`. A test that takes another feature for granted
fails there alone.

The matrix grows from 42 jobs to 51. No test in this repository reads
the matrix, so nothing fails while the patch waits; the three models are
run by hand until it lands:

```sh
npm run sdks -- generate /tmp/sdks-bare bare
npm run sdks -- run dart /tmp/sdks-bare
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
