# Releases

Reactivegas publishes **provisional milestone artifacts**. Every GitHub release
this pipeline creates is marked a *prerelease*, and the single asset it carries
is the program built by `coordinator/flake.nix`: server, command line and web
page, with the libraries they need. It exists so that a group can be run by
someone with no source checkout. It is not a general availability release and
carries no stability or support guarantee.

## The version authority

`.release-please-manifest.json` is the **sole** source of the release version.
Everything else is derived from it:

| Artifact | Value | Derived how |
| --- | --- | --- |
| `.release-please-manifest.json` | `2.0.0-alpha.1` (SemVer) | authoritative |
| `reactivegas.cabal`, `coordinator/reactivegas-coordinator.cabal` | `2.0.0.0` (Cabal PVP) | `scripts/release/sync-cabal-version` |
| Git tag / GitHub release | `v<manifest version>` | Release Please |

Versions follow each other as `2.0.0-alpha`, `2.0.0-alpha.1`, `2.0.0-alpha.2`. A
Cabal version cannot carry the label, so it is `x.y.z.0`, and the packaging writes
the full version of the manifest into the program: `reactivegas --version` says
`2.0.0-alpha.1`. Both are strict: `01.2.3` is not a version. The two releases before
`2.0.0-alpha` were numbered by the year of the program this one replaces. CI runs
`scripts/release/check-release-version` on every push and pull request and
**fails** when the two disagree, printing both observed versions on success so a
green run still shows what it compared:

```console
$ scripts/release/check-release-version .release-please-manifest.json reactivegas.cabal
manifest version:       2.0.0-alpha.1 (.release-please-manifest.json)
cabal version:          2.0.0.0 (reactivegas.cabal)
expected cabal version: 2.0.0.0
release version seam: manifest and Cabal agree
```

Never edit the Cabal `version:` field by hand.

## Cutting a release

Publication takes **two separate merges**, and merging the first publishes
nothing.

1. **Land conventional commits on `master`.** `feat:` and `fix:` commits cause
   Release Please to open or update the release pull request
   `release-please--branches--master`, carrying the manifest bump and changelog.

2. **Recover that pull request's checks — synchronization first.** Release
   Please opens it as the `github-actions` bot using `GITHUB_TOKEN`, and GitHub
   does **not** run workflows on bot-created pull requests. The branch therefore
   arrives with a bumped manifest, a *stale* Cabal version, and zero checks.
   This repository has no organization App and no long-lived personal token, so
   the no-secret recovery is two manual dispatches, **in this order**:

   ```console
   # 1. propagate the bumped manifest version into reactivegas.cabal
   gh workflow run "Sync Cabal version" --ref release-please--branches--master
   # 2. only then run the checks, which include the drift guard
   gh workflow run CI --ref release-please--branches--master
   gh run list --branch release-please--branches--master
   ```

   The order is not cosmetic. Dispatching CI first produces a red
   `Check the manifest/Cabal version seam` step that nothing on the branch can
   clear, because the synchronization workflow never fires on a bot-created
   pull request by itself. Diagnose a stuck pull request with
   `gh pr view <number> --json mergeable,mergeStateStatus,statusCheckRollup`.

3. **Merge the release pull request.** This is the authorization point for
   publication and needs milestone-owner approval. Merging it makes the next
   `Release` run on `master` create the `v<version>` tag and GitHub release.

4. **Wait for the publish job.** `publish-linux` runs only when Release
   Please reports `release_created == 'true'`. It checks out the emitted
   `tag_name` — not `master` — marks the release a prerelease, packages the
   bundle, and uploads it.

## The published asset

Exactly one asset per release, `reactivegas-<tag>-linux-x86_64.tar.gz`, holding
one folder, `reactivegas`, with `bin/reactivegas` (the entrypoint), its libraries,
the web page, and `PROVISIONAL.md`, which declares the tag and the commit the
archive was built for. `scripts/release/package-release-artifact`
builds it, and the same command runs locally, on pull requests, and in the
release workflow:

```console
$ scripts/release/package-release-artifact my-try /tmp/release
```

It refuses a checkout with uncommitted changes, and a version tag that is not the
commit checked out. It runs `bin/reactivegas --version`
on the staged tree with an empty environment and requires it to name the commit
being packaged, then extracts the archive it just wrote, checks that its files are
**byte-identical** to the ones it ran, and runs the extracted program again. Finally it submits
its own output directory to `scripts/release/validate-release-artifact` — the
same command a stranger runs on a download — so the producer cannot ship bytes
the consumer would reject. If that identity check fails the packager deletes the
archive it built: a run that cannot prove which release it made leaves nothing
uploadable behind.

On pull requests and before every upload, `scripts/release/try-release-artifact`
takes that archive from election to refund: by command line in a bare container
without Nix or network, and by three people in three browsers. The release job also
runs every check of `coordinator/flake.nix` at the released commit.

## Fetching the release as a stranger

The acceptance boundary is a download from GitHub into a clean directory outside
any checkout. A workflow artifact or a local Nix store path does not count.

```console
$ TAG=v2.0.0-alpha
$ ASSET="reactivegas-$TAG-linux-x86_64.tar.gz"
$ mkdir /tmp/reactivegas-stranger && cd /tmp/reactivegas-stranger
$ gh release download "$TAG" --repo paolino/reactivegas --pattern "$ASSET"
$ CHECKOUT=/path/to/reactivegas   # any checkout of the tag; the script is standalone bash
$ "$CHECKOUT"/scripts/release/validate-release-artifact "$TAG" .
$ mkdir extracted && tar -xzf "$ASSET" -C extracted
$ ./extracted/reactivegas/bin/reactivegas --version
$ "$CHECKOUT"/scripts/release/stranger-journey ./extracted/reactivegas/bin/reactivegas ./people
```

Run the validator **before** extracting: it enumerates the whole directory and
requires it to hold exactly the one expected asset, which stops being true once
`extracted/` exists.

**Never select the asset with a wildcard.** A pattern like
`reactivegas-*-linux-x86_64.tar.gz` matches another release's asset just
as well, and a genuine archive for the wrong tag downloads, extracts and smokes
perfectly — so the check passes while proving nothing about the tag you asked
for.

**And never reconcile the declared tag with a substring test.** Grepping
`PROVISIONAL.md` for the requested tag looks like an identity check and is not
one: requested `v2.0.0-alpha` is a prefix of declared `v2.0.0-alpha.1`, so a
genuine archive built for a neighbouring tag passes it. That exact bug shipped
here once. `validate-release-artifact` is the identity decision instead:
requested tag, filename tag, and exactly one complete declaration record in
`PROVISIONAL.md`, compared for **full equality**, with a missing, duplicated,
extra, or prefix/suffix-colliding record all rejected. It also fails on any
unrelated extra file in the directory, because "a matching asset is present" is
a weaker claim than "this asset is all there is".

The ticket gate automates exactly that sequence, including the identity
reconciliation: `./gate.sh stranger-fetch v2.0.0-alpha`, or
`./gate.sh validate-stranger-dir v2.0.0-alpha <directory>` against an
already-downloaded directory.

## Safety properties

The `Release` workflow has no `pull_request` trigger, so a pull request can
never publish; the publish job is gated on `release_created`, so a `master` push
that creates no release uploads nothing; and the asset is built from the emitted
tag, so its provenance is immutable.
`scripts/release/check-release-wiring` asserts each of these structurally on
every CI run, and `--self-test` seeds a deliberate defect against each assertion
to prove it can still fail.
