# Releases

A release is one archive holding the whole program: server, command line and web
page, with the libraries they need. It is for whoever runs a group without
building anything: see [Installation](installation.md). The releases from
`2.0.0-alpha` on are alpha versions, as their names say, with no promise of support or of compatibility with
later ones. To check that the archive you downloaded is the
one you asked for, see
[Fetching the release as a stranger](#fetching-the-release-as-a-stranger). From
[The version authority](#the-version-authority) on, this page is for whoever makes
the releases.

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

The output folder must hold nothing else: the last check below wants the one
archive and no other file.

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
tries that archive: from election to refund by command line in a bare container
without Nix or network, then in the browser journeys, half of them on a pull
request and all of them before an upload. The release job also runs every check of
`coordinator/flake.nix` at the released commit.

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

### Whether it is what GitHub built

The validator says that the archive is the one of its tag. Two more commands say where
it comes from. They need GitHub's `gh` and nothing of this repository:

```console
$ gh release verify-asset "$TAG" "$ASSET" --repo paolino/reactivegas
$ gh attestation verify "$ASSET" --repo paolino/reactivegas \
    --signer-workflow paolino/reactivegas/.github/workflows/release.yml \
    --source-ref refs/heads/master
```

- The first says that this is the file published under that tag. It holds for the
  releases published while *immutable releases* is on in the settings of the
  repository: neither their files nor their tag can be replaced afterwards.
- The second says that the `Release` workflow of this repository built it. The workflow
  signs the hash of the archive in a public log before it uploads it.

For older releases both find no attestation and fail; for one uploaded by hand the second does.
Neither says that the program is good: whoever can write to the repository can publish
another release. With the setting on, they cannot put another file under the same name.

The hash of each file of the web page is signed as well, so the page a server sends can
be compared with the released one, file by file:

```console
$ curl -sSfo index.js https://gas.example.org/index.js
$ gh attestation verify index.js --repo paolino/reactivegas \
    --signer-workflow paolino/reactivegas/.github/workflows/release.yml \
    --source-ref refs/heads/master
```

This passes for a file of any signed release. It checks what the server sent to that
command: it can send something else to a browser.
`scripts/release/release-hashes "$TAG" .` prints the same list from an archive.

## The version authority

`.release-please-manifest.json` is the **sole** source of the release version.
Everything else is derived from it:

| Artifact | For version `2.0.0-alpha` | Derived how |
| --- | --- | --- |
| `.release-please-manifest.json` | `2.0.0-alpha` (SemVer) | authoritative |
| `reactivegas.cabal`, `coordinator/reactivegas-coordinator.cabal` | `2.0.0.0` (Cabal PVP) | `scripts/release/sync-cabal-version` |
| Git tag / GitHub release | `v<manifest version>` | Release Please |

Versions follow each other as `2.0.0-alpha`, `2.0.0-alpha.1`, `2.0.0-alpha.2`. A
Cabal version cannot carry the label, so it is `x.y.z.0`, and the packaging writes
the full version of the manifest into the program: `reactivegas --version` says
`2.0.0-alpha` for that release. Both are strict: `01.2.3` is not a version. The two releases before
`2.0.0-alpha` were numbered by the year of the program this one replaces. CI runs
`scripts/release/check-release-version` on every push to `master` and every pull
request into it, for both Cabal files, and **fails** when the two disagree,
printing both observed versions on success so a green run still shows what it
compared. At the tag `v2.0.0-alpha`:

```console
$ scripts/release/check-release-version .release-please-manifest.json reactivegas.cabal
manifest version:       2.0.0-alpha (.release-please-manifest.json)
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

3. **Merge the release pull request.** This is the decision to publish, and it
   is the maintainer's. Merging it makes the next `Release` run on `master`
   create the `v<version>` tag and a draft of the GitHub release, which only those
   who can write to the repository see.

4. **Wait for the publish job.** `publish-linux` runs only when Release
   Please reports `release_created == 'true'`. It checks out the emitted
   `tag_name` — not `master` — packages the bundle, checks and tries it, signs the
   hashes of the archive and of the page in it, uploads it, and only then shows the
   release, as the latest one. With *immutable releases* on, that is when its files
   and its tag are locked: what is wrong afterwards takes a new version.

## If the publish job fails

The tag exists and the release is still a draft: nobody is offered a release
without its archive. Do not show the draft by hand before the archive is on it.

- A failure that a second try may cure (a runner, a download, the network):
  `gh run rerun <run> --failed`.
- A failure that only an upload by hand can get past, from a clean checkout of
  the tag:

  ```console
  $ TAG=v2.0.0-alpha
  $ git fetch origin tag "$TAG" && git switch --detach "$TAG"
  $ scripts/release/package-release-artifact "$TAG" /tmp/release
  $ nix flake check ./coordinator
  $ scripts/release/try-release-artifact "$TAG" /tmp/release
  $ gh release upload "$TAG" "/tmp/release/reactivegas-$TAG-linux-x86_64.tar.gz" --clobber
  $ gh release edit "$TAG" --draft=false --prerelease=false --latest
  ```

  An archive uploaded this way is not signed by the workflow, and `gh attestation
  verify` says so.

- A failure in the program itself: the tag stays where it is. Delete the draft
  with `gh release delete "$TAG"`, repair on `master`, and publish the next
  version the same way.

## Safety properties

The `Release` workflow has no `pull_request` trigger, so a pull request can
never publish; the publish job is gated on `release_created`, so a `master` push
that creates no release uploads nothing; the asset is built from the emitted
tag, so its provenance is immutable; its hashes are signed before it is uploaded;
and the release is a draft until the asset is on it.
`scripts/release/check-release-wiring` asserts each of these structurally on
every CI run, and `--self-test` seeds a deliberate defect against each assertion
to prove it can still fail.
