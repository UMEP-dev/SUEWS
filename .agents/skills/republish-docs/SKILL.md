---
name: republish-docs
description: Rebuild and republish the GitHub Pages documentation archive for an ALREADY-RELEASED SUEWS tag without cutting a new code release. Use when /docs/stable/ or /docs/X.Y.Z/ needs a fresh build of its tagged release archive via release-docs-archive.yml and pages-deploy.yml; note that revising doc content requires a separate release or docs-source backport mechanism because release-docs-archive.yml checks out refs/tags/<release_tag>.
---

# Republish released docs

Rebuild and re-upload the frozen documentation archive (`suews-docs-<X.Y.Z>.tar.gz`)
for an **already-released** SUEWS tag on GitHub Pages (`/docs/stable/` and
`/docs/<X.Y.Z>/`) without cutting a new code release. PyPI, Zenodo, and git tags
are untouched.

A new release uses `prep-release` instead (where `release-docs-archive.yml` must
be dispatched explicitly after `build-publish_to_pypi.yml` creates the GitHub
Release with `${{ github.token }}`). Read
`.claude/rules/docs/release-docs-sanity.md` first for the banner and
schema-label sanity rules.

## Scope limit: rebuilding vs revising content

`release-docs-archive.yml` always checks out `refs/tags/<X.Y.Z>` (an immutable
release tag). Running this workflow rebuilds the tagged sources as they existed
at `<X.Y.Z>` -- it does **not** incorporate documentation edits merged later to
`master`. If an already-released version requires content changes (for example,
fixing a stray `.dev` label inside the tagged source), either cut a new release
or add an explicit docs-source override/backport mechanism to
`release-docs-archive.yml` first.

## Procedure

### 1. Check `master` if also fixing future docs

If the issue also affects `latest` and future releases, fix it on `master` via
PR and run the stray-dev-label scan from `release-docs-sanity.md`:

```bash
git grep -nE 'schema 20[0-9]{2}\.[0-9]*\.dev|v20[0-9]{2}\.[0-9]*\.dev[0-9]|"version": "20[0-9]{2}\.[0-9]*\.dev' \
  origin/master -- docs/source/ \
  | grep -viE 'collapsing|development cycle|dev1\.\.|dev1.*dev14'   # want no output
```

### 2. Rebuild and re-upload the release docs archive

```bash
gh workflow run release-docs-archive.yml --ref master -f release_tag=<X.Y.Z> --repo UMEP-dev/SUEWS
```

This checks out `refs/tags/<X.Y.Z>`, asserts `get_version_from_git("<X.Y.Z>")`
has no `.dev` suffix, runs a clean Sphinx build with
`SUEWS_DOCS_BASE_URL=https://suews.io/docs` and
`SUEWS_DOCS_VERSION_MATCH=<X.Y.Z>`, verifies the development banner is absent,
and uploads `suews-docs-<X.Y.Z>.tar.gz` to the GitHub Release with `--clobber`.

### 3. Redeploy GitHub Pages

Once `release-docs-archive.yml` succeeds, trigger `pages-deploy.yml` so
`/docs/<X.Y.Z>/`, `/docs/stable/`, `/docs/switcher.json`, and `/releases/`
pick up the refreshed archive:

```bash
gh workflow run pages-deploy.yml --ref master --repo UMEP-dev/SUEWS
```

### 4. Verify the live site

```bash
curl -fsSL https://docs.suews.io/stable/inputs/forcing-data.html \
  | grep -c "built from a development version"    # want 0
curl -fsSL https://docs.suews.io/<X.Y.Z>/inputs/forcing-data.html \
  | grep -c "built from a development version"    # want 0
```

## Notes

- **Banner grep must be banner-specific.** Grep `built from a development
  version`, not the bare phrase `Development Version` (which legitimately
  appears in `installation.rst` and `searchindex.js`).
- **Both `stable/` and `<X.Y.Z>/` update together.** Unlike the retired Read
  the Docs setup, `pages-deploy.yml` always unpacks the uploaded release
  tarball into both `/docs/<X.Y.Z>/` and `/docs/stable/` (for the newest
  CalVer release) with no manual dashboard clicks and no tag force-moves.

## References

- `.github/workflows/release-docs-archive.yml` and `.github/workflows/pages-deploy.yml`
- `scripts/suews/assemble_docs_site.py` and `scripts/suews/build_releases_page.py`
- `.claude/rules/python/schema-versioning.md`
