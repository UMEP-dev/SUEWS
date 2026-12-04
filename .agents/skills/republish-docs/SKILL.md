---
name: republish-docs
description: Republish or revise the GitHub Pages documentation for an ALREADY-RELEASED SUEWS version without cutting a new code release. Use when /docs/stable/ (or a numbered /docs/X.Y.Z/) shows a "Development Version" banner, a stale .dev schema label, or any doc fix that must reach a published release. Rebuilds the frozen release archive with release-docs-archive.yml, redeploys with pages-deploy.yml, and verifies.
---

# Republish / revise released docs

Republish or refresh the frozen documentation archive (`suews-docs-<X.Y.Z>.tar.gz`)
for an **already-released** SUEWS version on GitHub Pages (`/docs/stable/` and
`/docs/<X.Y.Z>/`) without cutting a new code release. PyPI, Zenodo, and git tags
are untouched.

A new release uses `prep-release` instead (`release-docs-archive.yml` runs
automatically when the GitHub Release is published). Read
`.claude/rules/docs/release-docs-sanity.md` first for the banner and
schema-label sanity rules.

## Procedure

### 1. Fix the docs on master (PR)

If the fix must also reach `latest` and future releases, merge it to `master`
first. Run the stray-dev-label scan from `release-docs-sanity.md`:

```bash
git grep -nE 'schema 20[0-9]{2}\.[0-9]*\.dev|v20[0-9]{2}\.[0-9]*\.dev[0-9]|"version": "20[0-9]{2}\.[0-9]*\.dev' \
  origin/master -- docs/source/ \
  | grep -viE 'collapsing|development cycle|dev1\.\.|dev1.*dev14'   # want no output
```

### 2. Rebuild and re-upload the release docs archive

```bash
gh workflow run release-docs-archive.yml -f release_tag=<X.Y.Z> --repo UMEP-dev/SUEWS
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
