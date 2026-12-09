---
name: republish-docs
description: Rebuild or revise and republish the GitHub Pages documentation archive (HTML and PDF) for an ALREADY-RELEASED SUEWS tag without cutting a new code release. Use when /docs/stable/ or /docs/X.Y.Z/ needs a fresh build of its tagged release archive, a PDF backfill (`pdf_only=true`), or a post-release documentation revision (`docs_ref` + `docs_revision`) via release-docs-archive.yml and pages-deploy.yml.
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

## Scope: rebuilding vs revising content

`release-docs-archive.yml` defaults to `refs/tags/<X.Y.Z>` (the immutable release tag). To **revise** documentation for an already-released software version without cutting a new code release, PyPI upload, or Zenodo DOI:

1. Create a docs backport branch from the release tag (`git checkout -b docs/<X.Y.Z> <X.Y.Z>`) and commit or cherry-pick the doc changes there so auto-generated YAML/API reference pages still match the released `supy==<X.Y.Z>` code. (Passing `docs_ref=master` is only appropriate when no code or schema changes have landed since `<X.Y.Z>`.)
2. Dispatch `release-docs-archive.yml` with `-f release_tag=<X.Y.Z> -f docs_ref=docs/<X.Y.Z> -f docs_revision=doc1` (incrementing `doc1`, `doc2`, ... on subsequent revisions).
3. This keeps the software version clean (`<X.Y.Z>`, banner-free), stamps `<X.Y.Z> (docs doc1)` on the PDF cover (and in the HTML footer + revision commit link on releases whose `conf.py` supports `SUEWS_DOCS_REVISION` and `SUEWS_DOCS_COMMIT_REF`), refreshes `suews-docs-<X.Y.Z>.tar.gz` and `suews-docs-<X.Y.Z>.pdf` on the existing GitHub Release, and archives `suews-docs-<X.Y.Z>-doc1.pdf` without overwriting any previously published revision snapshot. For historical tags cut before `SUEWS_DOCS_VERSION_REF` (`<= 2026.4.3`), cherry-pick both ref-aware `get_ver_git.py` and the `docs/source/conf.py` revision-env hunk onto `docs/<X.Y.Z>` first (the workflow fails fast if either is absent); for `2026.6.5`, cherry-picking `SUEWS_DOCS_COMMIT_REF` / `SUEWS_DOCS_REVISION` is optional and adds the revision commit link to the HTML footer.

## Procedure

### 1. Check `master` if also fixing future docs

If the issue also affects `latest` and future releases, fix it on `master` via
PR and run the stray-dev-label scan from `release-docs-sanity.md`:

```bash
git grep -nE 'schema 20[0-9]{2}\.[0-9]*\.dev|v20[0-9]{2}\.[0-9]*\.dev[0-9]|"version": "20[0-9]{2}\.[0-9]*\.dev' \
  origin/master -- docs/source/ \
  | grep -viE 'collapsing|development cycle|dev1\.\.|dev1.*dev14'   # want no output
```

### 2. Rebuild, backfill PDF, or revise the release docs archive

```bash
# Standard rebuild (HTML + PDF from refs/tags/<X.Y.Z>):
gh workflow run release-docs-archive.yml --ref master -f release_tag=<X.Y.Z> --repo UMEP-dev/SUEWS

# PDF backfill only (preserves existing HTML tarball):
gh workflow run release-docs-archive.yml --ref master -f release_tag=<X.Y.Z> -f pdf_only=true --repo UMEP-dev/SUEWS

# Post-release docs revision from a docs/<X.Y.Z> branch:
gh workflow run release-docs-archive.yml --ref master -f release_tag=<X.Y.Z> -f docs_ref=docs/<X.Y.Z> -f docs_revision=doc1 --repo UMEP-dev/SUEWS
```

This checks out `docs_ref` (or `refs/tags/<X.Y.Z>`), asserts `get_version_from_git("<X.Y.Z>")`
has no `.dev` suffix, runs a clean Sphinx HTML + XeLaTeX PDF build with
`SUEWS_DOCS_BASE_URL=https://suews.io/docs` and
`SUEWS_DOCS_VERSION_MATCH=<X.Y.Z>`, verifies the development banner is absent and
the PDF is valid, uploads canonical assets `suews-docs-<X.Y.Z>.tar.gz` and
`suews-docs-<X.Y.Z>.pdf` to the GitHub Release with `--clobber`, and (when
`docs_revision` is set) uploads the immutable revision snapshot
`suews-docs-<X.Y.Z>-<docs_revision>.pdf` without `--clobber`.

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
