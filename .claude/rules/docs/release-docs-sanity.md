---
paths:
  - docs/**/*
---

# Release-time docs sanity check

Rules for verifying that the **published release documentation** carries no
stray development (`.dev`) markers. Run this check whenever cutting a release
(see `.agents/skills/prep-release/SKILL.md`) and whenever rebuilding the
published archive of an already-released version.

Both failures below shipped after 2026.6.5 despite passing every other gate.

---

## The two things to check

### 1. No "Development Version" banner on the release build

`docs/source/conf.py` adds a "Development Version" announcement banner to every
page when the resolved version string contains `.dev`
(`is_dev_version = ".dev" in git_version_string`). The version comes from
`get_ver_git.py::get_version_from_git`, to which `docs/source/conf.py` passes
the `SUEWS_DOCS_VERSION_REF` environment variable as the git ref. [fact: git grep -n "def get_version_from_git" get_ver_git.py && git grep -n "get_version_from_git(docs_version_ref)" docs/source/conf.py]

- The rolling **`latest`** docs (built from `master` by `pages-deploy.yml`
  with `SUEWS_DOCS_VERSION_MATCH=latest`) **should** show the PyData
  development-version warning banner -- they are a development build. That is
  correct.
- The **`stable`** and numbered-release docs **must not**. Each published
  release is archived by `release-docs-archive.yml` at its git tag with
  `SUEWS_DOCS_VERSION_REF=<release-tag>` and `SUEWS_DOCS_VERSION_MATCH=<release-tag>`,
  so the version resolves clean (e.g. `2026.6.5`) and no dev banner is emitted.

**How it is produced:** the `release-docs-archive.yml` workflow builds clean
HTML from `refs/tags/<release-tag>`, asserts the built HTML lacks the
development banner, and uploads `suews-docs-<release-tag>.tar.gz` to the GitHub
Release. Because `build-publish_to_pypi.yml` creates the GitHub Release with
`${{ github.token }}` (whose `release: published` event does not trigger other
workflows), dispatch `release-docs-archive.yml --ref master -f release_tag=<release-tag>`
explicitly after automated release creation (`on: release: types: [published]`
fires only for releases published manually or with a separate token). Running
`pages-deploy.yml --ref master` then assembles all release tarballs into
`/docs/`, aliases the newest CalVer release to `/docs/stable/`, refreshes
`/docs/switcher.json`, and regenerates `/releases/`.

**Manual check** (after `pages-deploy.yml` finishes). Grep the banner-specific
sentence, not the bare phrase "Development Version" -- the latter legitimately
appears in `installation.rst` (TestPyPI dev builds) and `searchindex.js`:

```bash
# Should print 0 for the stable/release build
curl -fsSL https://docs.suews.io/stable/inputs/forcing-data.html \
  | grep -c "built from a development version"
```

### 2. No `.dev` in user-facing schema labels

The released `CURRENT_SCHEMA_VERSION` must be a plain CalVer label (e.g.
`2026.5`, never `2026.5.devN`). This is already enforced for the constant by the
"Release-PR collapse step" in `.claude/rules/python/schema-versioning.md`. Two
things derive from it:

- **The exported JSON Schema.** No copy is committed (it was retired from
  `docs/source/inputs/tables/schema.json`) [decision: software maintainer, 2026-12-01];
  `suews schema export` derives its `title`, `version`, `$id`, and
  `schema_version` from `CURRENT_SCHEMA_VERSION` on every run, so it cannot lag
  [fact: git grep -n 'version = version or CURRENT_SCHEMA_VERSION' src/supy/data_model/configuration/publisher.py].
  At release time, export it to a scratch path and confirm it carries the
  released label [procedure: Principle 1]:

  ```bash
  suews schema export -o "${TMPDIR:-/tmp}/suews-schema.json"
  grep -nE '"(version|schema_version|title)": "[^"]*\.dev' "${TMPDIR:-/tmp}/suews-schema.json"   # want no output
  ```

- **Prose that cites a dev label as the "since" version.** A feature that landed
  in, say, `2026.5.dev7` ships to users as `2026.5`; docs must say
  "Since schema 2026.5", not "Since schema 2026.5.dev7".

---

## Keep-vs-fix: do NOT scrub legitimate cycle narration

Not every `.dev` in the docs is wrong. Historical narration of the **collapsed
dev cycle** is correct and must be kept:

- `.github/releases/<release>.md`,
  `dev-ref/schema/schema_versioning.rst`, and
  `docs/source/inputs/transition_guide.rst` legitimately say things like
  "collapsing the `2026.5.dev1`..`2026.5.dev14` development cycle".
- `docs/source/installation.rst` TestPyPI examples use package `.dev0`/`.dev1`
  versions -- unrelated to the schema.
- The exported JSON Schema's description string also narrates the collapse
  ("Released schema for 2026.6.5 (collapsed from the 2026.5.dev1..dev14
  cycle)") -- that is the generator's own output and is correct
  [fact: git grep -n "collapsed from" src/supy/data_model/configuration/version.py].

Only fix a dev label that is presented as a **current, user-facing schema
version** (a "since X" or the artefact's own `version`/`title`/`schema_version`
fields).

**Scan command** (flags stray labels across any `20XX.` year, excludes legitimate narration): [decision: software maintainer, 2026-11-17]

```bash
grep -rnE 'schema 20[0-9]{2}\.[0-9]*\.dev|v20[0-9]{2}\.[0-9]*\.dev[0-9]|"version": "20[0-9]{2}\.[0-9]*\.dev' \
  docs/source/ | grep -viE 'collapsing|development cycle|dev1\.\.|dev1.*dev14'
```

Any line this prints is a stray dev label to fix.

---

Procedures that apply this check: `prep-release` (steps 6a and 11a) at
release time, and `republish-docs` when rebuilding an already-released
version's archive.

## Related

- `.claude/rules/python/schema-versioning.md` -- "Release-PR collapse step",
  "Pre-release gate" (the constant-level collapse this check complements).
- `.github/workflows/release-docs-archive.yml` -- builds and uploads clean
  `suews-docs-<tag>.tar.gz` archives to GitHub Releases.
- `.github/workflows/pages-deploy.yml` -- assembles `/docs/` (`stable/`,
  `latest/`, archived releases, `switcher.json`, redirects) and `/releases/`
  on GitHub Pages.
