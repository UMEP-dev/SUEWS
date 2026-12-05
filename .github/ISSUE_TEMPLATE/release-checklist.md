---
name: Release Checklist
about: SUEWS release checklist. ONLY FOR DEVELOPERS!
title: 'Release YYYY.M.D: [Feature Name]'
labels: '1-maintenance,2-meta:release'
assignees: ''

---
**Version**: YYYY.M.D
**Title**: [Feature Name]
**Why**: <!-- Significant feature / critical fixes / teaching / conference -->

## Pre-Flight Checks

- [ ] **Clean state**: `git checkout master && git pull && git status` (clean)
- [ ] **Tests pass**: `make test` (all pass)
- [ ] **Docs build**: `make docs` (no errors)
- [ ] **Fold fragments**: `python scripts/suews/fold_changelog.py --dry-run`, then without `--dry-run` (moves `changes/*.md` into `CHANGELOG.md`)
- [ ] **Update CHANGELOG.md**: Add any entry still missing under its commit date with `[feature]`, `[bugfix]`, `[change]` tags + issue links
- [ ] **Create release notes and update registry**: Create `.github/releases/YYYY.M.D.md` (filtering out `[experimental]` and `[internal]` entries) and add the release entry to `src/supy/_model_registry/registry.yaml` (feeds GitHub Releases and `https://suews.io/releases/`)

## Create Release

- [ ] **Open Release PR & merge via merge queue**: `git add CHANGELOG.md changes/ src/supy/_model_registry/registry.yaml .github/releases/ && git commit -m "docs: prepare release YYYY.M.D"` on branch `release/YYYY.M.D`, open PR, and merge to `master`
- [ ] **Tag the merged release commit on `master` & push**:
```bash
VERSION="YYYY.M.D"
TITLE="Feature Name"
git fetch origin master
MERGE_SHA=$(gh pr list --state merged --base master --head "release/$VERSION" \
  --json mergeCommit --jq '.[0].mergeCommit.oid')
git merge-base --is-ancestor "$MERGE_SHA" origin/master
git tag -a "$VERSION" "$MERGE_SHA" -m "$TITLE

Key changes:
- Change 1
- Change 2

Breaking changes: None

See CHANGELOG.md for details."
git push origin "$VERSION"
```

## Verify Deployment (~20 min)

- [ ] **GitHub Actions**: Check [workflows](https://github.com/UMEP-dev/SUEWS/actions) pass
- [ ] **PyPI**: Verify [supy](https://pypi.org/project/supy/) shows new version
- [ ] **GitHub Release**: Check [releases](https://github.com/UMEP-dev/SUEWS/releases) created automatically
- [ ] **Zenodo** (~10 min): Check [dashboard](https://zenodo.org/me/uploads) for DOI
- [ ] **Stable Docs**: Once the GitHub Release exists, dispatch `gh workflow run release-docs-archive.yml --ref master -f release_tag=YYYY.M.D` (automated releases created with `${{ github.token }}` do not trigger `release: published` workflows), wait for `suews-docs-YYYY.M.D.tar.gz` to upload, then dispatch `gh workflow run pages-deploy.yml --ref master` and verify `https://docs.suews.io/stable/` and `https://suews.io/releases/`
- [ ] **Test install**: `pip install --upgrade supy` in fresh environment

## Monitor (24h)

- [ ] Watch GitHub issues for problems

## Announce (Optional)

- [ ] [SUEWS Community Forum](https://community.suews.io)

---

**Hotfix needed?** See [dev-ref/RELEASE_MANUAL.md](../../dev-ref/RELEASE_MANUAL.md#hotfix-procedure-yyyymdpatch)
**Full guide**: [dev-ref/RELEASE_MANUAL.md](../../dev-ref/RELEASE_MANUAL.md)
