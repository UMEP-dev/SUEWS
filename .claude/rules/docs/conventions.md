---
paths:
  - docs/**/*
  - site/**/*
  - README.md
---

# Documentation Conventions

House style for SUEWS documentation (Sphinx, RST, Markdown). Build with
`make docs`; live reload with `make livehtml`.

## Links to docs.suews.io

Use `/stable/` (production) or `/latest/` (development), e.g.
`https://docs.suews.io/stable/getting-started.html`. Never `/en/latest/`: that
old language-prefixed layout 404s, so block it in review. The bare domain
redirects to `/stable/`.

## Generated files (do not hand-edit)

| Output | Tracked? | Source and regeneration |
|--------|----------|-------------------------|
| `docs/source/inputs/yaml/config-reference/` | no | `docs/generate_datamodel_rst.py`, from the Pydantic models (`make -C docs generate-rst`) [fact: git grep -n "^generate-rst:" docs/Makefile] |
| `docs/source/outputs/variables/*.rst` | no | `docs/generate_output_variable_rst.py`, from `OUTPUT_REGISTRY` (`make -C docs generate-rst`) [fact: git grep -n "^generate-rst:" docs/Makefile] |
| `docs/source/auto_examples/` | no | Sphinx-Gallery build output from `docs/source/tutorials/` (`make docs`) [fact: git check-ignore -v docs/source/auto_examples/x] |
| `docs/source/api/_autosummary/` | no | Sphinx `autosummary` stub generation during `make docs` [fact: git check-ignore -v docs/source/api/_autosummary/x] |
| `docs/source/_static/suews-config-ui/` | no | Bundled configuration editor UI build output [fact: git check-ignore -v docs/source/_static/suews-config-ui/x] |
| `site/schemas/` | no | Exported JSON schemas generated for the static site [fact: git check-ignore -v site/schemas/x] |
| `docs/source/data-structures/df_forcing.rst` | yes | `docs/generate_forcing_variable_rst.py`, from `FORCING_REGISTRY`; CI runs it with `--check` |
| Configuration JSON Schema (`schema.json`) | no | `suews schema export -o <path>` from the Pydantic data model, on demand; no copy is committed, and `docs/source/inputs/tables/schema.json` is ignored [decision: software maintainer, 2026-12-01] [fact: git check-ignore -v docs/source/inputs/tables/schema.json] |
| `docs/source/assets/img/ohm_coefficient_transitions.png` | yes | `python docs/plot_ohm_transitions.py` [fact: git ls-files --error-unmatch docs/plot_ohm_transitions.py docs/source/assets/img/ohm_coefficient_transitions.png] |

Untracked RST/Sphinx outputs rebuild during `make docs` (`make -C docs generate-rst`
refreshes `config-reference/` and `outputs/variables/`). Committed generated
artefacts (`df_forcing.rst` and generated figures) are not
refreshed by `make generate-rst`; regenerate them explicitly when their source
changes. The JSON Schema is not committed [decision: software maintainer, 2026-12-01]:
nothing in the docs build, CI, scripts or source reads a committed copy
[fact: git grep -n "tables/schema.json" -- docs .github scripts src Makefile returns no match],
and tests assert on `generate_json_schema()` output
[fact: git grep -n "generate_json_schema()" test/unit/test_strict_and_anthro_defaults.py test/tooling/test_generate_datamodel_rst.py],
so a data-model change needs no schema regeneration step. To
change generated content, change the generator or its source registry,
never the generated output. [fact: git grep -n "^generate-rst:" docs/Makefile]

## RST

- **Headings**: at most three levels, adorned `=`, `-`, `~` in that order
  (title, section, subsection); underline length matches the title. The
  pre-commit hook rejects `^` and `"`. A few older pages use an overlined `=`
  title with `=` sections; there `-` is the third level.
- **No nested inline markup**: ``**:doc:`...`**`` and ``**Q\ :sub:`F`**`` do not
  render.
- **Units**: use the substitution macros in `rst_prolog` of
  `docs/source/conf.py` (e.g. `|m^2|`, `|m^-2|`, `|s^-1|`, `|W^-1|`, `|QF|`,
  `|Qstar|`; read the file for the full set). Never Unicode superscripts and
  never inline ``\ :sup:``; if a macro is missing, add it to `rst_prolog`.
- **Symbols and expressions** that no macro covers: `:math:` (e.g.
  ``:math:`Q_F` ``), which also works inside lists and headings.
- **Figures**: `:alt:` text is required; paths are absolute from
  `docs/source`, under `/assets/img/`.
- **Admonitions**: only `note`, `warning`, `tip`, `important`.
- **Code blocks** always name a language.
- **Cross-references**: `:ref:` for sections, `:doc:` for documents,
  `:option:` for parameters.
- **API references** use roles, never bare backticks:
  ``:class:`~supy.SUEWSSimulation` ``, ``:meth:`~supy.SUEWSSimulation.run` ``,
  ``:func:`~supy.check_forcing` ``, ``:attr:`~supy.SUEWSSimulation.state_init` ``.
- **No GitHub shorthand in reader-facing text**: no `gh#1372`, `issue #1372`
  or `PR #1372` in titles, headings, option descriptions or prose. Issue
  numbers belong in GitHub, release-metadata changelog links and maintainer
  notes such as `.claude/rules/**`.

## Landing pages and sectioning

Section landing pages (hand-written pages such as `inputs/index.rst` and
`outputs/index.rst`, and any generated landing page that uses visible captioned
toctrees) act as pure navigation directories
so readers never see unnumbered toctree captions competing with numbered inline
`H2` headings [decision: software maintainer, 2026-12-18].

- **Pure landing pages**: one `H1`, at most three short introductory paragraphs
  (plus an optional brief `.. note::`), no `H2` headings, and no visible prose
  after the `.. toctree::` blocks. Anything that needs its own heading belongs
  on a content page [decision: software maintainer, 2026-12-18].
- **Visible captioned toctrees**: use one or more visible captioned
  `.. toctree::` blocks with `:maxdepth: 1`. Do not use `:maxdepth: 2` on
  landing pages [decision: software maintainer, 2026-12-18].
- **Classification principle**: group pages by the artefact the reader works
  with; give cross-cutting tools or distinct lifecycle transitions (such as
  legacy migration) their own caption; order entries inside each group by the
  reader's workflow. Write captions as sentence-case noun phrases
  [decision: software maintainer, 2026-12-18].
- **Numbering**: keep `:numbered:` only on the root `docs/source/index.rst`
  toctrees so numbering is controlled in one place [decision: software
  maintainer, 2026-12-18]. The root index declares three separate `:numbered:`
  toctrees (`For users`, `Scientific background`, and `Community and
  contributions`), so Sphinx restarts numbering between them (for example `1.`
  on Installation, Parameterisations, and Contributing Guide) and numbers child
  pages sequentially across sibling captioned groups inside one tree (for
  example `4.1` to `4.11` in `inputs/index.html`, with captions unnumbered)
  [fact: git grep -n ":numbered:" docs/source/index.rst]
  [fact: after make docs, compare <li class="toctree-l1"> labels in docs/build/html/index.html and docs/build/html/inputs/index.html]. Separately,
  `organise_manual` in `docs/source/conf.py` promotes direct root entries using
  `app.env.toctree_includes` and `start_of_file` nodes and does not inspect
  `:numbered:` [fact: git grep -n -A 18 "def organise_manual" docs/source/conf.py].
  Never cite section numbers (for example "4.11") in prose; link with `:doc:`
  or `:ref:` [decision: software maintainer, 2026-12-18].
- **Content pages**: do not place inline `.. toctree::` directives inside
  content pages; cross-reference related pages with `:doc:` or `:ref:`
  [decision: software maintainer, 2026-12-18].
- **Exemptions** [decision: software maintainer, 2026-12-18]:
  - `docs/source/index.rst` keeps its leading introductory `H2` sections and
    `:hidden:` toctrees for the site home page and PDF `organise_manual`
    [fact: git grep -n "toctree" docs/source/index.rst].
  - Generated directory indexes that render their own navigation body
    (`config-reference/index`, `outputs/variables/index`,
    `auto_examples/index`) keep their `:hidden:` toctrees
    [fact: git grep -n ":hidden:" docs/generate_datamodel_rst.py docs/generate_output_variable_rst.py]
    [fact: git grep -n "gallery_dirs" docs/source/conf.py]
    [fact: after make docs, grep -n -A 2 "toctree" docs/source/auto_examples/index.rst shows :hidden:].
  - `docs/source/api.rst` remains an existing annotated directory until
    migrated in its own pull request
    [fact: git grep -n ":hidden:" docs/source/api.rst].
- **Heading casing**: use sentence case for captions and new or edited headings
  (preserving proper names, acronyms, and identifiers). Mechanically relocated
  headings keep their existing casing, and avoid bulk-renaming existing
  headings in unrelated changes, because `sphinx.ext.autosectionlabel` is
  enabled without `autosectionlabel_prefix_document`
  [fact: git grep -n "autosectionlabel" docs/source/conf.py]
  [decision: software maintainer, 2026-12-18].
- **Caption styling**: style `.bd-article .toctree-wrapper > p.caption` in
  `docs/source/_static/theme_overrides.css` as a visually subordinate group
  label; do not edit `docs/source/_static/brand.css`, which is copied to
  archived doc versions during site assembly
  [fact: git grep -n "sync_brand_theme" scripts/suews/assemble_docs_site.py]
  [decision: software maintainer, 2026-12-18]. Under `sphinx-book-theme==1.4.0`,
  nested toctree captions render in the page body only; the primary sidebar
  shows the child pages without those nested captions
  [fact: after make docs, compare <p class="caption"> in .bd-article vs nav.bd-links in docs/build/html/inputs/index.html].

## Terminology

`SUEWS` (the model, never `Suews`/`suews` in prose) and `SuPy` (the Python
wrapper, never `supy`/`SUPY` in prose). First mention on a page: "SUEWS
(Surface Urban Energy and Water Balance Scheme)".

## Tutorials

Tutorials use ``:class:`~supy.SUEWSSimulation` `` as the primary interface (full
guidance: `rules/python/api-approach.md`). Quick-start tutorials are pure OOP;
impact-study tutorials modify `sim.config` / `sim.update_config(...)`. [fact: git grep -n sim.update_config docs/source/tutorials] A tutorial
that extracts DataFrames states why in its module docstring:

```python
"""
Tutorial Title
==============

Description of the tutorial.

**API approach**: This tutorial uses the :class:`~supy.SUEWSSimulation` OOP interface but
extracts DataFrames for [scenario building/parameter modification/forcing
modification]. This hybrid pattern is appropriate for [impact studies/external
coupling/programmatic configuration]. For simpler use cases, prefer pure OOP
or YAML configuration.
"""
```

Sphinx-gallery tutorials must stay ASCII-only; the `audit-docs` skill holds the
per-context replacements (RST comment, docstring, `print`, matplotlib).
