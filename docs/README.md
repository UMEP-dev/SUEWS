# SUEWS Documentation System

This directory contains the Sphinx documentation build system for SUEWS (Surface Urban Energy and Water Balance Scheme). User-facing documentation is published to GitHub Pages at `https://suews.io/docs/` (with `https://docs.suews.io` redirecting via Cloudflare 301).

Developer and maintainer reference material (schema versioning internals, release manual, knowledge-pack design, and architecture notes) lives in `../dev-ref/`. Release notes live in `../.github/releases/` and `../site/releases/archive.yaml`, rendered to `https://suews.io/releases/`.

## Directory Structure

### Build and Generation Scripts (`docs/`)
- **`Makefile`**: Build automation for Sphinx documentation (`html`, `latex`, `latexpdf`/`pdf`, `livehtml`, `generate-rst`, `clean`, `help`)
- **`make.bat`**: Windows Sphinx builder wrapper (forwards standard Sphinx builders such as `html`)
- **`redirects.yaml`**: HTML redirect map for retired documentation paths (processed during site assembly by `scripts/suews/assemble_docs_site.py`)
- **`generate_datamodel_rst.py`**: Generates untracked YAML configuration reference RST under `source/inputs/yaml/config-reference/` from Pydantic models
- **`generate_output_variable_rst.py`**: Generates untracked output variable reference RST under `source/outputs/variables/` from `OUTPUT_REGISTRY`
- **`generate_forcing_variable_rst.py`**: Generates tracked `source/data-structures/df_forcing.rst` from `FORCING_REGISTRY`
- **`generate_rulebook_rst.py`**, **`generate_temporal_profiles_rst.py`**, **`generate_error_codes_rst.py`**: Generate derived input/validation reference content
- **`plot_ohm_transitions.py`**: Regenerates `source/assets/img/ohm_coefficient_transitions.png`
- **`build/`**: Untracked Sphinx build output

### Source Content (`source/`)
- **`conf.py`**: Sphinx configuration (`sphinx_book_theme`, `sphinx-gallery`, `sphinxcontrib.bibtex`, custom `rst_prolog` unit macros, and `suews.io` brand styling)
- **`index.rst`**: Main documentation entry point and three-section sidebar (`For users`, `Scientific background`, `Community and contributions`)

#### For users
- **`installation.rst`**: Installing `supy` (PyPI, TestPyPI `.dev` builds, source builds)
- **`workflow.rst`**: End-to-end simulation workflow, YAML configuration, validation, and output inspection
- **`tutorials/`**: Executable Python scripts rendered via `sphinx-gallery` into untracked `source/auto_examples/`
- **`inputs/`**: Input configuration and meteorological forcing documentation
  - `index.rst`: Inputs overview
  - `forcing-data.rst`: Meteorological forcing variables and format
  - `timestamp-convention.rst`: Timestamp alignment conventions
  - `surface-data-preparation.rst`: Preparing site and surface inputs
  - `transition_guide.rst`: Legacy table-to-YAML migration and schema migrations
  - `yaml/`: YAML guide (`index.rst`, `layer-conventions.rst`, `temporal-profiles.rst`, `validation.rst`), tracked generated rulebook (`rulebook.rst` and `rulebook/`), plus untracked generated `config-reference/`
- **`outputs/`**: Output format documentation (`index.rst`, `parquet_format.rst`, `text_format.rst`) plus generated `variables/` reference
- **`data-structures/df_forcing.rst`**: Generated forcing DataFrame column specification (linked from `inputs/forcing-data.rst`)
- **`api.rst`** and **`api/`**: Python and CLI reference (`simulation.rst`, `io-data-structures.rst`, `utility-functions.rst`, `command-line.rst`)
- **`integration.rst`**: Integration with UMEP/QGIS and external tools
- **`troubleshooting.rst`**: Common errors, diagnostics, and fixes
- External sidebar links to `https://suews.io/benchmark/` and `https://suews.io/releases/`

#### Scientific background
- **`parameterisations-and-sub-models.rst`** and **`parameterisations/`**: Urban climate processes, physics schemes, and sub-models
- **`notation.rst`**: Mathematical symbols and units
- **`related_publications.rst`**, **`community_publications.rst`**, **`references.rst`**: SUEWS publications and bibliography

#### Community and contributions
- **`contributing.rst`**: Contributing guide, developer links, and acknowledgements (linking to canonical pages on `suews.io`)
- External sidebar links to `https://community.suews.io`, the GitHub repository, and `dev-ref/`

#### Assets, Extensions, and Styling
- **`_ext/`**: Custom Sphinx extensions (`doc_source.py`, `input_domain.py`, `output_domain.py`, `publications_topic_annotate.py`, `suews_config_editor.py`)
- **`_static/`**: Brand stylesheet (`brand.css`), theme overrides (`theme_overrides.css`), publication filter JS/CSS, and SVG logos
- **`assets/`**: Bibliography files (`refs/`), core figures (`img/`), data tables (`csv/`), and embedded HTML assets (`html/`)
- **`images/`**: Additional diagrams and screenshots

## Build Commands

Documentation dependencies are declared in `../pyproject.toml` (Python 3.12+). From the repository root, install the editable package and docs extras (`make dev && make docs-setup`), then run from `docs/` (or via top-level `make docs` / `make livehtml`):

```bash
# Regenerate derived RST (config-reference and output variables)
make generate-rst

# Build HTML documentation
make html

# Build PDF documentation (requires LaTeX and latexmk)
make latexpdf

# Build with live reload during development
make livehtml

# Remove generated build artefacts
make clean
```

## Publishing and Conventions

- **Multi-version publishing**: `.github/workflows/pages-deploy.yml` builds `latest` HTML and PDF from `master`, unpacks frozen release tarballs and PDF manuals uploaded by `.github/workflows/release-docs-archive.yml`, aliases the newest CalVer release to `stable`, writes `switcher.json` and redirects, and regenerates `https://suews.io/releases/`.
- **House style and generated-file rules**: See `../.claude/rules/docs/conventions.md`, `../.claude/rules/docs/release-docs-sanity.md`, and `../.claude/rules/docs/bib-topic-tags.md`.
- **Provenance policy**: Hand-written pages carry `:doc-source: hand-written`; see `../dev-ref/doc-sources.md`.
