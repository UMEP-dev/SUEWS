# Adding documentation pages and doc-source provenance

If a new page under `docs/source/` restates fields, defaults, variables, or
options held in the code, extend an existing documentation generator or add one
instead of maintaining a second copy by hand. The generator must write these
fields at the top of every RST file it emits, using its own repository-relative
path:

```rst
:doc-source: generated
:doc-generator: docs/generate_datamodel_rst.py
```

If the page explains or instructs, write it by hand and put
`:doc-source: hand-written` at the top. Keep these file-wide fields together
with any `:orphan:` field before the title, targets, or other content, and leave
a blank line after the field list. Included RST fragments also need a label.
Generated regions within a hand-written page need no extra label: their
`autodoc`, `autosummary`, bibliography, or table directive identifies the
source.

Sphinx-tool output paths are declared once in `docs/source/conf.py` through
`doc_source_tool_outputs`. The build checks all RST source files and fails if a
label is missing or invalid, or a named project generator does not exist.
Before building, run the same check without Sphinx from the repository root:

```bash
python scripts/lint/check_doc_sources.py
```
