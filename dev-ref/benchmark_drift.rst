:doc-source: hand-written

.. _benchmark_drift:

Cross-version drift
===================

Complementing the per-site :ref:`benchmark report <benchmark_report>`, this
page describes how model results move *across releases*. SUEWS tracks three
loosely coupled notions of "version": the **package version** (the CalVer
release that compiled the physics), the **schema version** (the YAML input
surface), and the **documented** :ref:`version history <version_history>`.
The model-version registry binds these together and records, for every
release, how reproducible its results are.

Reproducibility taxonomy
------------------------

Each release carries exactly one status, recorded in the ``reproducibility``
field of its registry entry. The allowed values are checked when the registry
is loaded (``src/supy/_model_registry/__init__.py``); the registry data file,
``src/supy/_model_registry/registry.yaml``, lists them in its header.

``benchmarked``
   Pip-installable and present in the benchmark results index with a recorded
   deterministic fingerprint. Drift is measured.

``pip-installable``
   ``pip install supy==X`` works, but no benchmark entry exists yet.
   Reachable; drift not yet measured.

``legacy-external-ref``
   Not pip-installable; reference outputs exist in the external
   SUEWS-Benchmark repository. Reproduction is deferred; the registry records
   where the reference lives (its ``reference_source`` field).

``documented-only``
   Appears in the version history but has no reference outputs and no install
   path. Catalogued for completeness; not reproducible.

What "drift" means
------------------

Drift is the change in energy-balance error metrics (MAE, MBE) between two
releases run on the same site, forcing, and observations. It is **descriptive**
-- it measures how far the model has moved -- and is not an assertion that an
older release is reproduced bit-for-bit.

Two framings are reported:

- **Consecutive** -- each release against the one before it.
- **Baseline** -- each release against a single pinned baseline release. The
  baseline is not computed: it is the top-level ``drift_baseline_tag`` entry
  of ``registry.yaml``, which names an early benchmarked release.

Querying the lineage
--------------------

The registry ships with SuPy and is queryable directly:

.. code-block:: python

    import supy as sp

    for v in sp.list_model_versions():
        print(v.tag, v.reproducibility)

    sp.schema_for("2026.4.3")          # the YAML schema label that release shipped
    sp.model_version_info("2026.6.5")  # the full registry record for one release

``list_model_versions()`` returns the releases sorted by release date.
``schema_for()`` returns ``None`` for a release that predates the YAML schema,
and ``model_version_info()`` raises ``KeyError`` for a tag the registry does not
know.

The drift tables are produced by ``benchmark/assemble_drift.py``, which reads
``benchmark/results/index.json`` and writes ``drift_report.json`` and
``drift_table.csv`` beside it (``delta_mae`` and ``delta_mbe`` per flux and
framing). The cross-version page of the benchmark site
(``site/benchmark/drift/index.html``) renders ``drift_table.csv``; staging that
table into the published site is not yet automated, so the page has no data
until it is.
