:doc-source: hand-written

Run records
===========

Alongside simulation output files, SUEWS can write two JSON records for
continuation runs and provenance auditing (``suews run`` and
:meth:`supy.SUEWSSimulation.save` write ``provenance.json``;
``SUEWSOutput.save`` alone does not).

Restart Checkpoint
------------------

{site}_SUEWS_checkpoint.json
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Object-oriented SUEWS runs save ``{site}_SUEWS_checkpoint.json`` as the
preferred typed restart artefact for continuation runs via
:meth:`~supy.SUEWSSimulation.from_checkpoint`. For the checkpoint structure,
schema version compatibility, continuity tolerance (``1e-12``), and legacy
``df_state`` compatibility notes, see :ref:`suews_checkpoint` in
:doc:`/api/io-data-structures`.


Run Provenance
--------------

provenance.json
~~~~~~~~~~~~~~~

A save through ``suews run <config.yml>`` or
:meth:`~supy.SUEWSSimulation.save` writes a small ``provenance.json`` next to
the output files (``SUEWSOutput.save`` on its own does not). It records what a saved
run directory was produced from, so the run can be audited or compared later
without the original session:

- ``config`` and ``forcing``: the configuration and forcing files by file
  name, size and SHA-256 content hash, plus the configuration schema
  version, site names and grid IDs. Directories and absolute paths are never
  written, so the file can be shared as it is. In-memory inputs are recorded
  as ``"source": "in-memory"``. Each block also carries ``effective_sha256``,
  a hash of the loaded configuration and of the model-ready forcing. It is
  computed from those values rather than from the file, so it is never equal to
  ``sha256``, and it changes when the inputs are edited in memory. All
  identities are captured at ``run()`` time, so replacing inputs afterwards
  without rerunning does not relabel the saved output.
- ``supy_version`` and ``git_commit``: the SuPy build that ran.
- ``period``: the requested start and end (explicit ``run()`` arguments or the
  configuration's ``start_time`` / ``end_time``), the period actually
  simulated with its number of timesteps, and the model timestep in seconds.
  The request is recorded as given (``start_raw``, ``end_raw``) and as the times
  it stands for (``start``, ``end``): an end date without a time means the
  midnight that closes that day, and a start date without a time means that
  day's own midnight, one timestep before the first simulated timestamp.
  Comparing ``requested`` with ``actual`` shows whether a request was clipped
  to the available forcing, which happens only when ``run()`` is given
  ``clip_to_forcing=True``; ``clipped`` and ``policy`` carry the verdict of the
  period-coverage check when it ran, and are ``null`` otherwise.
- ``timestamps``: the labelling convention (``interval_end``; timestamps mark
  the end of each interval, see :ref:`timestamp_convention`) and the
  ``timestamp_reference`` settings of the forcing (``forcing_reference``) and
  of the output (``output_reference``).
- ``run``: interface (``cli`` or ``python``), the ``suews run`` command line
  when applicable, wall-clock start and end, ``n_jobs``, ``chunk_day``,
  whether the run continued from a checkpoint and, for a streamed run,
  ``stream_chunk``.
- ``output``: format, output frequency, the files written and the checkpoint
  file name.

``suews diagnose <run_dir>`` checks for this file (``provenance_present``), and
the MCP resource ``suews://runs/{run_id}/provenance`` returns its content. A
top-level ``format_version`` (currently ``1``) identifies the layout.


Output contracts
----------------

For automated tooling, machine-readable output contract artefacts can be
inspected or exported locally with ``suews contracts info output`` and
``suews contracts export output``, or retrieved from the published static
artefacts at `https://suews.io/contracts/output/ <https://suews.io/contracts/output/>`_
(see `data interface versioning <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/schema/data_interface_versioning.rst>`_;
from a source checkout, packaged releases can be built locally with
``make contracts-site``).
