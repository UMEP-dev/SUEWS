:doc-source: hand-written

.. _faq:

Troubleshooting
===============

This page collects common issues encountered when installing, configuring, and
running SUEWS through SuPy and the ``suews`` command-line interface. Sections
follow the usual workflow from initial diagnostics to physical-output checks and
issue reporting, so you can search the whole page at once.

If a check points to a dedicated reference -- such as the installation guide,
the YAML validator, or the forcing-data specification -- follow that link for
full options and examples.

First things to check
---------------------

Before digging into a specific error, gather the basic diagnostic evidence:

- **Runtime logs**: SuPy logs to the console by default; legacy
  ``problems.txt`` and ``warnings.txt`` files are no longer written. To also
  write logs to a file, call :func:`supy.enable_file_logging` (writes
  ``supy.log`` in the current directory by default, or to a given path) or set
  an environment variable before importing ``supy``: ``SUPY_LOGFILE`` for an
  explicit file path (preferred), or ``SUPY_LOG_DIR`` to write ``supy.log``
  inside that directory (see :ref:`api_core_functions`).
- **Configuration validation and readiness**: run
  ``suews validate config.yml`` and resolve every item under
  **ACTION NEEDED** in the generated report (see
  :doc:`/inputs/yaml/validation`). From Python, :func:`~supy.validate_config`
  runs the same validator in memory, defaulting to ``forcing="off"`` (up to
  ``config_runnable``); pass ``validate_config("config.yml", forcing="on")``
  to match the CLI's default forcing checks. For a loaded simulation,
  :meth:`~supy.SUEWSSimulation.check_readiness` checks configuration together
  with forcing, run-period, restart, and backend readiness (returning a report
  whose verdict is ``run_ready``, ``config_runnable``, ``cannot_run``, or
  ``incomplete``). It defaults to ``mode="dev"``; pass ``mode="public"`` to
  match the CLI on experimental features.
- **Run provenance and post-run checks**: inspect the ``provenance.json``
  sidecar that :meth:`~supy.SUEWSSimulation.save` and ``suews run`` write
  beside the output files. It records the configuration, forcing files, and run
  settings used. For a completed run directory, ``suews diagnose <run_dir>``
  checks provenance presence, output files, ``NaN`` proportions in key fluxes,
  and energy-balance closure (see :ref:`api_command_line`).
- **Installed version**: run :func:`supy.show_version` to confirm which SuPy
  release is active (use ``supy.show_version(mode="full")`` when sharing
  environment details in a bug report).

Installation and environment
----------------------------

See :doc:`/installation` for all supported installation routes, including
development pre-releases on TestPyPI, QGIS/UMEP, and building from source.

Checking system and Python requirements
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

SuPy requires a 64-bit operating system, a 64-bit Python interpreter, and
Python 3.12 or later. Pre-built wheels are published for Linux (``x86_64``),
macOS (Apple Silicon and Intel), and Windows (``x86_64``); see
:ref:`supported_platforms` for platform test coverage.

Check your operating system, architecture, Python bitness, and Python version:

.. code-block:: bash

   python3 -c "import platform, struct, sys; print(platform.platform(), platform.machine(), struct.calcsize('P') * 8, sys.version)"

The printed bitness must be ``64``. On Apple Silicon Macs, confirm that
``platform.machine()`` prints ``arm64`` (native) rather than ``x86_64`` under
Rosetta. If your environment meets these requirements and installation still
fails, see :ref:`troubleshooting_getting_help`.

Checking your SuPy version
~~~~~~~~~~~~~~~~~~~~~~~~~~

To print the installed SuPy version:

.. code-block:: bash

   python3 -c "import supy; supy.show_version()"

Pass ``mode="full"`` to include system and dependency versions:

.. code-block:: bash

   python3 -c "import supy; supy.show_version(mode='full')"

Upgrading SuPy
~~~~~~~~~~~~~~

Upgrade an existing installation with ``pip``:

.. code-block:: bash

   python3 -m pip install supy --upgrade

Or with ``uv``:

.. code-block:: bash

   uv pip install supy --upgrade

Configuration and inputs
------------------------

File not found errors
~~~~~~~~~~~~~~~~~~~~~

This error occurs when the YAML configuration file itself or a forcing file
listed in ``model.control.forcing.file`` (a single path or a list of paths)
cannot be found:

- Verify the path passed to ``suews run`` or :class:`~supy.SUEWSSimulation`.
- Relative paths in ``model.control.forcing.file`` are resolved relative to the
  directory containing the YAML configuration file, not your current working
  directory.
- Run ``suews validate config.yml``; missing forcing files are reported under
  **ACTION NEEDED**.

Missing parameters and YAML validation errors
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Run ``suews validate config.yml`` for the full validation report
(``report_<stem>.txt`` and ``report_<stem>.json``) and an updated configuration
with mechanical structural renames applied. See :doc:`/inputs/yaml/validation`
for validation stages, report sections, ``--dry-run``, ``--science-fixes``,
and exit codes.

For a quick inline view of missing parameters, SuPy can also write an annotated
copy of your YAML file at ``<config>_annotated.yml`` beside the original,
marking gaps with ``[ERROR] MISSING:`` and ``[TIP] ADD HERE:``. Suggested
entries are written as commented-out YAML (falling back to ``TODO`` for
parameters without a built-in example). Import ``SUEWSConfig`` from
``supy.data_model`` (it is not re-exported from top-level ``supy``):

.. code-block:: python

   from supy.data_model import SUEWSConfig

   # Automatic: writes <config>_annotated.yml when loading finds issues;
   # still raises a validation error afterwards if critical fields are missing
   config = SUEWSConfig.from_yaml("config.yml", auto_generate_annotated=True)

   # Manual: generate the annotated file from an already-loaded SUEWSConfig
   config.generate_annotated_yaml("config.yml")

Illustrative excerpt of ``<config>_annotated.yml`` (YAML formatting simplified;
the annotation comments show the annotator's literal wording, including
``meters``):

.. code-block:: yaml

   sites:
     - name: "London_KCL"
       properties:
         land_cover:
           bldgs:
             sfr: {value: 0.45}
             # [ERROR] MISSING: Building height required (fraction: 45.0%)
             # [TIP] ADD HERE:
             # bldgh: 20.0  # building height in meters

Open ``<config>_annotated.yml``, search for ``[ERROR] MISSING:``, uncomment and
adapt the required values in your configuration, and re-run ``suews validate``.
Common causes include omitted building height (``bldgh``) when buildings are
present, missing thermal properties for advanced storage-heat methods, and
missing vegetation parameters when vegetated surfaces are active. Errors that
are not about a missing value, such as surface fractions that do not sum to
``1.0``, appear in the ``suews validate`` report.

``KeyError`` and schema migration
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A ``KeyError`` when loading initial states or running SuPy (for example,
``KeyError: 'sfr_surf'``) usually indicates a mismatch between your input files
and the installed SuPy version:

- Compare your configuration against the current sample configuration on
  :attr:`~supy.SUEWSSimulation.config` from
  :meth:`~supy.SUEWSSimulation.from_sample_data`.
- Upgrade a YAML configuration from an older release with
  ``suews schema migrate``, or convert legacy table-based inputs with
  ``suews convert`` (see :doc:`/inputs/transition_guide` and
  :ref:`api_command_line`).
- For continuation runs, save and reload a :class:`~supy.SUEWSCheckpoint`
  rather than modifying a state DataFrame by hand (see :ref:`suews_checkpoint`
  in :doc:`/api/io-data-structures`).

EPW wind speed height
~~~~~~~~~~~~~~~~~~~~~

If wind-related outputs (turbulent fluxes, roughness parameters, or friction
velocity) look unrealistic when using EnergyPlus Weather (EPW) files, check the
forcing height. EPW wind speed is measured at 10 m above ground level (agl):

- Set ``sites[i].properties.z`` to ``10.0`` only when 10 m satisfies your
  site's forcing-height constraints (strictly above mean building height
  ``bldgh`` and, when the roughness sublayer scheme is active, strictly above
  the effective canopy height).
- Otherwise -- for example, in urban sites such as the sample configuration
  where ``bldgh`` exceeds 10 m -- pass ``target_height`` (and an appropriate
  roughness length ``z0m``) to :func:`~supy.util.read_epw` to extrapolate wind
  speed with a logarithmic wind profile (which assumes neutral stability), and
  set ``sites[i].properties.z`` to match ``target_height``.

See :ref:`met_forcing` (Using EPW Weather Files) for worked examples.

Missing forcing time steps and gaps
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

SUEWS requires continuous forcing data with no missing rows or duplicate
timestamps. Use fixed-offset local standard time rather than a daylight-saving
time zone (which introduces a missing row in spring and a duplicate row in
autumn).

Because :func:`~supy.util.fill_gap_all` operates on a single ``pandas.Series``
and returns it indexed to its original timestamps, it cannot insert missing
rows on its own. To repair a gapped series before running SUEWS:

1. Resolve any daylight-saving ambiguity first and convert timestamps to the
   declared fixed-offset reference (so the repeated civil hour at an autumn
   transition is preserved rather than discarded as a duplicate).
2. Reconcile any genuine duplicate timestamps.
3. Reindex the forcing table onto the complete expected timestamp grid so
   missing time steps appear explicitly as ``NaN``, and replace ``-999``
   missing-value sentinels with ``NaN`` in required and active columns (while
   leaving permitted ``-999`` placeholders intact in optional or inactive
   columns), because :func:`~supy.util.fill_gap_all` detects gaps via
   ``isna()``.
4. Fill each gapped column with :func:`~supy.util.fill_gap_all`, which draws
   from neighbouring time periods. With the default ``thresh_ratio=0.8``, at
   least 80% of ``freq`` divisions (daily by default) must be gap-free or the
   call raises ``RuntimeError``; for extensively gapped records, use an
   alternative data source or adjust ``thresh_ratio`` only where appropriate.
   Filling is best-effort and may still leave unresolvable gaps as ``NaN``.
5. Confirm both timestamp continuity (no duplicates or missing steps at the
   expected frequency) and that no missing values remain
   (``not result.isna().any()``).

For GUI-based preprocessing, you can also use
`UMEP <https://umep-docs.readthedocs.io/>`_. See :ref:`met_forcing` (Data
Preparation Tips) for further options.

Runtime errors and crashes
--------------------------

``kernel may have died`` exceptions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A ``kernel may have died`` message (for example, in Jupyter) usually means
invalid input reached the SuPy/SUEWS kernel or triggered an unhandled edge
case.

1. Run ``suews validate config.yml`` and fix all **ACTION NEEDED** items.
2. Check your forcing data for missing rows, ``NaN`` values, or non-finite
   entries.
3. Re-run with a short time slice to isolate the failing input.

If the crash persists, please report it via the `GitHub issue chooser`_
(or in the `SUEWS Community`_ if you cannot open GitHub issues) with your
minimal reproducing inputs; see :ref:`troubleshooting_getting_help`.

Warnings and physical results
-----------------------------

.. _troubleshooting_not_converged:

``surface temperature iteration did not converge`` warning
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

In every timestep, SUEWS repeats the calculation until the surface temperature
and the stability of the air no longer change (see
:ref:`aerodynamic_resistance_limit` for the exact tests). If that has not
happened after 59 passes, the run keeps the result of the last pass, goes on
with the next timestep, and gives this warning. The heat fluxes and surface
temperatures of such a timestep are unreliable. With EHC, DyOHM or STEBBS
storage heat the timesteps after it can be affected too, because they start from
the ground or building temperatures it leaves behind.

The log gives the number of timesteps for each grid at the end of the run. In
Python, :attr:`~supy.SUEWSSimulation.kernel_warnings` lists them:

.. code-block:: python

   output = sim.run()
   warnings = sim.kernel_warnings
   failed = warnings[warnings["message"].str.contains("did not converge")]
   print(failed[["grid", "datetime"]])

Both can stop short in a run with hundreds of warnings of any kind; a further
line in the log then gives the total. In that case, find the timesteps in the
output instead:

.. code-block:: python

   iterations = output.df["debug"]["iter"]
   print(iterations[iterations >= 60])

This can also list the odd timestep that did converge, on the very last pass.

If only a few timesteps are listed, leave them out when you compare the output
with observations; with hourly output, leave out the whole hour. With EHC, DyOHM
or STEBBS storage heat, check the timesteps after them as well. If there are
many, do not use the run before you have found the cause:

- **Very light wind.** The warning is most common when there is almost no wind.
  Check the forcing for gaps or calms that were filled with a very small wind
  speed, such as 0.01 m |s^-1|, the smallest value that SUEWS accepts.
- **Explicit EHC coupling.** If the configuration sets
  ``model.physics.ehc_surface_coupling: explicit``, try the default,
  ``implicit``. The results will differ somewhat, because implicit coupling
  also treats the indoor and deep-soil boundaries in another way (see
  :ref:`outputs_ehc`). With explicit coupling and SPARTACUS-Surface radiation,
  many of the warnings concern only ``Ts_Bldgs``, the temperature of the
  building surface as a whole, on which no heat flux depends.
- **Starting temperatures.** With explicit coupling and SPARTACUS-Surface
  radiation, warnings in the first timesteps can come from roof and wall layers
  (``initial_states.roofs`` and ``initial_states.walls``) whose ``temperature``
  is far from the indoor temperature ``tin``. Choose layer temperatures that
  change gradually from the outdoor to the indoor side, and leave the first
  days out of the analysis.
- **Many buildings with OHM, DyOHM or STEBBS storage heat.** Where buildings
  cover about 65 % of the site or more, many timesteps can fail in light wind.
  This is a known fault. EHC storage heat with its default ``implicit`` coupling
  converged at the sites where it was found.

If many timesteps remain, please report it with your configuration; see
:ref:`troubleshooting_getting_help`.

``T changed to fit limits`` warning
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

When air temperature falls at or below ``tl`` or at or above ``th``, the
surface-resistance calculation always clamps the temperature used in the
conductance temperature-response factor to ``tl + 0.1`` or ``th - 0.1``. The
associated warning (code 29) covers air temperature at or above ``th``, and at
or below ``tl`` when the ground is not fully snow-covered; depending on the
selected surface-conductance scheme, the message prints either ``TL=0.1`` /
``TH=39.9`` or ``TL+0.1`` / ``TH-0.1``. Current SuPy builds suppress this
warning, like most numbered non-fatal kernel warnings, and have no configuration
option to turn it on, so you will normally see it only in logs from older
releases; the clamping still applies.
:attr:`~supy.SUEWSSimulation.kernel_warnings` lists only the warnings that
individual schemes report themselves, such as a fallback to simpler physics, so
an empty table does not rule out clamping.

Check ``sites[i].properties.conductance.tl`` and
``sites[i].properties.conductance.th`` (in degrees Celsius; see
:doc:`/inputs/yaml/config-reference/index`) to confirm they suit your climate,
and inspect the forcing air temperature for outliers or unit errors. When
``model.physics.roughness_sublayer_level`` is ``basic`` (as in the sample
configuration) or ``detailed``, the clamp acts on a modelled local air
temperature instead (``T2`` for ``basic``), so check that too.

Iteration loop stopped for too stable conditions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

In current SUEWS, the stability solver solves :math:`(z - d)/L` directly on
each branch and clips the result to ``[-2.0, 0.5]`` rather than iterating with
the older fixed-point loop, so the stability solver no longer emits this
warning.

If you encounter it in an older release or archived log (together with ``zL``
and ``USTAR`` values), it means the iteration loop stopped under strongly
stable conditions where Monin-Obukhov similarity theory is no longer reliable,
preventing unbounded stability when computing the Obukhov length and friction
velocity. It does not indicate invalid input data.

In current SUEWS, error code 73 keeps that same message text but only reports an
unsupported ``EmissionsMethod`` that reaches the kernel. SuPy normally rejects
such a value earlier, with a message naming ``model.physics.emissions``. In
either case, check your emissions configuration rather than atmospheric
stability.

``FcPhoto`` near zero in summer
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

First check whether biogenic CO2 modelling is enabled:

- When ``model.physics.emissions.co2.biogenic`` is ``none`` (as in the sample
  configuration), SUEWS disables biogenic CO2 calculations and sets
  ``FcPhoto`` to zero. Enabling a biogenic CO2 option also requires setting
  ``model.physics.emissions.co2.anthropogenic`` to ``qf_linked`` or
  ``detailed`` together with a compatible modelled
  ``model.physics.emissions.heat`` option (``l11``, ``j11``, or
  ``l11_updated``; not ``observed`` or ``stebbs``).
- The water-stress diagnosis below applies specifically to
  ``model.physics.emissions.co2.biogenic: conductance``. Other supported
  options (``rectangular``, ``bellucco_local``, and ``bellucco_general``) do
  not multiply photosynthesis by the conductance stress factors.

Under ``conductance``, if ``FcPhoto`` stays near zero during the growing
season, the most common cause is severe water stress under the default modelled
soil moisture (``model.physics.soil_moisture: modelled``). SUEWS scales
``FcPhoto`` by a combined stress factor built from specific humidity deficit
(derived from vapour pressure deficit), air temperature, soil moisture deficit,
and incoming shortwave radiation. The four individual factors (``g_dq``,
``g_ta``, ``g_smd``, and ``g_kdown``) are omitted from the default ``SUEWS``
and ``DailyState`` outputs, but can be saved by adding ``debug`` to ``groups``
in your output configuration (see :doc:`/outputs/index`); their combined
product remains internal and is not written as an output column. Treat those
four ``debug`` columns as diagnostic indicators: when roughness-sublayer
diagnostics are enabled, the biogenic calculation can recompute conductance
from local temperature and humidity deficit, so their product may differ from
the multiplier actually applied to ``FcPhoto``. When soil moisture drops too
low, the soil-moisture factor approaches zero and suppresses ``FcPhoto``.

To resolve it:

1. **Use observed soil moisture** if measurements are available. Provide
   instantaneous liquid-water content in the ``sm`` forcing column (covering
   every model timestamp with no missing values; see
   :doc:`/data-structures/df_forcing`), configure
   ``sites[i].properties.soil_observation`` (``layer_top: 0`` and
   ``layer_depth`` in metres), and for every positive-area non-water surface
   set ``soil_depth`` (in mm) to match ``layer_depth`` in metres
   (``soil_depth = layer_depth * 1000``, for example ``layer_depth: 0.2`` and
   ``soil_depth: 200.0``) and supply a finite ``soil_field_capacity`` in
   ``(0, 1]`` |m^3| |m^-3| such that ``soil_field_capacity * soil_depth`` (in
   mm, equivalent to kg |m^-2|) is at least the surface's
   ``soil_store_capacity``. See :ref:`Observed liquid soil water` for the full
   requirements:

   .. code-block:: yaml

      model:
        physics:
          soil_moisture: observed

2. **Check modelled soil-moisture and irrigation settings** when keeping
   ``model.physics.soil_moisture: modelled``:

   - **Initial soil store and capacity**: ensure realistic values for
     ``sites[i].initial_states.<surface>.soilstore`` and
     ``sites[i].properties.land_cover.<surface>.soil_store_capacity`` across
     the six soil-bearing surfaces (``paved``, ``bldgs``, ``evetr``, ``dectr``,
     ``grass``, ``bsoil``; ``water`` has no soil store).
   - **Conductance moisture response**: review ``s1``, ``s2``, and ``g_sm``
     under ``sites[i].properties.conductance`` (see
     :doc:`/inputs/yaml/config-reference/index` and
     :attr:`~supy.SUEWSSimulation.config` from
     :meth:`~supy.SUEWSSimulation.from_sample_data` for reference values).
   - **External water use (irrigation)**: ``model.physics.water_use`` selects
     how external water use is supplied, not whether irrigation is active.
     ``modelled`` (the default) calculates it from
     ``sites[i].properties.irrigation`` (including ``ie_start`` and
     ``ie_end``), whereas ``observed`` reads the ``Wuh`` column or per-surface
     ``wuh_<surface>`` columns from the forcing file (see
     :doc:`/data-structures/df_forcing`).

     The season (``ie_start`` and ``ie_end``) alone leaves irrigation at zero.
     Check these settings too, which switch irrigation off in the sample
     configuration, and confirm the result in the ``Irr`` output:

     - the watering days, ``irrigation.daywat`` (``1`` on each watering day);
     - the amount, set by ``irrigation.faut`` (the automatic share),
       ``irrigation.daywatper``, ``irrigation.h_maintain``, and ``ie_a``
       (automatic) and ``ie_m`` (manual) under ``land_cover``;
     - ``irrigation_fraction`` of the vegetated surfaces (``evetr``, ``dectr``
       and ``grass``) under ``land_cover``.

     See :doc:`/inputs/yaml/config-reference/irrigationparams` for each field.
     This partial excerpt shows the season only:

     .. code-block:: yaml

        model:
          physics:
            water_use: modelled
        sites:
          - properties:
              irrigation:
                ie_start: {value: 90}  # first day of year with irrigation
                ie_end: {value: 270}  # last day of year with irrigation
                # ... other irrigation settings listed above

To diagnose water stress under modelled soil moisture, inspect the
vegetated-surface soil moisture deficit (``vsmd``) and ``g_smd`` from the
``debug`` output group alongside precipitation and ``FcPhoto``, rather than
relying on ``SMD`` alone (``SMD`` aggregates all non-water surfaces and can
diverge from ``vsmd`` in urban sites). Brief ``FcPhoto`` spikes after rain are
a supporting indicator but are not definitive on their own; also check that
leaf area index (``LAI``) is reasonable for the vegetated surfaces.

.. _troubleshooting_getting_help:

Getting help and reporting issues
---------------------------------

Joining the community
~~~~~~~~~~~~~~~~~~~~~

For usage questions, modelling advice, and general discussion, join the
`SUEWS Community`_ forum.

Reporting a documentation or model issue
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. only:: html

   For page-specific documentation feedback, use the
   `Report Issue for This Page`_ link in the tip box at the top of the page.
   To file a bug report or feature request, use the **Open issue** button in
   the repository menu at the top right, or go directly to the
   `GitHub issue chooser`_.

.. only:: latex

   To file a documentation or model issue, use the `GitHub issue chooser`_.

You can also browse existing reports on `GitHub Issues`_. Note that opening new
issues on GitHub is restricted to existing contributors; if GitHub does not let
you open one, post the report in the `SUEWS Community`_ instead so a maintainer
can turn it into an issue and add you as a contributor.

What to include in a report
~~~~~~~~~~~~~~~~~~~~~~~~~~~

Including the following helps maintainers reproduce and diagnose your issue:

- Output of ``python3 -c "import supy; supy.show_version(mode='full')"``.
- Operating system, CPU architecture, and Python bitness (from the check in
  :ref:`Checking system and Python requirements`).
- A minimal YAML configuration (plus the ``suews validate`` report) and a short
  forcing excerpt that reproduces the problem.
- The full traceback or relevant log file (captured with
  :func:`supy.enable_file_logging`, ``SUPY_LOGFILE``, or ``SUPY_LOG_DIR``).
- The ``provenance.json`` file (and ``suews diagnose`` summary, if applicable)
  for a completed run.

.. _GitHub issue chooser: https://github.com/UMEP-dev/SUEWS/issues/new/choose
