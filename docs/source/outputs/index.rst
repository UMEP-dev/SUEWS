:doc-source: hand-written

.. _output_files:

Output Files
============

SUEWS (Surface Urban Energy and Water Balance Scheme) produces output data
documenting simulation results, including energy balance, water balance,
meteorological variables, and model diagnostics. Output is configured in the
``model.control.output`` block of the YAML configuration (format, frequency,
groups, directory, timestamp reference, and streaming); the generated
:ref:`OutputControl reference <outputcontrol>` lists every field, allowed
value, and default, and the pages below explain how the settings behave.

Output variables are organised in groups. For text output and streamed Parquet
output, ``SUEWS`` and ``DailyState`` are saved by default; ``snow``, ``RSL``,
``BL``, ``ESTM``, and ``debug`` can be added to ``groups``. ``BEERS``, ``EHC``,
``NHood``, ``SPARTACUS``, and ``STEBBS`` are provisional: their variables may
change between releases, and naming one in ``groups`` stops the save with an
error unless ``include_provisional: true`` is also set. The deprecated
non-streaming Parquet output ignores ``groups`` and holds every group. Every
variable in every group is listed in the generated :doc:`variables/index`.

For automated tooling, machine-readable output contract artefacts can be
inspected or exported locally with ``suews contracts info output`` and
``suews contracts export output``, or retrieved from the published static
artefacts at `https://suews.io/contracts/output/ <https://suews.io/contracts/output/>`_
(build packaged releases locally with ``make contracts-site``; see
`data interface versioning <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/schema/data_interface_versioning.rst>`_).

.. note::

   With ordinary OHM (storage heat method 1), the ``SUEWS`` group retains all
   seven ``Ts_*_dyohm`` columns, but their values are missing because OHM skips
   the DyOHM temperature calculation. The kernel and text files use ``-999``,
   SuPy DataFrames use ``NaN``, and Parquet files use null. Surface
   temperatures remain available in the columns without the ``_dyohm`` suffix,
   such as ``Ts_Paved`` and ``Ts_Bldgs``.

.. toctree::
   :maxdepth: 1
   :caption: Output data

   text_format
   parquet_format
   timestamps
   units
   streaming

.. toctree::
   :maxdepth: 1
   :caption: Variable reference

   variables/index

.. toctree::
   :maxdepth: 1
   :caption: Run records

   run-records

.. raw:: html

   <script>
   (function () {
     var map = {
       "#outputs-ehc": "../parameterisations-and-sub-models.html#outputs-ehc",
       "#ehc-coupling-and-heat-diagnostics": "../parameterisations-and-sub-models.html#outputs-ehc",
       "#requested-output-units": "units.html#requested-output-units",
       "#output-water-flux-units": "units.html#output-water-flux-units",
       "#water-fluxes-resampling-and-units-metadata": "units.html#output-water-flux-units",
       "#output-stream-chunk": "streaming.html#output-stream-chunk",
       "#streaming-long-runs-to-disk": "streaming.html#output-stream-chunk",
       "#output-temporal-information": "timestamps.html#output-temporal-information",
       "#temporal-information": "timestamps.html#output-temporal-information",
       "#output-saved-timestamp-reference": "timestamps.html#output-saved-timestamp-reference",
       "#saved-timestamp-reference": "timestamps.html#output-saved-timestamp-reference",
       "#restart-checkpoint": "run-records.html#restart-checkpoint",
       "#site-suews-checkpoint-json": "run-records.html#site-suews-checkpoint-json",
       "#run-provenance": "run-records.html#run-provenance",
       "#provenance-json": "run-records.html#provenance-json"
     };
     function forward() {
       var h = window.location.hash;
       if (Object.prototype.hasOwnProperty.call(map, h)) {
         window.location.replace(map[h]);
       }
     }
     forward();
     window.addEventListener("hashchange", forward);
   })();
   </script>
