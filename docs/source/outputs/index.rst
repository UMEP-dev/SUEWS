:doc-source: hand-written

.. _output_files:

Output Files
============

This section documents SUEWS simulation outputs, covering energy and water
balances, meteorology, and diagnostics. Configure output format, frequency,
groups, directory, timestamp reference, and streaming in
``model.control.output`` (see :ref:`OutputControl <outputcontrol>` for every
field and default), and use the pages below for file formats, variable
definitions, and run records.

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
