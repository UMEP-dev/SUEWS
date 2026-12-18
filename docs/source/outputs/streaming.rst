:doc-source: hand-written

.. _output_stream_chunk:

Streaming Long Runs to Disk
===========================

A run keeps its whole output in memory until it is saved, so memory grows with
the length of the run and the number of grids. For long runs, set
``stream_chunk`` in the output block to a number of days (1 to 366); 30 (about
a month) or 366 (a calendar year) are good choices:

.. code-block:: yaml

   model:
     control:
       output:
         format: txt
         freq: 3600
         stream_chunk: 30

``suews run`` and :meth:`~supy.SUEWSSimulation.run` then go through each
calendar year in consecutive chunks of up to that many days, each starting at
00:00 plus one model timestep. After each chunk its rows are written by the
same code as :meth:`~supy.SUEWSSimulation.save`, into the usual files (one per
grid, group and year, which later chunks extend), and the chunk is dropped
before the next one runs. Only the groups listed in ``groups`` (default
``SUEWS`` and ``DailyState``) are kept from each chunk; provisional groups
also need ``include_provisional: true``. The files are
byte-identical to those of a run saved whole, for any chunk length. Streaming
needs an output frequency that divides one day and output timestamps on the
forcing clock (``timestamp_reference`` of ``follow`` or the forcing's own
reference); ``chunk_day`` is ignored. The log names the output folder at the
start and reports each chunk as it is written.

With ``format: parquet`` the output is a folder, at the path where a run saved
whole writes its one Parquet file (for example ``KCL_SUEWS_output.parquet/``),
holding one file per chunk named by calendar year and chunk within it
(``part-2012-001.parquet``, ``part-2012-002.parquet``, ...). Each file is
written under a hidden temporary name and then renamed, so it is either whole
or absent. The metadata file is written beside the folder when the run ends.
Read the folder back as one frame with ``pandas.read_parquet(folder)``; its rows
come chunk by chunk, so sort them by grid and time with ``.sort_index()``.
Completed Parquet folders preserve partial-bin coverage from all parts in the first part's schema, which folder readers use.
Completion atomically rewrites the first chunk once to attach this combined metadata, keeping memory bounded by one chunk.
Each part also retains its own coverage metadata.
Only SuPy-owned output attributes are persisted; arbitrary user DataFrame attributes are excluded.

Compared with ``run()`` followed by ``save(format="parquet")``:

- It holds only the groups listed in ``groups``. Parquet saved after a run that
  was not streamed ignores ``groups`` and holds every group the model writes.
- Every group, ``DailyState`` included, is resampled using the same
  ``closed="right", label="right"`` rule and holds the exact same rows and
  values as a run saved whole (for the chosen groups), with day ``D``'s
  ``DailyState`` labelled ``D+1 00:00`` at hourly and daily frequencies and
  aligned on the same row as ``SUEWS``. At the native model timestep
  (``freq == tstep``), neither streamed nor unstreamed Parquet resamples
  ``DailyState``; on midnight-aligned grids the kernel emits day ``D``'s row
  directly on ``D+1 00:00`` (matching the daily ``86400 s`` text file).
- The values keep full double (float64) precision, where text files carry four
  decimal places (water-rate columns are written in exponent notation with ten
  decimal places). Prefer Parquet for streamed runs whose output will be read
  back for analysis.

The output returned to Python holds no rows: read the written files back, for
example with ``pandas.read_csv(path, sep=r"\s+")`` for text or
``pandas.read_parquet(folder)`` for Parquet. The checkpoint file is
replaced at the end of every calendar year. A run that stops part-way can
continue from it: load the checkpoint with
:meth:`~supy.SUEWSSimulation.from_checkpoint` and run from one model timestep
after its ``last_timestamp``. The resumed run starts again from the beginning
of the year it stopped in and rewrites that year's files: in each file it
writes, it keeps the rows up to the checkpoint and replaces everything after
(a file whose header is missing or cut short is written anew), so it ends with
the files of an uninterrupted run, and resuming again from the same checkpoint
gives the same files. With Parquet, the part files of the completed years are
kept as they are, the part files of the years after the checkpoint (chosen by
the year in their names) are deleted and written again, and the temporary file
of a write the interruption cut short is removed. A checkpoint inside a year,
such as the one a completed run writes at its end, is refused when part files
of that year exist, since their names do not show which rows precede it: write
a run continued from such a checkpoint to another folder. A streamed
run that starts afresh, not from a checkpoint, first removes the checkpoint and
``provenance.json`` a previous run left in the output folder (and, for Parquet,
its part files, or its output file saved whole, and its metadata file), so a
failure before its first year end leaves no checkpoint of another run to resume
from.

Limitations:

- Peak memory is about one chunk of the model's full output, every output
  group included, because the model computes all groups for the chunk before
  the unsaved ones are dropped. A run no longer than one chunk therefore gains
  nothing and can peak slightly higher than a run saved whole; the gain grows
  with run length and grid count. As an indication only (peaks depend on the
  machine and the SuPy version), a ten-year run of eight grids at a 5-minute
  timestep saving ``SUEWS`` and ``DailyState`` hourly peaked at about 2.3 GB
  with ``stream_chunk: 30`` and 11 GB with ``stream_chunk: 366``, against
  92 GB for a run saved whole. A one-year single-grid run peaked at 1.5 GB with
  ``stream_chunk: 366``, as when saved whole, and at 0.4 GB with 30. Written
  as Parquet, the ten-year eight-grid run peaked at 2.2 GB with
  ``stream_chunk: 30`` and 11 GB with 366, against 115 GB for a run saved
  whole as Parquet (224 s and 191 s against 587 s); with one grid, at 1.0 GB
  and 2.1 GB against 15 GB.
- The output exists only on disk. Values read back from the text files carry
  the saved text precision, not the full double precision a run kept in memory
  holds; Parquet keeps it.
- Groups not listed in ``groups`` are not kept at all; to analyse another group,
  list it in ``groups`` before the run.
