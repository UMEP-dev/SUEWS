:doc-source: hand-written

Output timestamps
=================

Saved SUEWS output follows the interval-end timestamp convention and can be
relabelled on another clock without changing simulated values.

.. _output_temporal_information:

Temporal Information
--------------------

.. note::

   In text output files, the ``Year``, ``DOY`` (day of year), ``Hour`` and
   ``Min`` columns give the **ending timestamp** of each period. By default,
   saved timestamps follow the forcing clock (see :ref:`met_forcing`): local
   standard time, or UTC when ``model.control.forcing.timestamp_reference`` is
   ``utc``.
   ``model.control.output.timestamp_reference`` can relabel saved output on
   another clock (see :ref:`output_saved_timestamp_reference`).

   For example, for hourly data, ``2021-09-12 13:00`` indicates a record for
   the left-open, right-closed period ``(2021-09-12 12:00, 2021-09-12 13:00]``,
   covering model steps ending after 12:00 and up to and including 13:00.

   ``DailyState`` follows the same end-of-period rule (day ``D`` accumulates
   over ``(D 00:00, D+1 00:00]`` and is labelled ``D+1 00:00`` at native
   midnight-aligned, hourly, and daily frequencies, matching ``SUEWS``). See
   :ref:`timestamp_convention` and :ref:`output-dailystate` for details.

.. _output_saved_timestamp_reference:

Saved Timestamp Reference
-------------------------

Saved output follows the configured forcing clock by default (see
:ref:`Temporal Information <output_temporal_information>` above). To relabel the
saved timestamps without changing simulated values, set
``model.control.output.timestamp_reference``:

.. code-block:: yaml

   model:
     control:
       forcing:
         timestamp_reference: utc
       output:
         timestamp_reference: local_standard_time

The supported output values are:

- ``follow``: keep the forcing clock (default);
- ``utc``: label saved output in UTC;
- ``local_standard_time``: label saved output in the site's fixed-offset local
  standard time;
- ``daylight``: label saved output in local daylight time, adding one hour to
  local standard time inside the configured ``startdls`` / ``enddls`` window.

``daylight`` requires both boundaries, which are set in the site's
``properties.anthropogenic_emissions``. Relabelling is presentation-only: it
does not change forcing interpretation, daily boundaries, model timesteps,
fluxes, or state values. Explicit ``utc``, ``local_standard_time``, and
``daylight`` selections add ``_UTC``, ``_STANDARD``, or ``_DAYLIGHT`` to saved
output filenames, and each row goes into the text file for the year of its
label: a run ending at ``2013-01-01 00:00`` puts that last row in a 2013 file.
``follow`` retains the existing filenames and keeps that row in the 2012 file.
