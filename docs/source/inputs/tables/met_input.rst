:doc-source: hand-written

.. _met_input:

Meteorological Input File
-------------------------

.. note::

   This page is part of the reference for the legacy table-based input files.
   Meteorological forcing files are still used by YAML configurations: see
   :ref:`met_forcing` for the current forcing-file format and requirements,
   and :ref:`df_forcing_var` for the authoritative column, unit, range, and
   missing-value reference. The ``RunControl.nml`` options and
   ``SUEWS_SiteSelect.txt`` checks mentioned below apply only to legacy table
   runs; to migrate those, see the :ref:`transition guide <transition_guide>`.

Legacy Table-Run Notes
~~~~~~~~~~~~~~~~~~~~~~

When preparing meteorological files for legacy ``RunControl.nml`` workflows:

- One single meteorological file can be used for all grids
  (``MultipleMetFiles=0`` in ``RunControl.nml``, named ``SS_YYYY_data_tt.txt``)
  or separate files per grid (``MultipleMetFiles=1``, named
  ``SSss_YYYY_data_tt.txt``), where ``tt`` is the temporal resolution in
  minutes.
- Provide separate forcing files for each year; partial-year files are
  supported if they span complete days, and the modelled years must match
  ``SUEWS_SiteSelect.txt``.
- In the 24-column positional layout used by older table runs (before
  named-column forcing), position 20 held ``xsmd`` (observed soil moisture)
  and position 19 held ``Wuh`` in |m^3|. Current forcing contracts use ``sm``
  at position 20 and depth-based ``Wuh`` in mm; see :ref:`df_forcing_var` and
  :ref:`units_migration_guide` for details and conversion rules.

.. versionchanged:: v2017a
   Since v2017a, forcing files no longer need to end with two rows containing
   ``-9`` in the first column.

SSss_YYYY_data_tt.txt
~~~~~~~~~~~~~~~~~~~~~

Canonical forcing columns, units, valid ranges, and physics-conditional
requirements are defined in the generated :ref:`df_forcing_var` reference, and
the historical 24-column positional order is shown in :ref:`met_forcing`.

.. _prepare_forcing_data:

Forcing Variables and Data Preparation
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Do not maintain separate column tables or ad-hoc formatting scripts against
the legacy 24-column layout:

- **Canonical forcing columns, units, valid ranges, and conditional
  requirements**: see the generated :ref:`df_forcing_var`. Note in particular
  that ``qh`` is **sensible heat flux** (W |m^-2|), not specific humidity, and
  ``sm`` replaces legacy ``xsmd``.
- **File layout, named-column headers, unit conversion on load, and timestamp
  rules**: see :ref:`met_forcing` and :ref:`timestamp_convention`.
