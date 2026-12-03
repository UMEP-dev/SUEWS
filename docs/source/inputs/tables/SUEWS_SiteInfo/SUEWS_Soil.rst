:doc-source: hand-written

.. _SUEWS_Soil:



SUEWS_Soil.txt
~~~~~~~~~~~~~~

.. include:: /inputs/tables/legacy-banner.txt

SUEWS_Soil.txt specifies the characteristics of the sub-surface soil below each of the non-water surface types (Paved, Bldgs, EveTr, DecTr, Grass, BSoil).
The model does not have a soil store below the water surfaces.
Note that these sub-surface soil stores are different to the bare soil/unmamnaged surface cover type.
Each of the non-water surface types need to link to soil characteristics specified here.
If the soil characteristics are assumed to be the same for all surface types, use a single code value to link the characteristics here with the SoilTypeCode columns in `SUEWS_NonVeg.txt` and `SUEWS_Veg.txt`.

Soil moisture can either be provided using observational data in the met
forcing file (the ``xsmd`` column when ``SMDMethod`` = 1 or 2), or modelled by SUEWS (``SMDMethod`` = 0).

Using Observed Soil Moisture
^^^^^^^^^^^^^^^^^^^^^^^^^^^^

In legacy table-based inputs, selecting observed soil moisture (``SMDMethod`` = 1
or 2 in ``RunControl.nml``) reads the ``xsmd`` column from the forcing file. In
the current YAML schema, observed soil moisture uses the canonical ``sm``
forcing column together with ``model.physics.soil_moisture`` and site-level
``soil_observation`` metadata (and ``soil_field_capacity`` on active non-water
surfaces). See :input:option:`soil_moisture` and
:input:option:`soil_observation` in the generated
:doc:`YAML configuration reference </inputs/yaml/config-reference/index>`, and
:ref:`units_migration_observed_soil` for migrating legacy ``xsmd`` inputs.

.. DON'T manually modify the csv file below
.. as it is regenerated automatically on Read the Docs builds (READTHEDOCS=True):
.. edit the item descriptions in file `Input_Options.rst`

.. csv-table::
  :file: csv-table/SUEWS_Soil.csv
  :header-rows: 1
  :widths: 5 25 5 65

.. only:: html

    An example `SUEWS_Soil.txt` can be found below:

    .. literalinclude:: sample-table/SUEWS_Soil.txt

.. only:: latex

    An example `SUEWS_Soil.txt` can be found in the online version.
