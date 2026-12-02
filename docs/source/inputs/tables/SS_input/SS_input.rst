:doc-source: hand-written
:orphan:

SUEWS-SPARTACUS (SS) input files
--------------------------------

.. include:: /inputs/tables/legacy-banner.txt



To run SUEWS-SS the SS specific files that need to be modified are:

- :ref:`RunControl.nml <RunControl>`

- `SUEWS_SPARTACUS.nml`

Non-SS specific SUEWS input file parameters also need to have appropriate values.
For example, LAI, albedos and emissivities are used by SUEWS-SS as explained in `more_SS_details`.


RunControl.nml settings
~~~~~~~~~~~~~~~~~~~~~~~
See `NetRadiationMethod` (sensible values are 1001, 1002 or 1003) in :ref:`RunControl.nml <RunControl>`.


SUEWS_SPARTACUS.nml
~~~~~~~~~~~~~~~~~~~~


This file is used to specify the SS model options when coupled to SUEWS.


A sample file of **SUEWS_SPARTACUS.nml** is shown below:

.. literalinclude:: SUEWS_SPARTACUS.nml


The parameters and their setting instructions are provided through the links below:


Geometry-related options
^^^^^^^^^^^^^^^^^^^^^^^^^
.. hlist::
  + :option:`nlayer`
  + :option:`n_vegetation_region_urban`
  + :option:`height`
  + :option:`building_frac`
  + :option:`building_scale`
  + :option:`veg_frac`
  + :option:`veg_scale`
  + :option:`veg_contact_fraction_const <SUEWS_SPARTACUS veg_contact_fraction_const>`
  + :option:`wall_specular_frac`

Shortwave-related options
^^^^^^^^^^^^^^^^^^^^^^^^^

.. hlist::
  + :option:`use_sw_direct_albedo`
  + :option:`sw_dn_direct_frac`
  + :option:`n_stream_sw_urban`
  + :option:`air_ext_sw`
  + :option:`air_ssa_sw`
  + :option:`veg_ssa_sw`
  + :option:`ground_albedo_dir_mult_fact`
  + :option:`alb_roof`
  + :option:`alb_wall`

Longwave-related options
^^^^^^^^^^^^^^^^^^^^^^^^^

.. hlist::
  + :option:`n_stream_lw_urban`
  + :option:`air_ext_lw`
  + :option:`air_ssa_lw`
  + :option:`veg_ssa_lw`
  + :option:`veg_fsd_const <SUEWS_SPARTACUS veg_fsd_const>`
  + :option:`emis_roof`
  + :option:`emis_wall`
  + :option:`roof_albedo_dir_mult_fact`



.. .. toctree::
..    :maxdepth: 1
..    :hidden:

..    SS_input
