:doc-source: hand-written





ESTMinput
~~~~~~~~~

.. note::

   ESTM (``StorageHeatMethod`` = 4) is not available in the current version and is rejected at validation. No current SUEWS code reads ``ESTMinput.nml``; the keys below are kept for historical reference only.

.. option:: TsurfChoice

	:Requirement:
		Not used (ESTM is not available)
	:Description:
		Source of surface temperature data used.
	:Configuration:
		.. csv-table::
			:file: TsurfChoice.csv
			:header-rows: 1
			:widths: auto


.. option:: evolveTibld

	:Requirement:
		Not used (ESTM is not available)
	:Description:
		Source of internal building temperature (Tibld)
	:Configuration:
		.. csv-table::
			:file: evolveTibld.csv
			:header-rows: 1
			:widths: auto


.. option:: IbldCHmod

	:Requirement:
		Not used (ESTM is not available)
	:Description:
		Method to calculate internal convective heat exchange coefficients (CH) for internal building, wall and roof if evolveTibld is 1 or 2.
	:Configuration:
		.. csv-table::
			:file: IbldCHmod.csv
			:header-rows: 1
			:widths: auto


.. option:: LBC_soil

	:Requirement:
		Not used (ESTM is not available)

	:Description:
		Soil temperature at lowest boundary condition [˚C]
	:Configuration:
		to fill


.. option:: Theat_fix

	:Requirement:
		Not used (ESTM is not available)

	:Description:
		Ideal internal building temperature [˚C]
	:Configuration:
		to fill


.. option:: Theat_off

	:Requirement:
		Not used (ESTM is not available)

	:Description:
		Temperature at which heat control is turned off (used when evolveTibld=1) [˚C]
	:Configuration:
		to fill


.. option:: Theat_on

	:Requirement:
		Not used (ESTM is not available)

	:Description:
		Temperature at which heat control is turned on (used when evolveTibld =1) [˚C]
	:Configuration:
		to fill
