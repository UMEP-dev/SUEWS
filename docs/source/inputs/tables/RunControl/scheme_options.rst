:doc-source: hand-written

.. _scheme_options:



Scheme options
~~~~~~~~~~~~~~~~~

.. include:: /inputs/tables/legacy-banner.txt

.. option:: CBLUse

	:Requirement:
		Required
	:Description:
		Determines whether a CBL slab model is used to calculate temperature and humidity.
	:Configuration:
		.. csv-table::
			:file: csv-table/CBLUse.csv
			:header-rows: 1
			:widths: 10 80


.. option:: SnowUse

	:Requirement:
		Required
	:Description:
		Determines whether the snow part of the model runs.
	:Configuration:
		.. csv-table::
			:file: csv-table/SnowUse.csv
			:header-rows: 1
			:widths: 10 80


.. option:: NetRadiationMethod

	:Requirement:
		Required
	:Description:
		Determines method for calculation of radiation fluxes.
	:Configuration:
		.. csv-table::
			:file: csv-table/NetRadiationMethod.csv
			:header-rows: 1
			:widths: 10 80


.. option:: BaseTMethod

	.. deprecated:: v2025a

		This option has been removed. The model now always uses weekday/weekend-specific
		base temperatures (``BaseT_Heating`` and ``BaseT_Cooling``) for HDD/CDD calculations.
		If present in legacy input files, this parameter is ignored.

	:Requirement:
		Optional (ignored)
	:Description:
		Previously determined method for base temperature used in HDD/CDD calculations.
		Now deprecated in favour of always using weekday/weekend-specific base temperatures.

.. option:: EmissionsMethod

	:Requirement:
		Required
	:Description:
		Determines method for QF calculation.

	.. note::

		Methods 11-46 include **biogenic CO2** calculations and are **experimental**.
		While scientifically validated against established photosynthesis models,
		users should verify results for their specific applications.
		See :ref:`SUEWS_BiogenCO2` for required parameters.

	:Configuration:
		.. csv-table::
			:file: csv-table/EmissionsMethod.csv
			:header-rows: 1
			:widths: 10 80


.. option:: StorageHeatMethod

	:Requirement:
		Required
	:Description:
		Determines method for calculating storage heat flux ΔQS.
	:Configuration:
		.. csv-table::
			:file: csv-table/StorageHeatMethod.csv
			:header-rows: 1
			:widths: 10 80


.. option:: OHMIncQF

	:Requirement:
		Required
	:Description:
		Determines whether the storage heat flux calculation uses |Qstar| or ( |Qstar| +QF).
	:Configuration:
		.. csv-table::
			:file: csv-table/OHMIncQF.csv
			:header-rows: 1
			:widths: 10 80


.. option:: StabilityMethod

	:Requirement:
		Required
	:Description:
		Defines which atmospheric stability functions are used.
	:Configuration:
		.. csv-table::
			:file: csv-table/StabilityMethod.csv
			:header-rows: 1
			:widths: 10 80


.. option:: RoughLenHeatMethod

	:Requirement:
		Required
	:Description:
		Determines method for calculating roughness length for heat.
	:Configuration:
		.. csv-table::
			:file: csv-table/RoughLenHeatMethod.csv
			:header-rows: 1
			:widths: 10 80



.. option:: RoughLenMomMethod

	:Requirement:
		Required
	:Description:
		Determines how aerodynamic roughness length (z0m) and zero displacement height (zdm) are calculated.
	:Configuration:
		.. csv-table::
			:file: csv-table/RoughLenMomMethod.csv
			:header-rows: 1
			:widths: 10 80


.. option:: SMDMethod

	:Requirement:
		Required
	:Description:
		Determines method for calculating soil moisture deficit (SMD).
	:Configuration:
		.. csv-table::
			:file: csv-table/SMDMethod.csv
			:header-rows: 1
			:widths: 10 80

.. option:: SOLWEIGUse

	.. deprecated:: v2020a

	:Requirement:
		Required
	:Description:
		Determines whether SOLWEIG is used to calculate detailed radiation balance of all facets.
	:Configuration:
		.. csv-table::
			:file: csv-table/SOLWEIGUse.csv
			:header-rows: 1
			:widths: 10 80

.. option:: WaterUseMethod

	:Requirement:
		Required
	:Description:
		Defines how external water use is calculated.
	:Configuration:
		.. csv-table::
			:file: csv-table/WaterUseMethod.csv
			:header-rows: 1
			:widths: 10 80



.. option:: DiagMethod

	:Requirement:
		Required
	:Description:
		Defines how near surface diagnostics are calculated.
	:Configuration:
		.. csv-table::
			:file: csv-table/DiagMethod.csv
			:header-rows: 1
			:widths: 10 80
