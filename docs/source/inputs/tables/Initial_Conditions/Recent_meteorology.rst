:doc-source: hand-written

.. _Recent_meteorology:



Recent meteorology
~~~~~~~~~~~~~~~~~~

.. option:: DaysSinceRain

	:Requirement:
		Optional
	:Description:
		Days since rain [d]
	:Configuration:
		Important to use correct value if starting in summer season If starting when external water use is not occurring it will be reset with the first rain so can just be set to 0. If unknown, SUEWS sets to zero by default. Used to model irrigation.

		.. note::
			The legacy table loader does not currently carry this value into model state: it initialises every entry of the internal ``hdd_id`` array (one entry of which holds days since rain) to zero.


.. option:: Temp_C0

	:Requirement:
		Optional
	:Description:
		Initial air temperature [degC]
	:Configuration:
		If omitted, the legacy table loader uses a fixed default of 10 degC; it does not derive a value from the forcing data.

		.. note::
			The legacy table loader does not currently carry this value into model state: it initialises every entry of the internal ``hdd_id`` array (one entry of which holds this temperature) to zero.
