:doc-source: hand-written

.. _units_reference:

Units and unit syntax
=====================

SUEWS keeps plain numbers inside and acts on units only at its edges.
A single module, ``supy.units``, defines the strict ASCII subset of the CF
Conventions (UDUNITS-2) unit syntax, its parser, and the linear or affine
conversion function shared by those edges.

Every unit string accepted by :func:`~supy.units.parse_unit` is a valid
UDUNITS-2 string with the same meaning. The reverse does not hold: spellings
that UDUNITS-2 tolerates (such as carets, slashes, ``degK``, or ``days``) are
rejected so that unit metadata follows one consistent notation across forcing,
configuration, and output.

For boundary-specific guides and upgrade instructions, see:

- :ref:`met_forcing` for declaring forcing file units in Python;
- :doc:`/outputs/units` for requested output units, water fluxes, resampling,
  and output metadata;
- :ref:`units_migration_guide` for contract changes across forcing and output.

Units at the model boundaries
-----------------------------

.. list-table:: How each layer handles units
   :header-rows: 1
   :widths: 18 28 54

   * - Layer
     - Unit conversion
     - Scope and metadata
   * - Forcing input
     - Yes, at the Python file-loading boundary
     - Pass ``units=`` (mapping file column names or aliases to unit strings)
       to :class:`~supy.SUEWSSimulation`,
       :meth:`~supy.SUEWSSimulation.update_config`,
       :meth:`~supy.SUEWSSimulation.update_forcing` (file inputs),
       ``SUEWSForcing.from_file``, or
       ``supy.util.read_forcing`` (the deprecated
       ``supy.load_forcing_grid`` also accepts ``units=``). Declared columns
       are converted before validation and resampling by the shared loader
       (``supy._load._convert_forcing_units``) while preserving missing values
       (``NaN`` and ``-999``). Undeclared columns retain their default file
       interpretation, and ``units=`` is never stored in YAML. Separately, the
       forcing registry applies ``to_runtime_unit`` on load and ``to_file_unit``
       when saving native files with ``SUEWSForcing.save``
       (``format="suews"``) for variables whose runtime unit differs from their
       file unit (currently ``pres``: ``kPa`` in files, ``hPa`` in memory).
       ``SUEWSForcing.save`` does not accept a ``units=`` mapping;
       ``format="csv"`` writes the in-memory frame as held.
   * - Output
     - Yes, at the Python output boundary
     - ``SUEWSOutput.units`` returns a read-only mapping of column
       identities to the units actually held; its ``metadata`` property
       (``output.units.metadata``) exposes per-column CF fields (``units``,
       ``cell_methods``, ``description``, and when present ``interval`` and
       ``units_metadata``). Note that ``output.metadata`` holds simulation run
       metadata rather than per-column units. For output retained in memory,
       pass ``units=`` to ``SUEWSOutput.to_units``, ``SUEWSOutput.save``, or
       :meth:`~supy.SUEWSSimulation.save` to convert columns without modifying
       model state or the original output (output already streamed to disk
       cannot be converted after writing). Saved text files write a companion
       ``<filename>.units.json`` sidecar (``output_contract_version``,
       ``supy_version``, ``columns``, and ``daily_coverage_s`` when
       applicable). Saved Parquet files record the same per-column fields in
       Arrow field metadata and store ``output_contract_version``,
       ``supy_version``, and ``PANDAS_ATTRS`` in Arrow schema metadata.
   * - YAML configuration and data model
     - No (metadata only)
     - Fields declare either a fixed ``unit`` string (validated against
       ``supy.units``, or ``None`` for unitless flags and selectors) or a
       mutually exclusive ``conditional_unit`` specification bound to a
       selector field (``sibling`` or ``config`` scope, defined in
       ``supy.data_model.core.unit_metadata``). A ``conditional_unit`` branch
       uses one of three kinds: ``cf`` (a fixed CF unit string), ``formula`` (a
       symbolic dimensional expression whose exponent depends on dimensionless
       sibling fields via ``base_units`` and ``depends_on``), or
       ``empirical_base`` (the base of an empirical power with reciprocal,
       non-offset ``basis_unit`` and ``log_unit``). YAML does not convert
       arbitrary user-supplied units; supply values in each parameter's
       documented unit.
   * - Rust bridge and Fortran kernel
     - No user-declared conversion
     - Bridge transport codecs (such as ``output_line``) and the Fortran kernel
       pass plain numbers only, with no user-declared unit conversion or
       unit-metadata processing; canonical variable names and units are owned
       by Python's registries (individual Fortran physics routines still apply
       fixed internal conversions such as degrees Celsius to kelvin where
       required). In the standalone ``suews-engine`` CLI, the forcing file
       adapter retains the existing file-to-kernel pressure conversion
       (``kPa`` to ``hPa``), and the optional Arrow IPC writer serialises raw
       ``Float64`` kernel outputs without reinterpreting units.
   * - CLI
     - Legacy soil column only
     - ``suews convert --source-unit`` (also exposed as
       ``suews schema convert-soil``) declares the confirmed unit of the forcing
       soil column during coordinated conversion, accepting ``m3 m-3``,
       ``kg kg-1``, ``mm``, or ``kg m-2`` depending on the selector and contract
       (for canonical ``sm``, ``kg m-2`` only). There is no generic ``--units``
       flag on ``suews run``, ``suews validate``, or other CLI subcommands.

Unit syntax rules
-----------------

:func:`~supy.units.parse_unit` accepts a closed, strict subset of CF / UDUNITS-2
ASCII syntax:

- **Input types**: a ``str``, an existing :class:`~supy.units.Unit` (returned
  unchanged), or ``None`` (which returns :data:`~supy.units.NO_UNIT`). Any other
  type raises :exc:`~supy.units.UnitError`.
- **Dimensionless vs no unit**: write ``"1"`` for a dimensionless physical
  quantity (such as albedo, emissivity, or a count). Use ``None``
  (:data:`~supy.units.NO_UNIT`) for flags, physics selectors, and integer codes
  that have no unit at all. ``"1"`` is accepted only on its own, not inside a
  compound unit.
- **Whitespace**: tokens are separated by single ASCII spaces (for example
  ``W m-2``, ``kg m-3``, ``umol m-2 s-1``). Empty strings, leading or trailing
  whitespace, repeated spaces, and other whitespace characters are rejected.
- **Token grammar**: each space-separated token must match the regular
  expression:

  .. code-block:: text

     ^(?P<symbol>[A-Za-z_%]+)(?P<exponent>-?[1-9][0-9]*)?$

  Each ``symbol`` must be a key in :data:`~supy.units.VOCABULARY` (other than
  ``"1"`` inside a compound unit). The optional ``exponent`` is a non-zero
  integer without leading zeros and without a leading ``+`` sign (so ``m0``,
  ``m+2``, ``m02``, and ``m-0`` are rejected); when omitted, the exponent is
  ``1``. Non-ASCII characters (such as degree signs, Greek letters, or Unicode
  superscripts) are rejected.
- **Rejected operators**: the following characters and tokens are explicitly
  rejected with a hint:

  .. list-table:: Rejected operators in unit strings
     :header-rows: 1
     :widths: 16 32 52

     * - Operator
       - Rejected example
       - Required form
     * - ``^``
       - ``W m^-2``
       - Write exponents inline: ``W m-2``.
     * - ``**``
       - ``W m**-2``
       - Write exponents inline: ``W m-2``.
     * - ``/``
       - ``m/s``
       - Write a product with negative exponents: ``m s-1``.
     * - ``*``
       - ``W*m-2``
       - Separate symbols with a single space: ``W m-2``.
     * - ``.``
       - ``W.m-2``
       - Separate symbols with a single space: ``W m-2``.

- **Base dimensions**: every parsed :class:`~supy.units.Unit` (except
  :data:`~supy.units.NO_UNIT`, whose ``dimension`` is ``None``) stores a
  six-tuple of integer exponents in the order
  ``(length, mass, time, temperature, amount, luminosity)``. A value ``x`` in a
  unit corresponds to ``x * scale + offset`` in SI base units. Angles are
  dimensionless (radian = 1), matching SI and UDUNITS-2.

Supported unit symbols
----------------------

:data:`~supy.units.VOCABULARY` contains 27 allowed symbols, grouped below by
quantity category. All scale factors convert to SI base units (``m``, ``kg``,
``s``, ``K``, ``mol``, ``cd``); the additive offset is ``0.0`` for every symbol
except ``degC`` (``273.15`` K).

.. list-table:: Complete list of symbols in ``supy.units.VOCABULARY``
   :header-rows: 1
   :widths: 20 16 20 22 22

   * - Category
     - Symbol
     - Meaning
     - Scale to SI (offset)
     - SI dimension
   * - Dimensionless
     - ``1``
     - Dimensionless unit
     - ``1.0``
     - Dimensionless
   * - Dimensionless
     - ``%``
     - Percent
     - ``0.01``
     - Dimensionless
   * - Dimensionless
     - ``degree``
     - Plane angle
     - ``pi / 180`` (rad)
     - Dimensionless
   * - Dimensionless
     - ``degrees_north``
     - Latitude
     - ``pi / 180`` (rad)
     - Dimensionless
   * - Dimensionless
     - ``degrees_east``
     - Longitude
     - ``pi / 180`` (rad)
     - Dimensionless
   * - Length and area
     - ``m``
     - Metre
     - ``1.0``
     - L
   * - Length and area
     - ``mm``
     - Millimetre
     - ``1e-3``
     - L
   * - Length and area
     - ``cm``
     - Centimetre
     - ``1e-2``
     - L
   * - Length and area
     - ``km``
     - Kilometre
     - ``1e3``
     - L
   * - Length and area
     - ``ha``
     - Hectare (10 000 |m^2|)
     - ``1e4``
     - L2
   * - Mass
     - ``kg``
     - Kilogram
     - ``1.0``
     - M
   * - Mass
     - ``g``
     - Gram
     - ``1e-3``
     - M
   * - Time
     - ``s``
     - Second
     - ``1.0``
     - T
   * - Time
     - ``min``
     - Minute
     - ``60.0``
     - T
   * - Time
     - ``h``
     - Hour
     - ``3600.0``
     - T
   * - Time
     - ``d``
     - Day
     - ``86400.0``
     - T
   * - Temperature
     - ``K``
     - Kelvin
     - ``1.0``
     - Theta
   * - Temperature
     - ``degC``
     - Degree Celsius
     - ``1.0`` (``+273.15``)
     - Theta
   * - Amount of substance
     - ``mol``
     - Mole
     - ``1.0``
     - N
   * - Amount of substance
     - ``umol``
     - Micromole (ASCII ``u``)
     - ``1e-6``
     - N
   * - Energy, power, pressure
     - ``J``
     - Joule
     - ``1.0``
     - L2 M T-2
   * - Energy, power, pressure
     - ``W``
     - Watt
     - ``1.0``
     - L2 M T-3
   * - Energy, power, pressure
     - ``kW``
     - Kilowatt
     - ``1e3``
     - L2 M T-3
   * - Energy, power, pressure
     - ``Pa``
     - Pascal
     - ``1.0``
     - L-1 M T-2
   * - Energy, power, pressure
     - ``hPa``
     - Hectopascal
     - ``1e2``
     - L-1 M T-2
   * - Energy, power, pressure
     - ``kPa``
     - Kilopascal
     - ``1e3``
     - L-1 M T-2
   * - Illuminance
     - ``lx``
     - Lux (cd sr |m^-2|)
     - ``1.0``
     - L-2 Jv

In the final column, ``L`` is length, ``M`` is mass, ``T`` is time, ``Theta`` is
temperature, ``N`` is amount of substance, and ``Jv`` is luminous intensity (the
steradian is dimensionless).

Rejected spellings and replacements
-----------------------------------

Legacy SUEWS spellings and broader UDUNITS-2 aliases are rejected with targeted
error messages. The table below lists all 16 entries in the parser's hint table
(checked for the whole string, for each token, and for each token's symbol
prefix, so compound forms such as ``g C m-2`` or ``kg cap-1`` are caught too).

.. list-table:: Commonly rejected spellings and replacement guidance
   :header-rows: 1
   :widths: 22 78

   * - Rejected spelling
     - Replacement / parser guidance
   * - ``-``
     - Use ``1`` for a dimensionless quantity, or no unit (``None``) for a flag or code.
   * - ``dimensionless``
     - Use ``1``.
   * - ``degK``
     - Use ``K``.
   * - ``deg_C``
     - Use ``degC``.
   * - ``Celsius``
     - Use ``degC``.
   * - ``degrees``
     - Use ``degree``.
   * - ``days``
     - Use ``d``.
   * - ``day``
     - Use ``d``.
   * - ``hours``
     - Use ``h``.
   * - ``hour``
     - Use ``h``.
   * - ``DOY``
     - A day of year is a count: use ``1``.
   * - ``cap``
     - Counted objects leave the unit; say "per person" in the description.
   * - ``people``
     - Counted objects leave the unit; say "per person" in the description.
   * - ``vehicle``
     - Counted objects leave the unit; describe the count instead.
   * - ``C``
     - A substance leaves the unit (UDUNITS-2 reads ``C`` as coulomb); describe it instead.
   * - ``CO2``
     - A substance leaves the unit; describe it instead.

Special cases and caveats
-------------------------

Temperature scales and differences
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``degC`` is the only symbol with a non-zero additive offset (``273.15`` K).
Because offset scales are ambiguous inside products or powers,
:func:`~supy.units.parse_unit` requires ``degC`` to stand alone with exponent
``1``: strings such as ``degC d``, ``W m-2 degC-1``, or ``degC2`` are rejected.
Use ``K`` for temperature differences and compound temperature units (for
example ``K d`` for degree-days or ``W m-2 K-1`` for a heat-transfer
coefficient).

When calling :func:`~supy.units.convert`:

- The default (``units_metadata=None`` or
  ``units_metadata="temperature: on_scale"``) applies the affine offset between
  ``degC`` and ``K`` (``0.0 degC`` becomes ``273.15 K``).
- Passing ``units_metadata="temperature: difference"`` applies the scale factor
  only, omitting the offset (``2.0 degC`` stays ``2.0 K``).
- Supplying a non-``None`` ``units_metadata`` for a unit without a temperature
  dimension, or supplying any other value for ``units_metadata``, raises
  :exc:`~supy.units.UnitError`.

Soil water stores and fractions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Soil water stores use mass per area (``kg m-2``). Volume fractions
(``m3 m-3``) and mass fractions (``kg kg-1``) are both valid units in the
vocabulary and both reduce to the same dimensionless tuple
``(0, 0, 0, 0, 0, 0)``, although they represent different physical quantities.
Neither shares the dimension of ``kg m-2``, so converting either fraction to a
store requires physical information beyond units: layer thickness (and rock
fraction adjustment when on a fine-earth basis), plus dry bulk density for
gravimetric (``kg kg-1``) inputs. Forcing contract ``2.0.0`` and later represent
observed liquid soil water with ``sm`` in kg |m^-2|; the legacy ``SMDMethod=2``
gravimetric input is a mass fraction (kg |kg^-1|). See
:ref:`units_migration_observed_soil` and :ref:`units_migration_guide` for
converting legacy ``xsmd`` files.

Water fluxes and amounts
~~~~~~~~~~~~~~~~~~~~~~~~

In general conversion, :func:`~supy.units.convert` rejects converting between
length (``mm``) and mass per area (``kg m-2``), because their dimensions differ.
At the forcing and output boundaries, liquid-water fluxes and daily water totals
use dedicated boundary conversions that relate 1 mm of liquid water to
1 kg |m^-2|. Saved output writes interval water fluxes as interval-mean rates
(default ``kg m-2 s-1``), whereas ``DailyState`` water totals remain daily
amounts, in mm by default (alternative amount units such as ``kg m-2`` or ``m``
can be requested; rate units are refused). See :doc:`/outputs/units` (and
:ref:`met_forcing` for declared rain and water-use rates on input) for the full
rules.

Python API (supy.units)
-----------------------

.. currentmodule:: supy.units

The public surface of ``supy.units`` is intentionally small (``__all__``).
General conversions operate elementwise on scalars, NumPy arrays, and pandas
objects, forming the scale ratio before multiplying values and preserving a
pandas index:

.. code-block:: python

   from supy.units import convert, parse_unit

   parse_unit("W m-2").dimension == parse_unit("J m-2 s-1").dimension  # True
   float(convert(100.0, "kPa", "hPa"))                                 # 1000.0
   float(convert(20.0, "degC", "K"))                                   # 293.15
   float(convert(2.0, "degC", "K", units_metadata="temperature: difference"))  # 2.0

.. autosummary::
   :nosignatures:

   parse_unit
   convert
   Unit
   UnitError
   NO_UNIT
   VOCABULARY

.. autofunction:: parse_unit

.. autofunction:: convert

.. autoclass:: Unit
   :members: is_no_unit, is_dimensionless, is_convertible

.. autoexception:: UnitError
   :show-inheritance:

.. autodata:: NO_UNIT
   :no-value:

.. autodata:: VOCABULARY
   :no-value:
