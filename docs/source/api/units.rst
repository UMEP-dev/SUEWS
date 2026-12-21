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

- :doc:`/auto_examples/tutorial_09_working_with_units` for a worked example
  covering forcing input, output conversion, sidecars, and ``supy.units``;
- :ref:`met_forcing` for declaring forcing file units in Python;
- :doc:`/outputs/units` for requested output units, water fluxes, resampling,
  and output metadata;
- :ref:`units_migration_guide` for contract changes across forcing and output.

Units at the model boundaries
-----------------------------

.. list-table:: At-a-glance summary by layer
   :header-rows: 1
   :widths: 22 24 54

   * - Layer
     - Converts units?
     - How it works
   * - Forcing inputs
     - Yes, on load
     - ``units=`` on Python file loaders
   * - Outputs
     - Yes, in memory
     - ``to_units()``, ``save(units=)``, sidecar and Parquet metadata
   * - YAML configuration
     - No
     - Metadata only; enter documented units
   * - CLI
     - Legacy soil only
     - ``suews convert --source-unit``
   * - Bridge and kernel
     - No user-declared
     - Plain numbers; Python owns metadata

Forcing inputs
~~~~~~~~~~~~~~

When a forcing file stores a column in a unit other than the SUEWS default,
pass a ``units=`` mapping of column names (or file aliases) to unit strings on
load -- for example
``units={"Tair": "K", "pres": "hPa", "rain": "mm h-1"}`` on
:class:`~supy.SUEWSSimulation`. The same ``units=`` keyword is accepted by
:meth:`~supy.SUEWSSimulation.update_config`,
:meth:`~supy.SUEWSSimulation.update_forcing` (for file inputs),
``SUEWSForcing.from_file``, and ``supy.util.read_forcing`` (the deprecated
``supy.load_forcing_grid`` also accepts it). SuPy converts only declared
columns before validation and resampling, preserving missing values (``NaN``
and ``-999``); undeclared columns keep their default file interpretation. The
mapping applies only to that load and is never written into YAML; in-memory
forcing data already use runtime units and do not take a file-unit declaration.

Pressure is the one variable whose runtime unit differs from its native file
unit: native forcing files store ``pres`` in ``kPa``, while SuPy holds it in
``hPa`` in memory and converts it back to ``kPa`` when saving a native file
with ``SUEWSForcing.save(..., format="suews")``. ``SUEWSForcing.save`` does not
accept a ``units=`` mapping, and ``format="csv"`` writes the in-memory frame as
held. For the full forcing rules, error messages, and rate-unit requirements,
see :ref:`met_forcing`.

Outputs and saved metadata
~~~~~~~~~~~~~~~~~~~~~~~~~~

After a run, inspect the unit actually held by each column of the returned
``SUEWSOutput`` via ``output.units``, a read-only mapping keyed by ``(group, variable)``. For the
full per-column CF metadata (``units``, ``cell_methods``, ``description``, and
``interval`` or ``units_metadata`` when present), read
``output.units.metadata``; ``output.metadata`` holds simulation run metadata
rather than column units. Unregistered columns are marked explicitly rather
than guessed: ``output.units`` returns ``None`` and ``output.units.metadata``
returns ``{"status": "unknown"}``.

To convert selected output columns without changing model state or the original
output, pass ``units=`` to ``output.to_units`` (for example
``output.to_units({"QE": "kW m-2", "T2": "K"})``), ``output.save`` (for example
``output.save("output", units={"Rain": "mm h-1"})``), or
:meth:`~supy.SUEWSSimulation.save`. Conversion applies only to output retained
in memory; runs streamed directly to disk with ``stream_chunk`` cannot be
converted after writing. When you save
output, every text file ``<filename>`` gets a companion
``<filename>.units.json`` sidecar recording ``output_contract_version``,
``supy_version``, the per-column metadata, and ``daily_coverage_s`` when
applicable. Saved Parquet files embed the same contract version, SuPy version,
and per-column metadata in their Arrow schema and field metadata (along with
the held interval and partial-interval coverage) so reloaded results retain
their recorded units without double-converting. See :doc:`/outputs/units` for
details on water fluxes, resampling, and saved formats.

YAML configuration and CLI
~~~~~~~~~~~~~~~~~~~~~~~~~~

YAML configuration files do not convert arbitrary user-supplied units: supply
every parameter in its documented unit. The configuration schema records fixed
``unit`` metadata (or ``None`` for unitless flags and selectors) and
selector-dependent ``conditional_unit`` metadata for parameters whose unit
depends on an active option, keeping validation and the generated reference
pages aligned with this vocabulary.

On the command line, there is no generic ``--units`` flag on ``suews run``,
``suews validate``, or other subcommands. The only unit option is
``suews convert --source-unit`` (also available as
``suews schema convert-soil``), which declares the confirmed unit of the
forcing soil-moisture column during coordinated conversion from legacy
``xsmd`` files (accepting ``m3 m-3``, ``kg kg-1``, ``mm``, or ``kg m-2``
depending on the selector and contract, and ``kg m-2`` only for canonical
``sm``).

Inside the model engine
~~~~~~~~~~~~~~~~~~~~~~~

Inside the Rust bridge transport codecs and the Fortran kernel, SUEWS passes
plain numbers with no user-declared unit conversion or unit-metadata handling;
Python's registries own canonical variable names and metadata. Individual
Fortran physics routines still perform fixed internal conversions (such as
degrees Celsius to kelvin) where a calculation requires them. In the standalone
``suews-engine`` CLI, the forcing reader retains the standard ``kPa``-to-``hPa``
pressure conversion, and its optional Arrow IPC output writes raw ``Float64``
kernel values without reinterpreting units or writing ``.units.json`` sidecars.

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
- **Token grammar**: except for the standalone dimensionless unit ``"1"``, each
  space-separated token must match the regular expression:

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
