:doc-source: hand-written

.. _layer_conventions:

Vertical and Material Layer Conventions
=======================================

SUEWS uses the word *layer* for two independent coordinates: vertical position
above ground and position from the exposed surface inward. Keeping these
coordinates separate is important when defining roof and wall properties and
when choosing a storage-heat or radiation method.

Two independent layer coordinates
---------------------------------

**SPARTACUS vertical layers** (``vertical_layers`` in YAML) divide the height
range from ground level to the maximum building height. Each layer is a height
interval bounded by horizontal planes, and the layers are ordered from the
ground upward. Layer ``i`` extends from ``height[i]`` to ``height[i+1]``.
``walls[i]`` describes a vertical facade spanning layer ``i``, while
``roofs[i]`` describes horizontal roof area associated with that layer:

.. code-block:: text

   height[i+1] ---------------- roof[i] (horizontal upper surface)
                    |
                    | wall[i] (vertical facade)
                    |
   height[i]   ---------------- lower boundary

Thus, a roof in a vertical layer is still a horizontal surface, and a wall in
a vertical layer is still a vertical surface. The vertical-layer index only
identifies the facet's position between the ground and maximum building height.

For SPARTACUS-Surface radiation, ``veg_frac`` and ``veg_scale`` must both
be zero in layers starting at or above the tallest tree crown.
The default NARP sample is not a SPARTACUS reference configuration.
Changing the radiation selector alone fails validation, because SPARTACUS with
buildings also needs a storage-heat method that resolves roofs and walls:
``storage_heat: ehc``, or ``storage_heat: stebbs`` with
``model.physics.stebbs.enabled: true``. STEBBS is still in development, so a
configuration that uses it passes only ``suews validate --mode dev``. With
``net_radiation: {spartacus: {ldown: air}}``, ``storage_heat: ehc`` and
``ohm_inc_qf: exclude``, the sample configuration passes validation and
completes a short regression run. This does not
establish observational validity for the resulting configuration.

**Material layers** (``thermal_layers`` in YAML) are five layers ordered from
the exposed surface inward. The same index in ``dz``, ``k``, and ``rho_cp``
describes the same material layer:

.. code-block:: text

   atmosphere | material layer 0 | layer 1 | layer 2 | layer 3 | layer 4 | interior/deep material
              <----------------------- surface inward ----------------------->

For a horizontal ground or roof facet, the material layers extend downward.
For a vertical wall facet, they extend horizontally into the wall. Material
layers therefore have no fixed horizontal or vertical orientation; their
direction depends on the surface to which they belong.

Material-layer input structure
------------------------------

Each material layer has three thermal properties:

.. list-table::
   :header-rows: 1
   :widths: 18 22 60

   * - YAML field
     - Unit
     - Meaning
   * - ``dz[j]``
     - m
     - Thickness of material layer ``j``. This is an individual thickness, not
       cumulative depth.
   * - ``k[j]``
     - W |m^-1| |K^-1|
     - Thermal conductivity of material layer ``j``.
   * - ``rho_cp[j]``
     - J |m^-3| |K^-1|
     - Volumetric heat capacity of material layer ``j``.

Supply five entries for each property so that the YAML structure matches the
five material layers used internally by SUEWS. Use the same order, from the
exposed surface inward, for every land-cover, roof, and wall facet. The
thickness values do not need to increase or decrease systematically: they
represent the physical construction chosen for that surface.

.. note::

   For active storage-heat schemes that require material-layer properties, the
   configuration loader and validator enforce ``THERMAL_LAYER_COUNT == 5`` on
   ``thermal_layers`` (``dz``, ``k``, and ``rho_cp``). Supplying fewer than five
   entries fails with a validation error or ``ValueError`` (never an
   ``IndexError``). Always provide five entries per property and note how each
   method uses them:

   - ``ehc`` uses all five material layers of its conducting facets:
     roof, wall, and non-building land covers with SPARTACUS-Surface
     radiation (for water see the table below), or every land cover's
     ``thermal_layers`` (lumped into one plan-area slab) otherwise. The layers
     of buildings can come from the building envelope instead (see
     :ref:`layer_conventions_envelope`).
   - ``dyohm`` uses material layer ``0`` of every SUEWS land-cover surface.
   - ``stebbs`` uses material layer ``0`` only for non-building DyOHM
     surfaces. STEBBS represents the building, so
     ``land_cover.bldgs.thermal_layers`` is not used.
   - ``dyohm_building`` uses material layer ``0`` of ``land_cover.bldgs``;
     non-building surfaces use ordinary OHM.
   - ``ohm`` does not use material-layer properties in the
     storage-heat calculation.
   - ``estm`` is not available and is rejected at validation; its legacy
     implementation used separate five-layer element inputs, not the YAML
     ``thermal_layers`` described on this page.

The following fragment shows one wall facet. It is abbreviated and is not a
complete site configuration.

.. code-block:: yaml

   vertical_layers:
     # Other vertical geometry and facet entries are omitted here.
     walls:
       - alb: {value: 0.25}
         emis: {value: 0.95}
         thermal_layers:
           # exposed surface -> interior
           dz:     {value: [0.02, 0.08, 0.10, 0.05, 0.02]}
           k:      {value: [0.80, 0.04, 1.20, 0.16, 0.50]}
           rho_cp: {value: [1800000, 30000, 2000000, 800000, 1200000]}
         wall_specular_frac: {value: 0.0}

.. _layer_conventions_envelope:

Building construction as real layers
------------------------------------

``building_archetype.envelope`` describes the walls and the roof of a site once,
with the layers that they are built of. The number of layers is free. They run
from outside to inside, as in ``thermal_layers``, but each layer is an entry of
its own with its thickness [m], conductivity [W |m^-1| |K^-1|], density
[kg |m^-3|] and specific heat capacity [J |kg^-1| |K^-1|]. ``insulation: true``
marks the insulation layer. At most one layer of a wall or roof can have it, and
EHC does not use the mark. A wall of three layers and a roof of one, for example:

.. code-block:: yaml

   building_archetype:
     # Other building properties are omitted here.
     area_footprint: {value: 100.0}
     area_wall_external: {value: 200.0}
     envelope:
       wall:
         # outside -> inside
         - thickness: {value: 0.10}
           conductivity: {value: 0.77}
           density: {value: 1750.0}
           specific_heat_capacity: {value: 1000.0}
         - thickness: {value: 0.08}
           conductivity: {value: 0.035}
           density: {value: 30.0}
           specific_heat_capacity: {value: 1400.0}
           insulation: true
         - thickness: {value: 0.10}
           conductivity: {value: 0.51}
           density: {value: 1400.0}
           specific_heat_capacity: {value: 1000.0}
       roof:
         - thickness: {value: 0.20}
           conductivity: {value: 1.40}
           density: {value: 2100.0}
           specific_heat_capacity: {value: 840.0}

The block is optional. A site without it uses ``thermal_layers`` as described
above. With ``storage_heat: ehc``, SUEWS derives the five material layers of the
buildings from the block:

- **With SPARTACUS-Surface radiation**, every roof and wall of
  ``vertical_layers`` takes its layers from ``roof`` and ``wall``. Where the
  construction differs with height, give ``roof_by_height`` and
  ``wall_by_height`` instead, with one list of layers for each vertical layer.
  The ``thermal_layers`` of these roofs and walls can then be left out. If the
  block describes only the walls or only the roof, the others keep their own
  ``thermal_layers``.
  ``land_cover.bldgs.thermal_layers`` is still required, although the
  calculation does not use it.
- **With any other radiation method**, the five layers of ``land_cover.bldgs``,
  which stand for the whole building in the plan-area slab, are derived from
  ``wall`` and ``roof`` together, and ``land_cover.bldgs.thermal_layers`` can be
  left out. The wall counts ``area_wall_external / area_footprint`` times, so
  give both areas. If the block gives only one of ``wall`` and ``roof``,
  ``land_cover.bldgs.thermal_layers`` is still used, and the validator names what
  is missing. ``roof_by_height`` and ``wall_by_height`` are not used here. A site
  without buildings still needs ``land_cover.bldgs.thermal_layers``.

Values in ``thermal_layers`` that differ from the derived ones are not used, and
the validator warns about them. The rulebook describes the checks and how the
five layers are derived: :ref:`validation-rule-building-envelope-layers`,
:ref:`validation-rule-envelope-facet-layers-agree` and
:ref:`validation-rule-envelope-building-slab`.

.. note::

   Using the block can change the results a lot. In a test with the sample
   configuration (``storage_heat: ehc``, NARP radiation, 25 June to 20 July 2012),
   the building layers of the sample were replaced by layers derived from an
   envelope with the wall and roof that the sample gives for STEBBS, and a wall
   area about twice the footprint. The peak of the mean daily
   cycle of storage heat rose from 73 to 148 W |m^-2|. Part of the rise comes from
   the walls, which the layers of the sample do not include, and part from the
   different construction and thickness of the layers.

The other storage-heat methods do not read the block yet. The validator warns if
no chosen method reads it (:ref:`validation-rule-building-envelope-unused`).

When thermal properties affect the calculation
----------------------------------------------

The selected storage-heat method determines which material layers affect model
results. Values can remain in a complete configuration even when a method does
not use them.

.. list-table::
   :header-rows: 1
   :widths: 22 38 40

   * - Storage-heat method
     - Thermal properties that affect the calculation
     - What to provide
   * - Observed storage heat (``observed``) or ordinary OHM (``ohm``)
     - Roof, wall, and land-cover ``dz``, ``k``, and ``rho_cp`` do not affect
       the storage-heat calculation. Ordinary OHM uses prescribed OHM
       coefficients.
     - Thermal properties may remain in the common configuration but are
       ignored by these storage-heat paths.
   * - ESTM (``estm``; not available)
     - ESTM does not consume the YAML roof, wall, or land-cover
       ``thermal_layers`` described on this page. Its legacy implementation
       used separate five-layer inputs for the internal building, wall,
       roof, and ground elements, which the YAML interface does not carry.
     - Selecting ``storage_heat: estm`` is rejected at validation. Use EHC or
       DyOHM; their rows below say which thermal-layer properties each uses.
   * - EHC (``ehc``)
     - With SPARTACUS-Surface radiation (``net_radiation: {spartacus: ...}``),
       all five material layers are used for every roof and wall vertical layer
       and for the non-building land covers (paved, vegetation, bare soil and
       water); the ``land_cover.bldgs`` thermal arrays are not used, because
       the roof and wall facets represent the buildings. With the default
       implicit coupling, a mixed layer as deep as the water on the surface, up
       to 1 m, replaces the first layer of water; the properties of that layer
       then only affect the deep-soil temperature below the five layers (see
       :ref:`outputs_ehc`).
       With any other ``net_radiation`` (for example NARP), every land cover
       with a positive fraction, buildings and water included, is lumped into
       one plan-area slab from its own ``thermal_layers``; roof and wall
       layers are not used.
       The layers of buildings can come from ``building_archetype.envelope``
       instead (see :ref:`layer_conventions_envelope`).
     - Provide complete five-entry ``dz``, ``k``, and ``rho_cp`` arrays in
       ``thermal_layers`` for every land cover. Validation requires them for
       buildings under SPARTACUS and for covers with zero fraction too, although
       the calculation does not use those. With SPARTACUS, also provide them
       for all roof and wall facets. What the building envelope gives can be
       left out, as described in :ref:`layer_conventions_envelope`. With
       SPARTACUS, also give the depth of open water in mm as
       ``initial_states.water.state``, with ``land_cover.water.state_limit``,
       which has no default, at least as large, because water above that limit
       runs off. With implicit coupling and water present, the first entry of
       ``initial_states.water.temperature`` is the initial temperature of the
       mixed layer.
   * - DyOHM for all surfaces (``dyohm``)
     - Only the outermost material layer, index ``0``, affects the dynamic OHM
       coefficients. Buildings use ``land_cover.bldgs.thermal_layers``; each
       non-building land cover uses its own ``thermal_layers``. Roof and wall
       material properties are not used by DyOHM.
     - Provide complete five-entry ``dz``, ``k``, and ``rho_cp`` arrays in
       ``thermal_layers`` for every land cover. Validation requires them for
       covers with zero fraction too. Only element ``0`` affects DyOHM results.
   * - STEBBS buildings with DyOHM non-building surfaces (``stebbs``)
     - STEBBS supplies the building storage heat and roof/wall temperatures, so
       ``land_cover.bldgs.thermal_layers`` is not used. Each non-building land
       cover uses its outermost material layer for dynamic OHM coefficients and
       its DyOHM surface-temperature update. This method requires
       SPARTACUS-Surface net radiation, which uses the separate STEBBS roof and
       wall temperatures.
     - Provide complete five-entry ``dz``, ``k``, and ``rho_cp`` arrays in
       ``thermal_layers`` for every non-building land cover. Validation requires
       them for covers with zero fraction too. Material layer ``0`` supplies the
       properties used by this path. No building material-layer properties are
       required by this method.
   * - Building-only DyOHM (``dyohm_building``)
     - Only the outermost material layer of
       ``land_cover.bldgs.thermal_layers`` affects the building dynamic OHM
       coefficients. Roof and wall material properties are not used, and
       non-building surfaces use ordinary OHM coefficients.
     - Provide complete five-entry ``dz``, ``k``, and ``rho_cp`` arrays in
       ``land_cover.bldgs.thermal_layers``. Validation requires them for a zero
       building fraction too. Only element ``0`` affects the DyOHM building
       calculation. The arrays of the other land covers may be left out.

When roof and wall optical properties affect the calculation
------------------------------------------------------------

SPARTACUS-Surface uses the vertical-layer geometry and the optical properties
of the roof and wall facets:

.. list-table::
   :header-rows: 1
   :widths: 30 22 48

   * - Property
     - Facet
     - Use
   * - ``alb`` and ``emis``
     - Roof and wall
     - Used by SPARTACUS-Surface for shortwave and longwave radiation in each
       vertical layer.
   * - ``roof_albedo_dir_mult_fact``
     - Roof only
     - Used by SPARTACUS-Surface to derive direct-beam roof albedo, only when
       ``properties.spartacus.use_sw_direct_albedo`` is on (default off). Declared
       only on ``roofs[*]`` (``RoofLayer``); legacy copies on ``walls[*]`` are
       deprecated and stripped on load, with a ``DeprecationWarning`` or, for a
       file with an older ``schema_version``, a log message.
   * - ``wall_specular_frac``
     - Wall only
     - Used by SPARTACUS-Surface as the specular fraction of wall shortwave
       reflection. Declared only on ``walls[*]`` (``WallLayer``); legacy copies
       on ``roofs[*]`` are deprecated and stripped on load in the same way.

If SPARTACUS-Surface is not selected, the height-dependent roof and wall
optical properties do not control the standard aggregate radiation calculation.

The geometry and ``alb`` and ``emis`` have no default. If a run with
SPARTACUS-Surface needs one that is missing, it stops and names it.
The transition guide lists :ref:`what is needed <schema_dev37_layer_values>` at a
site with buildings or trees.

Related reference pages
-----------------------

- :ref:`thermallayers`
- :ref:`verticallayers`
- :ref:`rooflayer`
- :ref:`walllayer`
- :ref:`modelphysics`
- :ref:`SPARTACUS-Surface`
