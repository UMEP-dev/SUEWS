:doc-source: hand-written

Surface water balance and hydrology
===================================

Water balance
-------------

The running water balance at each time step is based on the urban water balance model of :cite:t:`G86` and urban evaporation-interception scheme of :cite:t:`GO91`.

-  Precipitation is a required variable in the meteorological forcing file.
-  Irrigation can be modelled :cite:`J11` or observed values can be provided if data are available.
-  Drainage equations and coefficients to use must be specified in the input files.
-  Soil moisture can be calculated by the model.
-  Runoff is permitted:

   -  between surface types within each model grid
   -  between model grids (|NotAvail|)
   -  to deep soil
   -  to pipes.

Runoff Generation
~~~~~~~~~~~~~~~~~

SUEWS generates surface runoff through two primary mechanisms, both calculated at each model timestep:

1. **Infiltration Excess Runoff (Hortonian Overland Flow)**

   When the rate at which water reaches a surface exceeds the infiltration capacity (a fixed threshold of 10 mm |h^-1|, which is not a configuration setting), the excess becomes runoff. The water tested against the threshold is the total supplied to the surface in the timestep, not precipitation alone: precipitation plus external water use (irrigation), drainage redistributed from other surfaces in the grid, and water flowing in from neighbouring grids:

   .. math::

      R_\text{I} = W_\text{in} - I_\text{th}

   where:

   - :math:`R_\text{I}` is the infiltration excess runoff rate
   - :math:`W_\text{in}` is the total water input to the surface at the current timestep (precipitation, irrigation, redistributed drainage and incoming water)
   - :math:`I_\text{th}` is the infiltration capacity threshold (adjusted for timestep duration)

   This mechanism applies to the impervious (paved, buildings) and pervious land surfaces; open water generates runoff only through the saturation excess below.

2. **Saturation Excess Runoff**

   Runoff is generated when surface or soil storage capacities are exceeded:

   - **Impervious surfaces** (paved, buildings): When surface water storage exceeds the maximum storage capacity
   - **Pervious surfaces** (vegetation, bare soil): When soil moisture storage exceeds the soil storage capacity
   - **Water bodies**: When water level exceeds the defined state limit

   For pervious surfaces, the saturation excess is calculated as:

   .. math::

      R_\text{S} = \max(0, S - S_\text{max})

   where:

   - :math:`R_\text{S}` is the saturation excess runoff
   - :math:`S` is the current soil moisture storage
   - :math:`S_\text{max}` is the soil storage capacity

**Timestep Considerations**

All runoff calculations are performed at the model timestep (typically 5 minutes to 1 hour). The infiltration threshold is automatically adjusted based on the timestep duration to maintain consistency:

.. math::

   I_\text{th}(\Delta t) = \frac{I_\text{th,hourly}}{n}

where :math:`n` is the number of timesteps per hour.

**Water Routing**

After generation, runoff is routed according to each land cover's water distribution (``waterdist``), which specifies:

- Fractions going directly to runoff pipes
- Fractions redistributed between surfaces
- Fractions directed to soil storage (for pervious surfaces)

Runoff above the pipe capacity (``pipecapacity``) is routed to the water surface according to the site property ``runofftowater``.

The total runoff from a grid cell includes contributions from all surface types, subject to pipe capacity limitations. For YAML ``waterdist`` keys, active-surface requirements (``sfr > 0``), load-time zero normalisation, and post-load validation rules, see :ref:`waterdist_yaml_rules` and :doc:`/inputs/yaml/config-reference/waterdistribution`.
