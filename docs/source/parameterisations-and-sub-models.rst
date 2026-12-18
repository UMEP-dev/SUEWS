:doc-source: hand-written

.. _physics_schemes:

Urban climate processes in SUEWS
================================

SUEWS (Surface Urban Energy and Water Balance Scheme) represents urban energy,
water, and carbon exchange at the neighbourhood scale. Choose a page below for
the physical principles and active schemes of each process, or see model
integration for timestep coupling and scheme status.

.. toctree::
   :maxdepth: 1
   :caption: Foundations

   parameterisations/urban-surface

.. toctree::
   :maxdepth: 1
   :caption: Energy exchange

   parameterisations/radiation
   parameterisations/anthropogenic-emissions
   parameterisations/storage-heat
   parameterisations/turbulent-fluxes

.. toctree::
   :maxdepth: 1
   :caption: Water and snow

   parameterisations/water-balance
   parameterisations/snow

.. toctree::
   :maxdepth: 1
   :caption: Local climate

   parameterisations/surface-layer-profiles
   parameterisations/mean-radiant-temperature

.. toctree::
   :maxdepth: 1
   :caption: Model integration

   parameterisations/model-integration

.. Legacy fragment forwarder: keeps external links and shared redirects.yaml
   entries (which serve both stable and latest) resolving after splitting the
   single-page chapter into docs/source/parameterisations/. Ignored by LaTeX.

.. raw:: html

   <script>
   (function () {
     var map = {
       "#parameterisations-and-sub-models-within-suews": "#urban-climate-processes-in-suews",
       "#aerodynamic-resistance-and-stability": "parameterisations/model-integration.html#aerodynamic-resistance-and-stability",
       "#aerodynamic-resistance-limit": "parameterisations/model-integration.html#aerodynamic-resistance-limit",
       "#net-all-wave-radiation-q": "parameterisations/radiation.html#net-all-wave-radiation-q",
       "#direct-and-diffuse-shortwave-partitioning": "parameterisations/radiation.html#direct-and-diffuse-shortwave-partitioning",
       "#shortwave-partition": "parameterisations/radiation.html#shortwave-partition",
       "#beers-building-envelope-energy-radiation-scheme": "parameterisations/mean-radiant-temperature.html#beers-building-envelope-energy-radiation-scheme",
       "#beers-scheme": "parameterisations/mean-radiant-temperature.html#beers-scheme",
       "#anthropogenic-heat-flux-q-f": "parameterisations/anthropogenic-emissions.html#anthropogenic-heat-flux-q-f",
       "#storage-heat-flux-delta-q-s": "parameterisations/storage-heat.html#storage-heat-flux-delta-q-s",
       "#ohm-smooth-coefficient-transitions": "parameterisations/storage-heat.html#ohm-smooth-transitions",
       "#ohm-smooth-transitions": "parameterisations/storage-heat.html#ohm-smooth-transitions",
       "#ehc-coupling-and-heat-diagnostics": "parameterisations/storage-heat.html#outputs-ehc",
       "#outputs-ehc": "parameterisations/storage-heat.html#outputs-ehc",
       "#turbulent-heat-fluxes-qh-and-qe": "parameterisations/turbulent-fluxes.html#turbulent-heat-fluxes-qh-and-qe",
       "#water-balance": "parameterisations/water-balance.html#water-balance",
       "#runoff-generation": "parameterisations/water-balance.html#runoff-generation",
       "#snowmelt": "parameterisations/snow.html#snowmelt",
       "#convective-boundary-layer": "parameterisations/model-integration.html#convective-boundary-layer",
       "#wind-temperature-and-humidity-profiles-in-the-roughness-sublayer": "parameterisations/surface-layer-profiles.html#rsl-mod",
       "#rsl-mod": "parameterisations/surface-layer-profiles.html#rsl-mod",
       "#rsl-diag-heights": "parameterisations/surface-layer-profiles.html#rsl-diag-heights",
       "#spartacus-surface-ss": "parameterisations/radiation.html#spartacus-surface-ss",
       "#spartacus-surface": "parameterisations/radiation.html#spartacus-surface",
       "#introduction-to-ss": "parameterisations/radiation.html#introduction-to-ss",
       "#schematic-tree-canopy": "parameterisations/radiation.html#schematic-tree-canopy",
       "#suews-ss-characteristics": "parameterisations/radiation.html#suews-ss-characteristics",
       "#rsl-and-ss-canopy-representation": "parameterisations/radiation.html#rsl-and-ss-canopy-representation",
       "#suews-rsl": "parameterisations/radiation.html#suews-rsl",
       "#vertial-layers-ss": "parameterisations/radiation.html#vertial-layers-ss",
       "#how-to-use-suews-ss": "parameterisations/radiation.html#how-to-use-suews-ss",
       "#more-background-information": "parameterisations/radiation.html#more-background-information",
       "#more-ss-details": "parameterisations/radiation.html#more-ss-details",
       "#vegetation-single-scattering-albedo-ssa": "parameterisations/radiation.html#vegetation-single-scattering-albedo-ssa",
       "#rami5": "parameterisations/radiation.html#rami5"
     };
     function forward() {
       var h = window.location.hash;
       if (Object.prototype.hasOwnProperty.call(map, h)) {
         window.location.replace(map[h]);
       }
     }
     forward();
     window.addEventListener("hashchange", forward);
   })();
   </script>
