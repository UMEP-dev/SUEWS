:doc-source: hand-written

.. _inputs_main:

Input Files
===========

This section documents SUEWS input files and configuration tooling.

SUEWS supports two configuration formats:

1. **YAML format**: the current, recommended format using a single ``config_suews.yml`` file.
2. **Table-based format**: legacy format (deprecated); ``suews run`` still accepts ``RunControl.nml`` with a deprecation warning. Convert legacy inputs to YAML with ``suews convert``.

.. toctree::
   :maxdepth: 2
   :caption: YAML-based Input Format

   yaml/index
   yaml/temporal-profiles
   yaml/layer-conventions
   forcing-data
   ../data-structures/df_forcing
   timestamp-convention
   surface-data-preparation
   yaml/config-reference/index

.. toctree::
   :maxdepth: 2
   :caption: Tools and Utilities

   transition_guide
   yaml/validation
   yaml/rulebook
