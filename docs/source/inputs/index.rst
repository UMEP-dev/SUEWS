:doc-source: hand-written

.. _inputs_main:

Input Files
===========

SUEWS (Surface Urban Energy and Water Balance Scheme) reads two primary inputs:
a YAML configuration file (``config_suews.yml``) describing the site, initial
states, and model options, and a meteorological forcing dataset.

.. note::

   The legacy table-based input format (``RunControl.nml``) is deprecated;
   ``suews run`` still accepts it with a deprecation warning. Convert legacy
   inputs to YAML with ``suews convert`` (see :doc:`transition_guide`).

.. toctree::
   :maxdepth: 1
   :caption: Configuration

   yaml/index
   yaml/temporal-profiles
   yaml/layer-conventions
   surface-data-preparation
   yaml/config-reference/index

.. toctree::
   :maxdepth: 1
   :caption: Forcing

   forcing-data
   ../data-structures/df_forcing
   timestamp-convention

.. toctree::
   :maxdepth: 1
   :caption: Validation

   yaml/validation
   yaml/rulebook

.. toctree::
   :maxdepth: 1
   :caption: Migration

   transition_guide
