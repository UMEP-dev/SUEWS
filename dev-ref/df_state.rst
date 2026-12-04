:doc-source: hand-written
:orphan:

.. _df_state_var:

``df_state`` variables
======================

.. warning::

   **DEVELOPER REFERENCE ONLY**: This page documents internal ``df_state``
   structures used by the SuPy Python API for developers.

   **For SUEWS users**: Refer to the
   :doc:`YAML Configuration Format </inputs/yaml/index>` and the generated
   :doc:`configuration reference </inputs/yaml/config-reference/index>` for
   user-facing parameter documentation.

   These columns are managed internally by SuPy and should not be modified
   directly unless you are developing or debugging model internals.

Column Layout and MultiIndex Structure
--------------------------------------

In :attr:`~supy.SUEWSSimulation.state_init` (and the legacy compatibility view
``output.state_final``), ``df_state`` holds one row per grid
(indexed by ``grid``) and a two-level column ``MultiIndex`` ``(var, ind_dim)``:

- ``var``: internal state-table variable name
- ``ind_dim``: flattened array coordinate, ``"0"`` for scalars and stringified
  index tuples such as ``"(0,)"`` or ``"(7, 3, 2)"`` for multi-dimensional
  arrays (see :ref:`df_state_init` for an example)

Authoritative Sources
---------------------

Because ``df_state`` mixes user configuration fields, derived quantities, and
runtime kernel state, parameter definitions are maintained directly in code
and in the generated configuration reference rather than duplicated here:

- **User-facing configuration parameters**: meanings, units, defaults, and
  constraints live in the generated
  :doc:`configuration reference </inputs/yaml/config-reference/index>`, built
  from the Pydantic models under ``src/supy/data_model/``.
- **Column metadata and input/inout classification**: internal variable lists
  (``list_var_input`` and ``list_var_inout``) are declared in
  ``src/supy/_var_metadata.py``, and legacy table-to-state column mappings in
  ``src/supy/var2siteselect.json``.

Inspecting Live Columns
-----------------------

To list every variable and flattened index present in a configured simulation:

.. code-block:: python

   from supy import SUEWSSimulation

   sim = SUEWSSimulation.from_sample_data()
   df_state = sim.state_init
   for var, ind_dim in df_state.columns.to_frame(index=False).groupby(
       "var", sort=False
   )["ind_dim"]:
       print(var, ind_dim.tolist())
