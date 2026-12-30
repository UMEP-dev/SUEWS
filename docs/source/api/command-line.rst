:doc-source: hand-written

.. _api_command_line:

Command-Line Tools
==================

SUEWS (Surface Urban Energy and Water Balance Scheme) provides command-line tools for common operations without requiring Python scripting.

All tools are subcommands of a single ``suews`` command. Run ``suews --help`` for the list, and ``suews <subcommand> --help`` for the options of each one. Most subcommands (all except ``run`` and ``suews schema`` subcommands ``info``/``migrate``/``version``; ``suews schema export`` writes raw JSON Schema rather than the envelope, and for ``knowledge`` and ``contracts`` the flag lives on their subcommands) accept ``--format json``, which writes the standard SUEWS JSON envelope to stdout (see `JSON output integration <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/json-output-integration.rst>`_ in ``dev-ref/``).

.. note::

   The hyphenated commands ``suews-run``, ``suews-convert``, ``suews-validate``, ``suews-schema`` and ``suews-inspect`` are deprecated aliases of ``suews run``, ``suews convert``, ``suews validate``, ``suews schema`` and ``suews inspect``. They still work but print a ``DEPRECATED:`` notice to stderr and will be removed in a future release.

CLI Reference
-------------

The command, argument, option and default listings below are generated directly from the ``suews`` Click definitions using ``sphinx_click.ext``.

.. click:: supy.cmd.suews_cli:cli
   :prog: suews
   :nested: full

YAML Validation and Output Directory for ``suews run``
------------------------------------------------------

``suews run`` does not hand your YAML file to the physics engine as written. It first loads it through the SUEWS data model, the same path as :class:`~supy.SUEWSSimulation`: the configuration is validated, a parameter you leave out takes its documented data-model default if it has one, and the result is passed to the engine as a complete, resolved configuration. If the run needs a value that you leave out and that has no default, the command stops. Errors in the YAML are therefore reported by the data model, naming the field concerned, before any simulation starts.

Set ``model.control.output.dir`` in source YAML to choose where ``suews run`` writes results. The command uses the legacy ``model.control.output_file.path`` only when the ``model.control.output`` block is absent. If the selected directory is missing, null or an empty string, the command writes to the directory where you invoked it. A non-empty relative path starts from the source YAML file's directory. Use ``.`` to write beside the source file.

.. note::

   SuPy also bundles the internal Rust runtime binary ``suews-engine`` (not installed on ``PATH``) for developer and test workflows. For its resolved-input caller contract, see `src/suews_bridge/README.md <https://github.com/UMEP-dev/SUEWS/blob/master/src/suews_bridge/README.md>`_.

.. _api_knowledge_pack:

Related Documentation
---------------------

- :doc:`simulation` - Object-oriented Python interface (:class:`~supy.SUEWSSimulation`)
- :doc:`/workflow` - Complete workflow guide
- :ref:`input_converter` - Configuration converter CLI guide (see :ref:`api_converter` for the Python API)
- :doc:`/inputs/yaml/validation` - Configuration validation workflow and options
- :ref:`validation_rulebook` - Every rule applied by ``suews validate``
- `Schema management CLI guide <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/schema/schema_cli.rst>`_ - Schema CLI reference in ``dev-ref/``
- `Data interface versioning <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/schema/data_interface_versioning.rst>`_ - Versioned forcing and output data contracts in ``dev-ref/``
- `Knowledge Pack specification <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/knowledge-pack.md>`_ - Source-evidence knowledge pack format and build policy for local agents (queryable via ``suews knowledge --help``)
- :doc:`/inputs/yaml/index` - YAML configuration reference
