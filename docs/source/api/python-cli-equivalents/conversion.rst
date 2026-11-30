:doc-source: hand-written

Configuration Conversion
------------------------

Converting between SUEWS input formats programmatically.

CLI Command
~~~~~~~~~~~

.. code-block:: bash

    suews convert -i input_dir/RunControl.nml -o config.yml
    suews convert -i df_state.csv -o config.yml

``suews convert`` detects the input type from the file name (``RunControl.nml``
or another ``.nml`` file for legacy tables, ``.csv``/``.pkl`` for a saved
``df_state``, ``.yml``/``.yaml`` for an older YAML configuration). For a table
input it also detects the table release, unless you pass one with ``-f``. For
the full option list, run ``suews convert --help`` or see the generated
:ref:`api_command_line` reference.

Python Equivalent
~~~~~~~~~~~~~~~~~

:func:`~supy.util.converter.convert_to_yaml` performs the conversion. Unlike
the command, it does not detect the table release for you: ``from_ver=None``
reads the tables as they are, without first converting them between table
releases. Detect the release with
:func:`~supy.util.converter.detect_table_version` and pass it, as
``suews convert`` does:

.. code-block:: python

    from pathlib import Path

    from supy.util.converter import convert_to_yaml, detect_table_version

    # Convert table-based SUEWS input to YAML
    nml_path = Path("input_dir/RunControl.nml")
    convert_to_yaml(
        input_file=str(nml_path),
        output_file="config.yml",
        from_ver=detect_table_version(nml_path.parent),
        validate_profiles=True,
    )

    # Convert a saved df_state file to YAML (from_ver is ignored for df_state)
    convert_to_yaml(
        input_file="df_state.csv",
        output_file="config_from_state.yml",
    )

Both calls return ``None`` and raise an exception if the conversion fails.

Advanced Usage with Debugging
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

:func:`~supy.util.converter.detect_input_type` returns ``"nml"``,
``"df_state"`` or ``"yaml"``. When tables from an older release are converted
through several release steps (for example ``from_ver="2016a"``),
``debug_dir`` keeps the intermediate tables of each step (``step_2016a_to_2017a``
and so on) for inspection; tables already at the current release need no
steps, so nothing is written there:

.. code-block:: python

    from pathlib import Path

    from supy.util.converter import (
        convert_to_yaml,
        detect_input_type,
        detect_table_version,
    )

    input_path = Path("input_dir/RunControl.nml")

    # Detect input type and table release
    input_type = detect_input_type(input_path)
    print(f"Input type: {input_type}")

    if input_type == "nml":
        version = detect_table_version(input_path.parent)
        print(f"Detected table version: {version}")

        # Keep the intermediate tables of the release conversion
        convert_to_yaml(
            input_file=str(input_path),
            output_file="config.yml",
            from_ver=version,
            debug_dir="./debug_conversion",
            validate_profiles=False,  # Skip profile validation if needed
        )
