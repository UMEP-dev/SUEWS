:doc-source: hand-written

.. _installation:

Installation
============

Formal releases
---------------

SUEWS is distributed as a Python package and command-line tool via **SuPy** (SUEWS in Python) on `PyPI <https://pypi.org/project/supy/>`_.

.. code-block:: bash

   python3 -m pip install supy --upgrade

Or with `uv <https://docs.astral.sh/uv/>`_ (see the `uv installation guide <https://docs.astral.sh/uv/getting-started/installation/>`_ for setup):

.. code-block:: bash

   uv pip install supy --upgrade

Verify the installation:

.. code-block:: bash

   python3 -c "import supy; supy.show_version()"

.. note::

   Pre-2023 standalone Fortran binaries remain archived on the `SUEWS download page`_, but are no longer maintained. New work should use ``supy``.

.. _supported_platforms:

Supported platforms
-------------------

SuPy publishes wheels for Linux (x86_64), macOS (Apple Silicon and Intel) and Windows (x86_64).
Each release is tested on every platform, though not to the same depth:

- **Linux, macOS on Apple Silicon and Windows** run the full test suite, including Python API tests across all supported Python versions.
- **macOS on Intel** is built and published and runs its build-step tests, but its Python API tests do not run in nightly or release testing. SuPy emits a one-time session warning when a simulation first runs on Intel macOS. If you hit an issue on an Intel Mac, `report it on GitHub <https://github.com/UMEP-dev/SUEWS/issues/new/choose>`_ and note your platform.

On Apple Silicon Macs, check that your Python interpreter is native ``arm64`` rather than x86_64 under Rosetta:

.. code-block:: bash

   python3 -c "import platform; print(platform.machine())"

To silence the Intel macOS session warning:

.. code-block:: python

   import warnings

   warnings.filterwarnings("ignore", message="SuPy on macOS Intel")

Testing development versions
----------------------------

.. warning::

   Development pre-releases published to `TestPyPI <https://test.pypi.org/project/supy/>`_ are unstable and not recommended for production runs or publications.

Check the latest ``YYYY.M.D.devN`` version on `TestPyPI history <https://test.pypi.org/project/supy/#history>`_, then install into an isolated virtual environment:

.. code-block:: bash

   # With uv (recommended)
   uv venv .venv-dev
   source .venv-dev/bin/activate  # Windows: .venv-dev\Scripts\activate
   uv pip install --extra-index-url https://test.pypi.org/simple/ \
     --index-strategy unsafe-best-match \
     "supy==<version>"

If you cannot use ``uv`` (for example in managed Python environments), download only the ``supy`` wheel from TestPyPI so dependencies still come from PyPI:

.. code-block:: bash

   pip download --no-deps -i https://test.pypi.org/simple/ "supy==<version>"
   pip install --find-links=. "supy==<version>"

Other installation routes
-------------------------

- **QGIS / UMEP**: for QGIS and OSGeo4W setup instructions, follow the `UMEP documentation <https://umep-docs.readthedocs.io/>`_.
- **Building from source**: to compile SUEWS and SuPy locally for development, see the `Building SUEWS Locally guide <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/building-locally.md>`_.
- **AI coding assistants**: SUEWS ships a dedicated Agent Skills plugin (for Claude Code, Codex, and compatible tools) in `UMEP-dev/suews-agent <https://github.com/UMEP-dev/suews-agent>`_. Install ``supy`` separately as above; the plugin adds SUEWS workflow and diagnostic guidance.
