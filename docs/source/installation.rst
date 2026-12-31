:doc-source: hand-written

.. _installation:

Installation
============

Formal releases
---------------

SUEWS is distributed as a Python package and command-line tool via **SuPy** on `PyPI <https://pypi.org/project/supy/>`_.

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

.. _optional_packages:

Optional packages
-----------------

A few functions need a package that ``pip install supy`` does not install.
Name the extra in square brackets to install it as well:

.. code-block:: bash

   # Download ERA5 forcing data
   python3 -m pip install "supy[era5]"

   # Fit surface conductance or roughness to observations
   python3 -m pip install "supy[calibration]"

   # Write a typical year as an EPW weather file
   python3 -m pip install "supy[tmy]"

- ``era5`` is for :func:`~supy.util.gen_forcing_era5`.
- ``calibration`` is for :func:`~supy.util.calib_g` (surface conductance), :func:`~supy.util.cal_z0zd` (roughness length and displacement height) and the related functions ``fit_g_*`` and ``deriv_g_*_noah``.
- ``tmy`` is for :func:`~supy.util.gen_epw`.

Model runs work without them.
A function whose package is missing stops and says what to install.

.. _supported_platforms:

Supported platforms
-------------------

SuPy publishes wheels for Linux (x86_64), macOS on Apple Silicon (arm64) and Windows (x86_64).
Each release is tested on these three platforms and with every supported Python version.

On Apple Silicon Macs, check that your Python interpreter is native ``arm64`` rather than x86_64 under Rosetta:

.. code-block:: bash

   python3 -c "import platform; print(platform.machine())"

If it prints ``x86_64``, install an ``arm64`` Python; otherwise ``pip`` treats the machine as an Intel Mac.

.. _intel_macs:

Intel Macs
~~~~~~~~~~

Version 2026.6.5 is the last one with a wheel for Intel Macs.
On such a Mac, ``pip install supy`` installs that version, or 2025.11.20 on macOS 13 and 14.
To use a newer version, build SuPy from source.

`conda-forge <https://conda-forge.org/>`_ has ready-made compilers for Intel Macs.
Install Apple's command line tools (``xcode-select --install``) and `Miniforge <https://conda-forge.org/download/>`_; answer ``yes`` when its installer offers to initialise conda.
When both have finished, open a new terminal and run:

.. code-block:: bash

   conda create -y -n suews -c conda-forge python=3.12 gfortran rust git
   conda activate suews
   python -m pip install "git+https://github.com/UMEP-dev/SUEWS.git@<version>"

Replace ``<version>`` with the newest `release <https://github.com/UMEP-dev/SUEWS/releases>`_.
If that is still 2026.6.5, use ``master``, the development version.
The three commands take 10 to 20 minutes.

Avoid ``brew install gfortran`` on an Intel Mac: Homebrew has no ready-made package any more and compiles it for several hours.

SUEWS is no longer tested on Intel Macs.
If something goes wrong there, `report it on GitHub <https://github.com/UMEP-dev/SUEWS/issues/new/choose>`__ and name your platform.

SuPy shows a warning when the first simulation of a session runs on Intel macOS. To silence it:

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
