"""Load the packages that only some tools need and that users install on request."""


def _not_installed(tool: str, package: str, extra: str) -> ImportError:
    return ImportError(
        f"{tool} needs the package `{package}`. "
        f"Install it with: pip install 'supy[{extra}]'"
    )


def import_cdsapi():
    """Return the module `cdsapi`, or say how to install it."""
    try:
        import cdsapi
    except ImportError as exc:
        raise _not_installed("Downloading ERA5 data", "cdsapi", "era5") from exc
    return cdsapi


def import_lmfit():
    """Return the module `lmfit`, or say how to install it."""
    try:
        import lmfit
    except ImportError as exc:
        raise _not_installed(
            "Fitting parameters to observations", "lmfit", "calibration"
        ) from exc
    return lmfit
