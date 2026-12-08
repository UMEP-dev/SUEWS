"""Inner half of the configuration-schema freezer (gh#2733).

Runs inside the Python environment of the release being frozen. It imports
only the standard library, that release's own ``supy`` and ``pydantic``, and
the tree's ``frozen_schema.py`` (loaded by path, for the closing rule and
the canonical byte form), and tolerates the module layout of every release
since 2025.10.15 (``supy.data_model.schema`` before the 2026.6 cycle,
``supy.data_model.configuration`` after it).

It writes the release's closed schema as canonical bytes to ``--schema``
and a small JSON record to ``--out``: the labels the release itself assigns
to ``schema_version``, the underscore-prefixed top-level keys it writes when
it saves its own sample (``--sample``, loaded and saved on each save path),
the export's opened defs, the versions the export was made with, and a hash
probe that shows which ``PYTHONHASHSEED`` the process ran under.

Usage (normally driven by ``freeze_configuration_schema.py``)::

    python -P -s freeze_configuration_schema_inner.py --runtime frozen_schema.py \\
        --sample SAMPLE.yml --schema SCHEMA.json --out RECORD.json
"""

from __future__ import annotations

import argparse
import importlib
import importlib.util
import json
import logging
from pathlib import Path
import sys
import warnings


def import_config_class():
    """Return ``SUEWSConfig`` from the package under freeze."""
    for name in ("supy.data_model.core", "supy.data_model"):
        try:
            module = importlib.import_module(name)
        except ImportError:
            continue
        cls = getattr(module, "SUEWSConfig", None)
        if cls is not None:
            return cls
    raise SystemExit("SUEWSConfig is not importable from supy.data_model")


def package_schema_version() -> str:
    """Return the package's own ``CURRENT_SCHEMA_VERSION``."""
    for name in (
        "supy.data_model.configuration.version",
        "supy.data_model.schema.version",
    ):
        try:
            module = importlib.import_module(name)
        except ImportError:
            continue
        version = getattr(module, "CURRENT_SCHEMA_VERSION", None)
        if version is not None:
            return str(version)
    raise SystemExit("CURRENT_SCHEMA_VERSION is not importable")


def written_labels(config_cls) -> list[str]:
    """The schema_version labels the package itself assigns.

    Its own ``CURRENT_SCHEMA_VERSION`` and the default of its
    ``schema_version`` field. A label already in a loaded file is kept and
    written back on save; such pass-through labels are not counted.
    """
    found = {package_schema_version()}
    field = getattr(config_cls, "model_fields", {}).get("schema_version")
    default = getattr(field, "default", None)
    if isinstance(default, str):
        found.add(default)
    return sorted(found)


SAVE_PATHS = ("from_yaml then to_yaml", "from_df_state then to_yaml")


def saved_documents(config_cls, sample: Path, workdir: Path) -> dict[str, dict]:
    """Load the release's own sample and save it on each save path."""
    import yaml

    loaded = config_cls.from_yaml(str(sample))
    builders = {
        SAVE_PATHS[0]: lambda: loaded,
        SAVE_PATHS[1]: lambda: config_cls.from_df_state(loaded.to_df_state()),
    }
    documents = {}
    for name, build in builders.items():
        target = workdir / "saved.yml"
        build().to_yaml(str(target))
        documents[name] = yaml.safe_load(target.read_text(encoding="utf-8"))
    return documents


def load_runtime(path: Path):
    spec = importlib.util.spec_from_file_location("_frozen_schema_runtime", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--runtime", type=Path, required=True)
    parser.add_argument("--sample", type=Path, required=True)
    parser.add_argument("--schema", type=Path, required=True)
    parser.add_argument("--out", type=Path, required=True)
    args = parser.parse_args(argv)
    logging.disable(logging.CRITICAL)
    runtime = load_runtime(args.runtime)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        config_cls = import_config_class()
        schema, opened = runtime.close_schema(config_cls.model_json_schema())
        saved = saved_documents(config_cls, args.sample.resolve(), Path.cwd())
    args.schema.write_bytes(runtime.canonical_bytes(schema))
    labels = written_labels(config_cls)
    for name, document in saved.items():
        if document.get("schema_version") not in labels:
            raise SystemExit(
                f"{name} wrote schema_version {document.get('schema_version')!r}, "
                f"not one of {labels}"
            )

    import pydantic
    import pydantic_core

    import supy

    record = {
        "label": package_schema_version(),
        "written_labels": labels,
        "underscore_keys_written": {
            name: sorted(k for k in document if str(k).startswith("_"))
            for name, document in saved.items()
        },
        "hash_probe": hash("frozen configuration schema"),
        "opened_before_closing": opened,
        "package_version": getattr(supy, "__version__", None),
        "supy_file": getattr(supy, "__file__", None),
        "python": ".".join(map(str, sys.version_info[:3])),
        "pydantic": pydantic.VERSION,
        "pydantic_core": pydantic_core.__version__,
    }
    args.out.write_text(json.dumps(record, sort_keys=True), encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())
