"""Typed restart checkpoint support for SUEWS simulations."""

from __future__ import annotations

from dataclasses import dataclass, field
from datetime import datetime, timezone
import json
import os
from pathlib import Path
from typing import Any, Mapping

import pandas as pd

try:
    from ._version_scm import __version__
except ModuleNotFoundError:
    __version__ = "0+unknown"

CURRENT_CHECKPOINT_SCHEMA_VERSION = 5
LEGACY_ANOHM_CHECKPOINT_SCHEMA_VERSION = 4
LEGACY_PRE_CLOCK_CHECKPOINT_SCHEMA_VERSION = 3
LEGACY_DAILYSTATE_CHECKPOINT_SCHEMA_VERSION = 2
LEGACY_CHECKPOINT_SCHEMA_VERSION = 1
CURRENT_STEBBS_STATE_SCHEMA_VERSION = 3
# hydro_state schema 2 (gh#243) stores the daily irrigation budgets as three
# per-surface arrays instead of the nine-slot ``wuday_id``.
CURRENT_HYDRO_STATE_SCHEMA_VERSION = 2


def _utc_now_iso() -> str:
    return datetime.now(timezone.utc).isoformat().replace("+00:00", "Z")


def _normalise_timestamp(value: Any | None) -> str | None:
    if value is None:
        return None
    if isinstance(value, pd.Timestamp):
        return value.isoformat()
    if isinstance(value, datetime):
        return value.isoformat()
    return str(value)


def _state_to_json(value: Any) -> str:
    if isinstance(value, str):
        json.loads(value)
        return value
    return json.dumps(value, separators=(",", ":"), sort_keys=True)


def _state_to_object(value: str) -> Any:
    return json.loads(value)


def _format_duplicate_grid_key_error(
    grid_id: int,
    first_key: Any,
    second_key: Any,
) -> str:
    """Format an actionable error for two distinct keys sharing a grid ID."""
    first_text = ascii(first_key)
    second_text = ascii(second_key)
    if first_text == second_text:
        first_text = f"{type(first_key).__name__}({first_text})"
        second_text = f"{type(second_key).__name__}({second_text})"
    return (
        f"Duplicate checkpoint grid ID after normalisation: {grid_id} "
        f"(keys {first_text} and {second_text})"
    )


def _normalise_grid_states(grid_states: Mapping[Any, Any]) -> dict[int, str]:
    if not grid_states:
        raise ValueError("SUEWSCheckpoint requires at least one grid state.")

    normalised: dict[int, str] = {}
    seen_keys: dict[int, Any] = {}
    for grid_id, state in grid_states.items():
        public_id = int(grid_id)
        if public_id in normalised:
            raise ValueError(
                _format_duplicate_grid_key_error(
                    public_id,
                    seen_keys[public_id],
                    grid_id,
                )
            )
        seen_keys[public_id] = grid_id
        normalised[public_id] = _state_to_json(state)
    return normalised


def _unique_checkpoint_object(pairs: list[tuple[str, Any]]) -> dict[str, Any]:
    """Reject duplicate JSON members before a dictionary can discard them."""
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError(f"Duplicate checkpoint JSON key: {key!r}")
        result[key] = value
    return result


def _infer_state_schema_version(grid_states: Mapping[int, str]) -> int | None:
    versions: set[int] = set()
    for state_json in grid_states.values():
        payload = _state_to_object(state_json)
        if not isinstance(payload, dict):
            continue
        state_payload = payload.get("state", payload)
        if (
            isinstance(state_payload, dict)
            and state_payload.get("schema_version") is not None
        ):
            versions.add(int(state_payload["schema_version"]))

    if len(versions) > 1:
        raise ValueError(
            "SUEWSCheckpoint grid states contain multiple state schema versions: "
            f"{sorted(versions)}"
        )
    return next(iter(versions), None)


def _infer_checkpoint_schema_version(grid_states: Mapping[int, str]) -> int | None:
    versions: set[int] = set()
    for state_json in grid_states.values():
        payload = _state_to_object(state_json)
        if not isinstance(payload, dict):
            continue
        if payload.get("checkpoint_schema_version") is not None:
            versions.add(int(payload["checkpoint_schema_version"]))
        elif "schema_version" in payload and "members" in payload:
            versions.add(LEGACY_CHECKPOINT_SCHEMA_VERSION)

    if len(versions) > 1:
        raise ValueError(
            "SUEWSCheckpoint grid states contain multiple checkpoint schema "
            f"versions: {sorted(versions)}"
        )
    return next(iter(versions), None)


@dataclass(frozen=True)
class SUEWSCheckpoint:
    """Typed restart artifact carrying Rust state and timer JSON by grid ID."""

    grid_states: dict[int, str]
    supy_version: str = __version__
    state_schema_version: int | None = None
    created_at: str = field(default_factory=_utc_now_iso)
    last_timestamp: str | None = None
    checkpoint_schema_version: int | None = None

    def __post_init__(self) -> None:
        normalised_states = _normalise_grid_states(self.grid_states)
        object.__setattr__(self, "grid_states", normalised_states)
        object.__setattr__(self, "supy_version", self.supy_version or __version__)
        object.__setattr__(self, "created_at", self.created_at or _utc_now_iso())

        inferred_checkpoint_version = _infer_checkpoint_schema_version(
            normalised_states
        )
        if self.checkpoint_schema_version is None:
            object.__setattr__(
                self,
                "checkpoint_schema_version",
                inferred_checkpoint_version,
            )
        else:
            checkpoint_schema_version = int(self.checkpoint_schema_version)
            if (
                inferred_checkpoint_version is not None
                and checkpoint_schema_version != inferred_checkpoint_version
            ):
                raise ValueError(
                    "SUEWSCheckpoint checkpoint_schema_version does not match "
                    f"grid state version {inferred_checkpoint_version}."
                )
            object.__setattr__(
                self,
                "checkpoint_schema_version",
                checkpoint_schema_version,
            )

        if self.state_schema_version is None:
            object.__setattr__(
                self,
                "state_schema_version",
                _infer_state_schema_version(normalised_states),
            )
        else:
            object.__setattr__(
                self, "state_schema_version", int(self.state_schema_version)
            )

        object.__setattr__(
            self, "last_timestamp", _normalise_timestamp(self.last_timestamp)
        )

    @classmethod
    def from_grid_states(
        cls,
        grid_states: Mapping[Any, Any],
        *,
        supy_version: str | None = None,
        checkpoint_schema_version: int | None = None,
        state_schema_version: int | None = None,
        created_at: str | None = None,
        last_timestamp: Any | None = None,
    ) -> "SUEWSCheckpoint":
        """Build a checkpoint from Rust ``state_json`` values keyed by grid ID."""
        return cls(
            grid_states=dict(grid_states),
            supy_version=supy_version or __version__,
            checkpoint_schema_version=checkpoint_schema_version,
            state_schema_version=state_schema_version,
            created_at=created_at or _utc_now_iso(),
            last_timestamp=_normalise_timestamp(last_timestamp),
        )

    @classmethod
    def from_dict(cls, payload: Mapping[str, Any]) -> "SUEWSCheckpoint":
        """Load a checkpoint from a decoded JSON mapping."""
        if "grid_states" not in payload:
            raise ValueError("Checkpoint JSON must contain a 'grid_states' object.")
        return cls(
            grid_states=dict(payload["grid_states"]),
            supy_version=str(payload.get("supy_version") or __version__),
            checkpoint_schema_version=payload.get("checkpoint_schema_version"),
            state_schema_version=payload.get("state_schema_version"),
            created_at=str(payload.get("created_at") or _utc_now_iso()),
            last_timestamp=payload.get("last_timestamp"),
        )

    @classmethod
    def from_file(cls, path: str | Path) -> "SUEWSCheckpoint":
        """Read a checkpoint JSON file."""
        path = Path(path).expanduser().resolve()
        with path.open("r", encoding="utf-8") as checkpoint_file:
            payload = json.load(
                checkpoint_file, object_pairs_hook=_unique_checkpoint_object
            )
        return cls.from_dict(payload)

    def to_dict(self) -> dict[str, Any]:
        """Return a JSON-serialisable checkpoint payload."""
        return {
            "supy_version": self.supy_version,
            "checkpoint_schema_version": self.checkpoint_schema_version,
            "state_schema_version": self.state_schema_version,
            "created_at": self.created_at,
            "last_timestamp": self.last_timestamp,
            "grid_states": {
                str(grid_id): _state_to_object(state_json)
                for grid_id, state_json in sorted(self.grid_states.items())
            },
        }

    def to_file(self, path: str | Path) -> Path:
        """Write the checkpoint JSON file and return its path.

        The file is written beside *path* and renamed over it, so an
        interrupted write leaves any previous checkpoint at *path* intact.
        """
        path = Path(path).expanduser().resolve()
        path.parent.mkdir(parents=True, exist_ok=True)
        path_tmp = path.with_name(path.name + ".tmp")
        with path_tmp.open("w", encoding="utf-8") as checkpoint_file:
            json.dump(self.to_dict(), checkpoint_file, indent=2)
            checkpoint_file.write("\n")
        os.replace(path_tmp, path)
        return path

    def validate_for_continuation(self) -> None:
        """Raise an actionable error when restart metadata or state schema is incompatible."""
        if self.checkpoint_schema_version == LEGACY_CHECKPOINT_SCHEMA_VERSION:
            raise ValueError(
                "Checkpoint schema version 1 has no elapsed timer metadata. "
                "Rerun the preceding segment with checkpoint schema version "
                f"{CURRENT_CHECKPOINT_SCHEMA_VERSION} before continuing."
            )
        if (
            self.checkpoint_schema_version
            == LEGACY_DAILYSTATE_CHECKPOINT_SCHEMA_VERSION
        ):
            raise ValueError(
                "Checkpoint schema version 2 used the legacy [D 00:00, D 23:55] "
                "DailyState accumulation window and cannot resume cleanly across "
                "the right-closed (D 00:00, D+1 00:00] boundary. Rerun the "
                "preceding segment with checkpoint schema version "
                f"{CURRENT_CHECKPOINT_SCHEMA_VERSION} before continuing."
            )
        if (
            self.checkpoint_schema_version
            == LEGACY_PRE_CLOCK_CHECKPOINT_SCHEMA_VERSION
        ):
            raise ValueError(
                "Checkpoint schema version 3 carries timer fields that DyOHM no "
                "longer uses; version "
                f"{CURRENT_CHECKPOINT_SCHEMA_VERSION} derives day boundaries from "
                "the elapsed timer (gh#2333). Rerun the preceding segment with "
                f"checkpoint schema version {CURRENT_CHECKPOINT_SCHEMA_VERSION} "
                "before continuing."
            )
        if self.checkpoint_schema_version == LEGACY_ANOHM_CHECKPOINT_SCHEMA_VERSION:
            raise ValueError(
                "Checkpoint schema version 4 carries the AnOHM state buffers, "
                "which were removed when AnOHM (storage-heat method 3) was "
                "retired (gh#2907). Rerun the preceding segment with checkpoint "
                f"schema version {CURRENT_CHECKPOINT_SCHEMA_VERSION} before "
                "continuing."
            )
        if self.checkpoint_schema_version != CURRENT_CHECKPOINT_SCHEMA_VERSION:
            raise ValueError(
                "Unsupported checkpoint schema version "
                f"{self.checkpoint_schema_version!r}; expected "
                f"{CURRENT_CHECKPOINT_SCHEMA_VERSION}."
            )

        for grid_id, state_json in sorted(self.grid_states.items()):
            payload = _state_to_object(state_json)
            if not isinstance(payload, dict):
                continue
            state_payload = payload.get("state")
            if not isinstance(state_payload, dict):
                continue
            members = state_payload.get("members")
            if not isinstance(members, dict):
                continue
            hydro_payload = members.get("hydro_state")
            if isinstance(hydro_payload, dict):
                found_hydro = hydro_payload.get("schema_version")
                if found_hydro != CURRENT_HYDRO_STATE_SCHEMA_VERSION:
                    raise ValueError(
                        f"Checkpoint grid {grid_id} uses hydro_state schema version "
                        f"{found_hydro!r}, expected "
                        f"{CURRENT_HYDRO_STATE_SCHEMA_VERSION}. Older checkpoints "
                        "store the daily irrigation budget in the nine-slot "
                        "wuday_id layout replaced in gh#243; rerun the preceding "
                        "segment to generate a compatible checkpoint."
                    )
            stebbs_payload = members.get("stebbs_state")
            if not isinstance(stebbs_payload, dict):
                continue
            found_version = stebbs_payload.get("schema_version")
            if found_version != CURRENT_STEBBS_STATE_SCHEMA_VERSION:
                raise ValueError(
                    f"Checkpoint grid {grid_id} uses stebbs_state schema version "
                    f"{found_version!r}, expected "
                    f"{CURRENT_STEBBS_STATE_SCHEMA_VERSION}. Older checkpoints omit "
                    "STEBBS buildings(:) state and cannot resume cleanly; rerun the "
                    "preceding segment to generate a compatible checkpoint."
                )
            if "dims" not in stebbs_payload:
                raise ValueError(
                    f"Checkpoint grid {grid_id} stebbs_state payload is missing "
                    "required 'dims' metadata for STEBBS buildings(:); regenerate "
                    "the checkpoint with the current version."
                )


def validate_checkpoint_continuity(
    checkpoint: SUEWSCheckpoint,
    first_timestamp: Any,
    tstep: int,
    *,
    check_continuity: bool = True,
) -> None:
    """Require continuation forcing to start one timestep after *checkpoint*.

    Forcing timestamps mark the end of each interval, so the first selected
    forcing row of a continuation must sit exactly one model timestep after
    ``checkpoint.last_timestamp``. Overlaps, gaps, timezone-awareness
    mismatches, and missing ``last_timestamp`` metadata raise ``ValueError``.
    Shared by :meth:`SUEWSSimulation._validate_continuation_forcing` and
    file-based runtime readiness checks so both enforce the exact same rule.
    """
    if not check_continuity:
        return

    if checkpoint.last_timestamp is None:
        raise ValueError(
            "Checkpoint has no last_timestamp metadata, so the continuation "
            "forcing cannot be checked for continuity. Use a checkpoint "
            "produced by SUEWSSimulation.run() or save(), or pass "
            "check_continuity=False to from_checkpoint()/continue_from() "
            "to skip the check."
        )

    last = pd.Timestamp(checkpoint.last_timestamp)
    first = pd.Timestamp(first_timestamp)
    if (last.tzinfo is None) != (first.tzinfo is None):
        raise ValueError(
            f"Checkpoint last_timestamp {last} and continuation forcing "
            f"start {first} differ in timezone awareness; supply forcing "
            "on the same clock as the checkpointed run."
        )

    expected = last + pd.Timedelta(seconds=int(tstep))
    if first == expected:
        return
    remedy = (
        f"Expected the first forcing timestamp to be {expected} "
        f"(checkpoint last_timestamp {last} + tstep {int(tstep)} s)."
    )
    if first <= last:
        raise ValueError(
            f"Continuation forcing starts at {first}, which overlaps the "
            f"checkpointed period ending at {last}. {remedy} Call reset() "
            "to run from the initial state again, or pass "
            "check_continuity=False to from_checkpoint()/continue_from() "
            "to deliberately re-run a period from the checkpointed state."
        )
    raise ValueError(
        f"Continuation forcing starts at {first}, leaving a gap after the "
        f"checkpointed period ending at {last}. {remedy} Supply forcing "
        f"that starts at {expected}, or pass check_continuity=False to "
        "from_checkpoint()/continue_from() to skip the check."
    )
