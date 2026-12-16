"""Output column names that an output contract renamed or removed.

A request for one of these names on output that no longer carries it is
answered with the name to use instead. Output written under an earlier
contract keeps its original column names, so a lookup that finds the old
name in the data still succeeds; the hint is only given when the name is
absent.

The entries are not part of the output contract catalogue and do not change
any digest. ``test_output_former_names.py`` checks each entry against the
published contract bundles: the old name was present in the contract before
``contract``, is absent from the current registry, and its replacement is
present in the same group.
"""

from dataclasses import dataclass
from typing import Literal

__all__ = ["FORMER_OUTPUT_NAMES", "FormerOutputName", "former_name_hint"]


@dataclass(frozen=True)
class FormerOutputName:
    """An output column name retired by an output contract.

    Attributes
    ----------
    group : str
        Output group that carried the column.
    name : str
        Retired column name.
    replacement : str
        Column in the same group to request instead.
    contract : str
        Output contract version that retired ``name``.
    change : {"renamed", "removed"}
        ``renamed``: the column kept its position under ``replacement``.
        ``removed``: the column was dropped; ``replacement`` holds the same
        values.
    """

    group: str
    name: str
    replacement: str
    contract: str
    change: Literal["renamed", "removed"]


FORMER_OUTPUT_NAMES: tuple[FormerOutputName, ...] = (
    # gh#2816: DailyState columns renamed after what they hold.
    FormerOutputName("DailyState", "HDD3_Tmean", "Tmean", "5.0.0", "renamed"),
    FormerOutputName("DailyState", "HDD4_T5d", "Tmean_5d", "5.0.0", "renamed"),
    FormerOutputName("DailyState", "P_day", "Rain_daily", "5.0.0", "renamed"),
    FormerOutputName("DailyState", "DaysSR", "DaysSinceRain", "5.0.0", "renamed"),
    # gh#2818: numbered daily water-use copies of WU_<veg>_total/_auto/_manual.
    FormerOutputName("DailyState", "WU_EveTr1", "WU_EveTr_total", "6.0.0", "removed"),
    FormerOutputName("DailyState", "WU_EveTr2", "WU_EveTr_auto", "6.0.0", "removed"),
    FormerOutputName("DailyState", "WU_EveTr3", "WU_EveTr_manual", "6.0.0", "removed"),
    FormerOutputName("DailyState", "WU_DecTr1", "WU_DecTr_total", "6.0.0", "removed"),
    FormerOutputName("DailyState", "WU_DecTr2", "WU_DecTr_auto", "6.0.0", "removed"),
    FormerOutputName("DailyState", "WU_DecTr3", "WU_DecTr_manual", "6.0.0", "removed"),
    FormerOutputName("DailyState", "WU_Grass1", "WU_Grass_total", "6.0.0", "removed"),
    FormerOutputName("DailyState", "WU_Grass2", "WU_Grass_auto", "6.0.0", "removed"),
    FormerOutputName("DailyState", "WU_Grass3", "WU_Grass_manual", "6.0.0", "removed"),
    # gh#2819: the stability seed always equals QH at output.
    FormerOutputName("SUEWS", "QHinit", "QH", "7.0.0", "removed"),
)


def former_name_hint(name: str, group: str | None = None) -> str | None:
    """Return guidance for a retired output column name, or ``None``.

    Parameters
    ----------
    name : str
        Requested variable name; matched case-insensitively.
    group : str, optional
        Requested group; when given, only entries in that group (matched
        case-insensitively) are considered.

    Returns
    -------
    str or None
        A sentence naming the column to request instead, or ``None`` when
        ``name`` is not a retired name.
    """
    name_lower = name.lower()
    group_lower = group.lower() if group is not None else None
    hints = []
    for entry in FORMER_OUTPUT_NAMES:
        if entry.name.lower() != name_lower:
            continue
        if group_lower is not None and entry.group.lower() != group_lower:
            continue
        if entry.change == "renamed":
            hints.append(
                f"'{entry.name}' in group '{entry.group}' was renamed to "
                f"'{entry.replacement}' in output contract {entry.contract}; "
                f"request '{entry.replacement}' instead."
            )
        else:
            hints.append(
                f"'{entry.name}' in group '{entry.group}' was removed in output "
                f"contract {entry.contract}; request '{entry.replacement}', "
                "which holds the same values."
            )
    return " ".join(hints) or None
