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
    change : {"renamed", "removed", "replaced"}
        ``renamed``: the column kept its position under ``replacement`` with
        the same quantity and units.
        ``removed``: the column was dropped; ``replacement`` holds the same
        values.
        ``replaced``: the column was replaced in place by ``replacement`` with
        a different quantity, unit, or aggregation; ``note`` explains the
        change.
    note : str, optional
        Additional semantic-change guidance appended to the hint; required
        when ``change == "replaced"``.
    """

    group: str
    name: str
    replacement: str
    contract: str
    change: Literal["renamed", "removed", "replaced"]
    note: str | None = None

    def __post_init__(self) -> None:
        if self.change == "replaced" and not (self.note and self.note.strip()):
            raise ValueError(
                f"FormerOutputName({self.group!r}, {self.name!r}): "
                "change='replaced' requires a non-empty semantic-change note"
            )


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
    # gh#2814: daily mean departures replaced in place by degree-day amounts in K d.
    # Update contract version when 8.0.0-dev.1 advances or freezes to 8.0.0.
    FormerOutputName(
        "DailyState",
        "HDD1_h",
        "HDD_daily",
        "8.0.0-dev.1",
        "replaced",
        "The former column held a daily mean heating departure in K "
        "(declared as a degC difference) with LAST aggregation and recorded "
        "inactive terms as zero; the replacement holds a heating degree-day "
        "amount in K d, sums across days, and emits inactive terms as missing. "
        "Historical values require verified covered duration and original "
        "emissions configuration before conversion.",
    ),
    FormerOutputName(
        "DailyState",
        "HDD2_c",
        "CDD_daily",
        "8.0.0-dev.1",
        "replaced",
        "The former column held a daily mean cooling departure in K "
        "(declared as a degC difference) with LAST aggregation and recorded "
        "inactive terms as zero; the replacement holds a cooling degree-day "
        "amount in K d, sums across days, and emits inactive terms as missing. "
        "Historical values require verified covered duration and original "
        "emissions configuration before conversion.",
    ),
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
        elif entry.change == "replaced":
            message = (
                f"'{entry.name}' in group '{entry.group}' was replaced by "
                f"'{entry.replacement}' in output contract {entry.contract}; "
                f"request '{entry.replacement}' for new output."
            )
            if entry.note:
                message = f"{message} {entry.note}"
            hints.append(message)
        else:
            hints.append(
                f"'{entry.name}' in group '{entry.group}' was removed in output "
                f"contract {entry.contract}; request '{entry.replacement}', "
                "which holds the same values."
            )
    return " ".join(hints) or None
