//! Resolve the named daily state in the slot order of `HDD_ID.to_list()`.
//! The sample puts 13.5 in every position, masking changes in mapping order.

use super::{require_numeric, require_sized_numeric_sequence, require_value};
use crate::anthroemis::ANTHROEMIS_STATE_HDD_LEN;
use serde_yaml::{Mapping, Value};

const FIELDS: [&str; ANTHROEMIS_STATE_HDD_LEN] = [
    "hdd_accum",
    "cdd_accum",
    "temp_accum",
    "temp_5day_accum",
    "precip_accum",
    "days_since_rain_accum",
    "hdd_daily",
    "cdd_daily",
    "temp_daily_mean",
    "temp_5day_mean",
    "precip_daily_total",
    "days_since_rain",
];

fn check_keys(map: &Mapping, path: &str, allowed: &[&str]) -> Result<(), String> {
    for key in map.keys() {
        let name = key
            .as_str()
            .ok_or_else(|| format!("`{path}` requires field names as strings"))?;
        if !allowed.contains(&name) {
            return Err(format!("unknown field `{path}.{name}`"));
        }
    }
    Ok(())
}

pub(super) fn read(initial: &Value, at: &str) -> Result<Vec<f64>, String> {
    let path = format!("{at}.hdd_id");
    let value = require_value(initial, &["hdd_id"], at)?;
    // A value wrapper must not silently take precedence over named entries.
    if let Some(map) = initial.get("hdd_id").and_then(Value::as_mapping) {
        if map.contains_key("value") {
            check_keys(map, &path, &["value", "ref"])?;
        }
    }
    let Some(named) = value.as_mapping() else {
        return require_sized_numeric_sequence(initial, &[&["hdd_id"]], at, FIELDS.len());
    };
    check_keys(named, &path, &FIELDS)?;
    FIELDS
        .iter()
        .map(|&name| {
            // As with list elements, individual entries must be plain numbers.
            if named.get(name).is_some_and(Value::is_mapping) {
                return Err(format!("`{path}.{name}` is a mapping; it must be a number"));
            }
            require_numeric(value, &[name], &path)
        })
        .collect()
}

// contract: C-STRICT, C-BIND
#[cfg(test)]
mod tests {
    use super::*;

    const AT: &str = "sites[gridiv=7].initial_states";
    const REVERSED: &str = "
        days_since_rain: 12
        precip_daily_total: 11
        temp_5day_mean: 10
        temp_daily_mean: 9
        cdd_daily: 8
        hdd_daily: 7
        days_since_rain_accum: 6
        precip_accum: 5
        temp_5day_accum: 4
        temp_accum: 3
        cdd_accum: 2
        hdd_accum: 1";

    fn read_yaml(yaml: &str) -> Result<Vec<f64>, String> {
        read(&serde_yaml::from_str(yaml).unwrap(), AT)
    }

    #[test]
    fn names_bind_all_twelve_slots_and_lists_remain_positional() {
        let expected: Vec<f64> = (1..=12).map(f64::from).collect();
        for yaml in [
            format!("hdd_id:{REVERSED}"),
            format!("hdd_id:\n  value:{REVERSED}"),
            format!("hdd_id: {expected:?}"),
            format!("hdd_id: {{value: {expected:?}, ref: {{desc: example}}}}"),
        ] {
            assert_eq!(read_yaml(&yaml).unwrap(), expected, "{yaml}");
        }
    }

    #[test]
    fn named_entries_are_required_finite_numbers() {
        for bad in ["null", ".nan", ".inf", "true", "'7'", "{value: 7}", "[7]"] {
            let input = REVERSED.replace("hdd_daily: 7", &format!("hdd_daily: {bad}"));
            let err = read_yaml(&format!("hdd_id:{input}")).unwrap_err();
            assert!(err.contains(&format!("{AT}.hdd_id.hdd_daily")), "{err}");
        }
    }

    #[test]
    fn an_extra_or_misspelt_field_cannot_stand_in_for_another_slot() {
        let typo = REVERSED.replace("hdd_daily", "hdd_daliy");
        for input in [typo, format!("{REVERSED}\n        hdd_daliy: 13")] {
            let err = read_yaml(&format!("hdd_id:{input}")).unwrap_err();
            assert!(err.contains(&format!("{AT}.hdd_id.hdd_daliy")), "{err}");
        }
        let mixed = format!("hdd_id:{REVERSED}\n        value: [0,0,0,0,0,0,0,0,0,0,0,0]");
        let err = read_yaml(&mixed).unwrap_err();
        assert!(err.contains(&format!("{AT}.hdd_id.")), "{err}");
    }
}
