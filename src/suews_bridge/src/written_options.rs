//! Refusal of numeric physics option codes (gh#2914).
//!
//! A configuration names its physics options. The Python loader refuses a
//! numeric code and says which name to write; this module does the same for a
//! file given to `suews-engine` directly. The table of names is generated from
//! `supy.data_model.core.physics_written` by
//! `scripts/suews/gen_written_options.py`; do not edit the JSON by hand.

use crate::field_renames::physics_field_key_spellings;
use serde::Deserialize;
use serde_yaml::{Mapping, Value};
use std::collections::BTreeMap;
use std::sync::OnceLock;

#[derive(Deserialize)]
struct OptionTable {
    /// Keys under `storage_heat.ohm` that hold the include-QF choice.
    include_qf_keys: Vec<String>,
    /// Options of `model.physics`, in the order the Python loader reports them.
    physics: Vec<PhysicsOption>,
    /// Options of `model.physics.stebbs`.
    stebbs: Vec<PhysicsOption>,
}

#[derive(Deserialize)]
struct PhysicsOption {
    field: String,
    /// The keys a current file may use for this option.
    keys: Vec<String>,
    /// Code to written form, as one line of YAML.
    forms: BTreeMap<i64, String>,
    /// Family tags whose wrapped `{value: N}` is read, with their codes.
    families: BTreeMap<String, Vec<i64>>,
    /// Booleans that are not codes for this option.
    booleans: Vec<bool>,
}

fn table() -> &'static OptionTable {
    static TABLE: OnceLock<OptionTable> = OnceLock::new();
    TABLE.get_or_init(|| {
        serde_json::from_str(include_str!("written_options.json"))
            .expect("the embedded option table is valid")
    })
}

struct NumericCode {
    path: String,
    key: String,
    shown: String,
    form: String,
}

/// The integer a number or boolean stands for, with the text that shows it.
fn as_code(value: &Value) -> Option<(i64, String)> {
    match value {
        Value::Bool(flag) => Some((i64::from(*flag), flag.to_string())),
        Value::Number(number) => {
            let code = number.as_i64().or_else(|| {
                number
                    .as_f64()
                    .filter(|x| x.fract() == 0.0 && x.abs() < 1e9)
                    .map(|x| x as i64)
            })?;
            Some((code, number.to_string()))
        }
        _ => None,
    }
}

fn find_in_option(
    path: &str,
    key: &str,
    entry: &Value,
    option: &PhysicsOption,
    found: &mut Vec<NumericCode>,
) {
    let family = option.families.iter().find_map(|(tag, codes)| {
        let inner = entry.get(tag.as_str())?;
        inner.get("value").map(|value| (tag, codes, value))
    });
    let (place, value) = match (family, entry) {
        (Some((tag, _, value)), _) => (format!(".{tag}"), Some(value)),
        (None, Value::Mapping(map)) => (String::new(), map.get("value")),
        (None, scalar) => (String::new(), Some(scalar)),
    };
    let own_state = matches!(value, Some(Value::Bool(flag)) if option.booleans.contains(flag));
    if let Some((code, shown)) = value.filter(|_| !own_state).and_then(as_code) {
        let in_family = family.map_or(true, |(_, codes, _)| codes.contains(&code));
        if let Some(form) = option.forms.get(&code).filter(|_| in_family) {
            found.push(NumericCode {
                path: format!("{path}.{key}{place}"),
                key: key.to_string(),
                shown,
                form: form.clone(),
            });
        }
    }

    if option.field != "storage_heat" {
        return;
    }
    let Some(ohm) = entry.get("ohm").and_then(Value::as_mapping) else {
        return;
    };
    for qf_key in &table().include_qf_keys {
        let Some(choice) = ohm.get(qf_key.as_str()) else {
            continue;
        };
        let choice = match choice {
            Value::Mapping(map) => map.get("value").unwrap_or(&Value::Null),
            scalar => scalar,
        };
        // The reader of this option also takes a quoted code.
        let quoted = choice
            .as_str()
            .and_then(|text| text.trim().parse::<i64>().ok());
        let code = match quoted {
            Some(code) => Some((code, code.to_string())),
            None if choice.is_bool() => None,
            None => as_code(choice),
        };
        if let Some((code @ (0 | 1), shown)) = code {
            found.push(NumericCode {
                path: format!("{path}.{key}.ohm.{qf_key}"),
                key: "include_qf".to_string(),
                shown,
                form: (code == 1).to_string(),
            });
        }
    }
}

fn find_in_block(
    path: &str,
    block: &Mapping,
    options: &[PhysicsOption],
    found: &mut Vec<NumericCode>,
) {
    for option in options {
        // The engine still reads older key spellings, so it refuses a code
        // under those as well.
        let mut keys = option.keys.clone();
        for spelling in physics_field_key_spellings(&option.field) {
            if !keys.contains(&spelling) {
                keys.push(spelling);
            }
        }
        for key in keys {
            if let Some(entry) = block.get(key.as_str()) {
                find_in_option(path, &key, entry, option, found);
            }
        }
    }
}

fn names_a_schema(root: &Value) -> bool {
    match root.get("schema_version") {
        None | Some(Value::Null) => false,
        Some(Value::String(label)) => !label.is_empty(),
        Some(_) => true,
    }
}

/// Refuse a document that gives any physics option as a numeric code.
///
/// The message lists every such option with the form to write, as the Python
/// loader does.
pub(crate) fn refuse_numeric_option_codes(root: &Value) -> Result<(), String> {
    let Some(physics) = root
        .get("model")
        .and_then(|model| model.get("physics"))
        .and_then(Value::as_mapping)
    else {
        return Ok(());
    };
    let path = "model.physics";
    let mut found = Vec::new();
    find_in_block(path, physics, &table().physics, &mut found);
    // Older files keep the STEBBS switches directly under `model.physics`.
    find_in_block(path, physics, &table().stebbs, &mut found);
    if let Some(stebbs) = physics.get("stebbs").and_then(Value::as_mapping) {
        find_in_block(
            &format!("{path}.stebbs"),
            stebbs,
            &table().stebbs,
            &mut found,
        );
    }
    if found.is_empty() {
        return Ok(());
    }

    let command = if names_a_schema(root) {
        "`suews convert`"
    } else {
        "`suews convert --from VERSION` (the file has no schema_version)"
    };
    let lines: Vec<String> = found
        .iter()
        .map(|code| {
            format!(
                "  {}: {} -> `{}: {}`",
                code.path, code.shown, code.key, code.form
            )
        })
        .collect();
    Err(format!(
        "Option codes are no longer read. Write each option by name as shown, or run {command} \
         on the file to rewrite every code:\n{}",
        lines.join("\n")
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::field_renames::normalize_field_names;

    #[derive(Deserialize)]
    struct Case {
        case: String,
        document: Value,
        /// The message of the Python loader, or none when it reads the file.
        message: Option<String>,
    }

    /// `test/tooling/test_bridge_fixtures.py` keeps the messages current.
    #[test]
    fn refusal_matches_the_python_loader() {
        let cases: Vec<Case> = serde_json::from_str(include_str!(
            "../../../test/fixtures/bridge/option_code_refusals.json"
        ))
        .unwrap();
        assert!(cases.iter().any(|case| case.message.is_some()));
        for case in cases {
            assert_eq!(
                refuse_numeric_option_codes(&case.document).err(),
                case.message,
                "{}",
                case.case
            );
        }
    }

    fn document(block: &str, key: &str, value: &str) -> Value {
        let physics = if block == "stebbs" {
            format!("{{stebbs: {{enabled: true, {key}: {value}}}}}")
        } else {
            format!("{{{key}: {value}}}")
        };
        serde_yaml::from_str(&format!("{{model: {{physics: {physics}}}}}")).unwrap()
    }

    #[test]
    fn every_written_form_is_read_as_its_code() {
        for (block, options) in [("physics", &table().physics), ("stebbs", &table().stebbs)] {
            for option in options {
                for (key, (code, form)) in option
                    .keys
                    .iter()
                    .flat_map(|key| option.forms.iter().map(move |form| (key, form)))
                {
                    let mut root = document(block, key, form);
                    let shown = format!("{key}: {form}");
                    refuse_numeric_option_codes(&root).expect(&shown);
                    normalize_field_names(&mut root).expect(&shown);
                    let physics = root["model"]["physics"].as_mapping().unwrap();
                    let read: Vec<Option<i64>> = physics_field_key_spellings(&option.field)
                        .iter()
                        .filter_map(|spelling| physics.get(spelling.as_str()))
                        .map(|entry| as_code(entry.get("value").unwrap_or(entry)).map(|c| c.0))
                        .collect();
                    assert_eq!(read, [Some(*code)], "{shown}");
                }
            }
        }
    }

    #[test]
    fn a_code_under_an_older_key_is_refused_too() {
        for key in ["stabilitymethod", "stability_method"] {
            let message = refuse_numeric_option_codes(&document("physics", key, "{value: 3}"))
                .expect_err(key);
            assert!(
                message.contains(&format!("model.physics.{key}: 3 -> `{key}: CN98`")),
                "{message}"
            );
        }
    }
}
