//! Refusal of numeric physics option codes (gh#2914).
//!
//! A configuration names its physics options. The Python loader refuses a
//! numeric code and says which name to write; this module does the same for a
//! file given to `suews-engine` directly. A number that names no option has no
//! form to show: [`check_option_code`] refuses it where the option is read, so
//! only for a scheme that reads it, as the loader does. The table of names is
//! generated from `supy.data_model.core.physics_written` by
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
    /// Codes without a form the model runs, with the reason the loader gives.
    refused: BTreeMap<i64, String>,
    /// The names the loader lists for a number that was never a code.
    valid_names: String,
    /// Family tags whose wrapped `{value: N}` is read, with their codes.
    families: BTreeMap<String, Vec<i64>>,
    /// Booleans that are not codes for this option.
    booleans: Vec<bool>,
    /// Those of them that are its own off or on state.
    own_states: Vec<bool>,
}

fn table() -> &'static OptionTable {
    static TABLE: OnceLock<OptionTable> = OnceLock::new();
    TABLE.get_or_init(|| {
        serde_json::from_str(include_str!("written_options.json"))
            .expect("the embedded option table is valid")
    })
}

/// The integer a number or boolean stands for.
pub(crate) fn whole_number(value: &Value) -> Option<i64> {
    as_code(value).map(|(code, _)| code)
}

/// Say that `family` names no option of `field`, with the forms a file may use.
///
/// The words are those of `_not_a_family_option` in `physics_families.py`.
pub(crate) fn not_a_family_option(field: &str, family: &str, given: &Value) -> String {
    let option = option_named(field);
    let texts: Vec<String> = option
        .families
        .get(family)
        .into_iter()
        .flatten()
        .filter_map(|code| option.forms.get(code))
        .map(|form| format!("`{field}: {form}`"))
        .collect();
    let advice = match texts.len() {
        0 => String::new(),
        1 => format!(" Write {}.", texts[0]),
        _ => format!(" Write one of: {}.", texts.join(", ")),
    };
    let shown = match given {
        Value::Null => "None".to_string(),
        Value::Bool(true) => "True".to_string(),
        Value::Bool(false) => "False".to_string(),
        Value::Number(number) => number.to_string(),
        Value::String(text) => format!("'{text}'"),
        _ => "a list or mapping".to_string(),
    };
    format!("'{field}.{family}' does not name one of its options (got {shown}).{advice}")
}

fn option_named(field: &str) -> &'static PhysicsOption {
    let table = table();
    table
        .physics
        .iter()
        .chain(&table.stebbs)
        .find(|option| option.field == field)
        .expect("the reader names an option of the table")
}

/// Refuse `code` unless it is one of the options of `field` the model runs.
///
/// The reason is the sentence the Python loader gives for the same number.
pub(crate) fn check_option_code(field: &str, code: i32) -> Result<(), String> {
    let option = option_named(field);
    let code = i64::from(code);
    if option.forms.contains_key(&code) {
        return Ok(());
    }
    let block = if table().stebbs.iter().any(|entry| entry.field == field) {
        "model.physics.stebbs"
    } else {
        "model.physics"
    };
    let reason = option.refused.get(&code).cloned().unwrap_or_else(|| {
        format!(
            "'{field}' got {code}, which is not one of its options; valid names: {}.",
            option.valid_names
        )
    });
    Err(format!("{block}.{field}: {reason}"))
}

/// The code of a boolean that is the option's own off or on state.
///
/// A YAML 1.1 reader, such as the loader's, turns an unquoted `off` into
/// `false`, so the loader takes the boolean as the name. This crate's parser
/// keeps the word as text; only a literal `false` or `true` comes here.
pub(crate) fn own_state_code(field: &str, flag: bool) -> Option<i32> {
    option_named(field)
        .own_states
        .contains(&flag)
        .then(|| i32::from(flag))
}

struct NumericCode {
    path: String,
    key: String,
    shown: String,
    form: String,
    /// The message for a boolean, which names no method (gh#3094).
    boolean: Option<String>,
}

/// Say that a boolean chooses no method, with the forms to choose from.
///
/// The settings a form may add are left out, to keep the list short.
fn boolean_method(path: &str, key: &str, flag: bool, option: &PhysicsOption) -> String {
    let forms: Vec<&str> = option
        .forms
        .values()
        .map(String::as_str)
        .filter(|form| !form.contains("co2:") && !form.contains("variant:"))
        .collect();
    format!(
        "{path}: {key} is given as {flag}, which names no method. Write one of: {}",
        forms.join(", ")
    )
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
        let in_family = family.is_none_or(|(_, codes, _)| codes.contains(&code));
        if let Some(form) = option.forms.get(&code).filter(|_| in_family) {
            let path = format!("{path}.{key}{place}");
            let boolean = value
                .and_then(Value::as_bool)
                .map(|flag| boolean_method(&path, key, flag, option));
            found.push(NumericCode {
                path,
                key: key.to_string(),
                shown,
                form: form.clone(),
                boolean,
            });
        }
    }

    if option.field != "storage_heat" {
        return;
    }
    let ohm = entry.get("ohm");
    let qf_keys = &table().include_qf_keys;
    // An older file may keep the choice beside the option, by its older keys.
    let places = qf_keys
        .iter()
        .map(|key| (".ohm", key, ohm.and_then(|block| block.get(key.as_str()))))
        .chain(
            qf_keys
                .iter()
                .filter(|key| *key != "include_qf")
                .map(|key| ("", key, entry.get(key.as_str()))),
        );
    for (place, qf_key, choice) in places {
        let Some(choice) = choice else {
            continue;
        };
        let choice = match choice {
            Value::Mapping(map) => map.get("value").unwrap_or(&Value::Null),
            scalar => scalar,
        };
        // The reader of this option also takes a quoted code.
        let quoted = choice
            .as_str()
            .map(str::trim)
            .filter(|text| matches!(*text, "0" | "1"))
            .and_then(|text| text.parse::<i64>().ok());
        let code = match quoted {
            Some(code) => Some((code, code.to_string())),
            None if choice.is_bool() => None,
            None => as_code(choice),
        };
        if let Some((code @ (0 | 1), shown)) = code {
            found.push(NumericCode {
                path: format!("{path}.{key}{place}.{qf_key}"),
                key: "include_qf".to_string(),
                shown,
                form: (code == 1).to_string(),
                boolean: None,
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

/// Find the master switch in the form of older files, `stebbs: {value: 1}`.
///
/// Any number is refused: the reader took every one but 0 as on.
fn find_stebbs_switch(path: &str, physics: &Mapping, found: &mut Vec<NumericCode>) {
    for key in physics_field_key_spellings("stebbs") {
        let Some(entry) = physics.get(key.as_str()) else {
            continue;
        };
        if let Some((code, shown)) = as_code(entry.get("value").unwrap_or(entry)) {
            found.push(NumericCode {
                path: format!("{path}.{key}"),
                key: "stebbs".to_string(),
                shown,
                form: format!("{{enabled: {}}}", code != 0),
                boolean: None,
            });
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
/// loader does. A boolean given for a method comes first, without a suggestion.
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
    find_stebbs_switch(path, physics, &mut found);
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

    let booleans: Vec<&str> = found
        .iter()
        .filter_map(|code| code.boolean.as_deref())
        .collect();
    if !booleans.is_empty() {
        return Err(booleans.join("\n"));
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

// contract: C-VALID, C-STRICT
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
    fn a_code_in_the_place_of_an_older_form_is_refused_too() {
        for (physics, line) in [
            (
                "{storage_heat: {value: ohm, ohm_inc_qf: 1}}",
                "model.physics.storage_heat.ohm_inc_qf: 1 -> `include_qf: true`",
            ),
            (
                "{storage_heat: {scheme: ohm, ohmincqf: {value: 0}}}",
                "model.physics.storage_heat.ohmincqf: 0 -> `include_qf: false`",
            ),
            (
                "{stebbs: {value: 1}}",
                "model.physics.stebbs: 1 -> `stebbs: {enabled: true}`",
            ),
            (
                "{stebbs: 5}",
                "model.physics.stebbs: 5 -> `stebbs: {enabled: true}`",
            ),
            (
                "{stebbs: -1}",
                "model.physics.stebbs: -1 -> `stebbs: {enabled: true}`",
            ),
            (
                "{stebbsmethod: 0}",
                "model.physics.stebbsmethod: 0 -> `stebbs: {enabled: false}`",
            ),
        ] {
            let root = serde_yaml::from_str(&format!("{{model: {{physics: {physics}}}}}")).unwrap();
            let message = refuse_numeric_option_codes(&root).expect_err(physics);
            assert!(message.contains(line), "{message}");
        }
    }

    #[test]
    fn a_number_that_names_no_option_gets_the_reason_of_the_loader() {
        assert_eq!(check_option_code("stability", 3), Ok(()));
        for (field, code, message) in [
            (
                "soil_moisture",
                2,
                "model.physics.soil_moisture: 'soil_moisture' got 2, which is not one of its \
                 options; valid names: ['modelled', 'observed'].",
            ),
            (
                "stability",
                0,
                "model.physics.stability: stability=0 is a reserved code",
            ),
            (
                "setpoint",
                7,
                "model.physics.stebbs.setpoint: 'setpoint' got 7,",
            ),
        ] {
            let error = check_option_code(field, code).unwrap_err();
            assert!(error.starts_with(message), "{error}");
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
