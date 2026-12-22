//! Let a test vary a physics option by its integer code.
//!
//! The public readers refuse codes (gh#2914), so a document goes back to
//! names before it is read.
use serde_yaml::{Mapping, Value};

/// Call `each` with the block, key and written forms of every option.
fn for_each_option(root: &mut Value, mut each: impl FnMut(&mut Mapping, &str, &[(Value, Value)])) {
    let table: Value =
        serde_yaml::from_str(include_str!("../../src/written_options.json")).unwrap();
    for (list, path) in [("physics", None), ("stebbs", Some("stebbs"))] {
        let mut block = &mut root["model"]["physics"];
        if let Some(name) = path {
            block = &mut block[name];
        }
        let Some(block) = block.as_mapping_mut() else {
            continue;
        };
        for option in table[list].as_sequence().unwrap() {
            let forms: Vec<(Value, Value)> = option["forms"]
                .as_mapping()
                .unwrap()
                .iter()
                .map(|(code, form)| {
                    let code: i64 = code.as_str().unwrap().parse().unwrap();
                    let form = serde_yaml::from_str(form.as_str().unwrap()).unwrap();
                    (Value::from(code), form)
                })
                .collect();
            for key in option["keys"].as_sequence().unwrap() {
                each(block, key.as_str().unwrap(), &forms);
            }
        }
    }
}

/// Write each named option of a resolved fixture as `{value: N}`.
///
/// The two settings that a saved file keeps inside an option get their own key.
#[allow(dead_code)]
pub fn options_as_codes(root: &mut Value) {
    let physics = root["model"]["physics"].as_mapping_mut().unwrap();
    for (option, form, inner, own_key) in [
        ("storage_heat", "ohm", "include_qf", "ohm_inc_qf"),
        (
            "kdown_split_method",
            "constant",
            "sw_dn_direct_frac",
            "sw_dn_direct_frac",
        ),
    ] {
        let setting = physics
            .get(option)
            .and_then(|entry| entry.get(form)?.get(inner))
            .cloned();
        if let Some(setting) = setting {
            let setting = match setting {
                Value::Bool(true) => "include".into(),
                Value::Bool(false) => "exclude".into(),
                other => other,
            };
            physics.insert(option.into(), form.into());
            physics.insert(own_key.into(), setting);
        }
    }
    for_each_option(root, |block, key, forms| {
        let Some(entry) = block.get_mut(key) else {
            return;
        };
        if let Some((code, _)) = forms.iter().find(|(_, form)| form == entry) {
            *entry = Mapping::from_iter([("value".into(), code.clone())]).into();
        }
    });
}

/// Write each option given as a code, bare or as `{value: N}`, by name.
#[allow(dead_code)]
pub fn options_as_names(root: &mut Value) {
    for_each_option(root, |block, key, forms| {
        let Some(entry) = block.get_mut(key) else {
            return;
        };
        let given = entry.get("value").unwrap_or(entry).as_f64();
        if let Some((_, form)) = forms
            .iter()
            .find(|(code, _)| given.is_some() && code.as_f64() == given)
        {
            *entry = form.clone();
        }
    });
}
