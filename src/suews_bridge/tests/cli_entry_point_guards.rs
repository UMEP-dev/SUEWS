//! Native ``suews-engine run`` CLI entry-point guard tests for #2231 (#2202, #2203, #2145, #2945).
#![cfg(all(feature = "physics", feature = "arrow-output"))]
// contract: C-VALID, C-NATIVE-ERROR, C-STRICT

use serde_yaml::Value;
use std::fs;
use std::process::Command;

const SAMPLE_YAML: &str = include_str!("../../../test/fixtures/bridge/sample_resolved.yml");

fn run_engine_on_yaml(root: &Value) -> std::process::Output {
    let dir = tempfile::tempdir().expect("tempdir");
    let cfg_path = dir.path().join("resolved.yml");
    let mut doc = root.clone();
    doc["model"]["control"]["output"]["dir"] = Value::from(dir.path().to_string_lossy().as_ref());
    fs::write(
        &cfg_path,
        serde_yaml::to_string(&doc).expect("serialise YAML"),
    )
    .expect("write YAML");

    Command::new(env!("CARGO_BIN_EXE_suews-engine"))
        .arg("run")
        .arg(&cfg_path)
        .output()
        .expect("invoke suews-engine binary")
}

#[test]
fn engine_cli_2202_rejects_nonpositive_lai_max_on_active_vegetation() {
    let mut root: Value = serde_yaml::from_str(SAMPLE_YAML).expect("parse sample_resolved.yml");
    let grass = &mut root["sites"][0]["properties"]["land_cover"]["grass"];
    // sample_resolved.yml already has active grass (sfr > 0) with canonical lai.lai_max.
    // Keep sfr unchanged so surface fractions still sum to 1.0, and mutate canonical lai_max
    // directly so normalization never trips an alias conflict before the positivity guard.
    let grass_sfr = grass["sfr"]["value"]
        .as_f64()
        .or_else(|| grass["sfr"].as_f64())
        .expect("numeric grass.sfr");
    assert!(grass_sfr > 0.0, "expected active grass surface in sample_resolved.yml");
    grass["lai"]["lai_max"] = Value::from(0.0_f64);

    let output = run_engine_on_yaml(&root);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !output.status.success(),
        "suews-engine run must reject active vegetation with lai_max <= 0"
    );
    assert!(
        stderr.contains("lai_max") && stderr.contains("must be positive (> 0)"),
        "expected positivity diagnostic for lai_max (#2202), got stderr: {stderr}"
    );
}

#[test]
fn engine_cli_2203_rejects_malformed_and_colliding_24hr_profile_keys() {
    // 1. Malformed hour key ("+1")
    let mut malformed: Value =
        serde_yaml::from_str(SAMPLE_YAML).expect("parse sample_resolved.yml");
    let wd_mal = malformed["sites"][0]["properties"]["anthropogenic_emissions"]["heat"]
        ["ahprof_24hr"]["working_day"]
        .as_mapping_mut()
        .expect("working_day mapping");
    wd_mal.remove(Value::from("1"));
    wd_mal.remove(Value::from(1));
    wd_mal.insert(Value::from("+1"), Value::from(0.5_f64));

    let out_mal = run_engine_on_yaml(&malformed);
    let err_mal = String::from_utf8_lossy(&out_mal.stderr);
    assert!(
        !out_mal.status.success(),
        "suews-engine run must reject malformed 24-hr profile key '+1'"
    );
    assert!(
        err_mal.contains("invalid hour key") && err_mal.contains("+1"),
        "unexpected suews-engine stderr for malformed hour key: {err_mal}"
    );

    // 2. Colliding hour key ("01" alongside "1")
    let mut colliding: Value =
        serde_yaml::from_str(SAMPLE_YAML).expect("parse sample_resolved.yml");
    let wd_col = colliding["sites"][0]["properties"]["anthropogenic_emissions"]["heat"]
        ["ahprof_24hr"]["working_day"]
        .as_mapping_mut()
        .expect("working_day mapping");
    wd_col.insert(Value::from("01"), Value::from(0.9_f64));

    let out_col = run_engine_on_yaml(&colliding);
    let err_col = String::from_utf8_lossy(&out_col.stderr);
    assert!(
        !out_col.status.success(),
        "suews-engine run must reject colliding 24-hr profile key '01'"
    );
    assert!(
        err_col.contains("duplicate hour key") && err_col.contains("01"),
        "unexpected suews-engine stderr for colliding hour key: {err_col}"
    );
}

#[test]
fn engine_cli_2145_rejects_missing_and_null_active_drainage_coefficients() {
    // 1. Null drain_coef_1 on active paved surface with drain_eq = 3
    let mut null_coef: Value =
        serde_yaml::from_str(SAMPLE_YAML).expect("parse sample_resolved.yml");
    let sdp = &mut null_coef["sites"][0]["properties"]["land_cover"]["paved"]
        ["storage_drain_params"];
    sdp["drain_eq"] = Value::from(3_i64);
    sdp["drain_coef_1"] = Value::Null;

    let out_null = run_engine_on_yaml(&null_coef);
    let err_null = String::from_utf8_lossy(&out_null.stderr);
    assert!(
        !out_null.status.success(),
        "suews-engine run must reject null drain_coef_1 on active paved surface"
    );
    assert!(
        err_null.contains("drain_coef_1") || err_null.contains("storage_drain_params"),
        "unexpected suews-engine stderr for null drain_coef_1: {err_null}"
    );

    // 2. Missing drain_coef_2 on active paved surface with drain_eq = 3
    let mut missing_coef: Value =
        serde_yaml::from_str(SAMPLE_YAML).expect("parse sample_resolved.yml");
    let sdp_map = missing_coef["sites"][0]["properties"]["land_cover"]["paved"]
        ["storage_drain_params"]
        .as_mapping_mut()
        .expect("storage_drain_params mapping");
    sdp_map.insert(Value::from("drain_eq"), Value::from(3_i64));
    sdp_map.remove(Value::from("drain_coef_2"));

    let out_missing = run_engine_on_yaml(&missing_coef);
    let err_missing = String::from_utf8_lossy(&out_missing.stderr);
    assert!(
        !out_missing.status.success(),
        "suews-engine run must reject missing drain_coef_2 on active paved surface"
    );
    assert!(
        err_missing.contains("drain_coef_2") || err_missing.contains("storage_drain_params"),
        "unexpected suews-engine stderr for missing drain_coef_2: {err_missing}"
    );
}

#[test]
fn engine_cli_2945_rejects_unusable_net_radiation_method() {
    let mut root: Value = serde_yaml::from_str(SAMPLE_YAML).expect("parse sample_resolved.yml");
    // Flat numeric code, as hand-written engine YAML gives it. The Python data
    // model would reject 10 (no incoming longwave source in its last digit);
    // the engine does not validate it, so the kernel's RadMethod guard must.
    root["model"]["physics"]["net_radiation"] = Value::from(10_i64);

    // RadMethod runs in the first timestep, so unlike the YAML guards above
    // this case needs forcing: the header and two rows of the sample forcing.
    let forcing_dir = tempfile::tempdir().expect("tempdir");
    let sample_forcing = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../supy/sample_data/Kc_2012_data_60.txt");
    let forcing_text = fs::read_to_string(&sample_forcing).expect("read sample forcing");
    let forcing_path = forcing_dir.path().join("forcing.txt");
    let forcing_rows: Vec<&str> = forcing_text
        .lines()
        .filter(|line| !line.trim().is_empty())
        .take(3)
        .collect();
    fs::write(&forcing_path, forcing_rows.join("\n") + "\n").expect("write forcing");
    let control = &mut root["model"]["control"];
    control["forcing"]["file"]["value"] = Value::from(forcing_path.to_string_lossy().as_ref());
    control["start_time"] = Value::Null;
    control["end_time"] = Value::Null;

    let output = run_engine_on_yaml(&root);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(
        !output.status.success(),
        "suews-engine run must reject net_radiation = 10"
    );
    assert!(
        stderr.contains("(code 100)") && stderr.contains("NetRadiationMethod value not usable"),
        "expected fatal code 100 from RadMethod (#2945), got stderr: {stderr}"
    );
}
