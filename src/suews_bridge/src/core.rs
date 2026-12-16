//! Core surface constants, `OHM_STATE` codec and solar helper
//! (`c_api/ohm.f95` and `c_api/sunposition.f95`).
//!
//! ## Contents
//!
//! - **Canonical surface order**: [`NSURF`] (`7`) and [`SURFACE_NAMES`]
//!   (`paved`, `bldg`, `evetr`, `dectr`, `grass`, `bsoil`, `water`), shared
//!   across parameter and state codecs.
//! - **`OhmState` codec (schema v6)**: marshals Fortran `OHM_STATE`, including
//!   per-surface dynamic OHM coefficients and the DyOHM start-up flags. v5
//!   dropped the AnOHM rolling-window buffers when AnOHM was retired (gh#2907);
//!   v6 added the half-building-height midnight temperature (gh#2847).
//! - **Solar geometry (`sunposition_calc`, `physics`-gated)**: thin FFI wrapper
//!   around `module_phys_narp::NARP_cal_SunPosition`.

use crate::codec::{
    field_index, from_map, from_values_payload, to_map, to_values_payload, validate_flat_len,
    StateCodec, TypeSchema, ValuesPayload,
};
use crate::error::BridgeError;
use crate::ffi;
use std::collections::BTreeMap;

/// Number of SUEWS surface land-cover types (`paved` through `water`).
pub const NSURF: usize = 7;
/// Current flat buffer length of schema-version-6 `OHM_STATE` payloads.
pub const OHM_STATE_FLAT_LEN: usize = 55;
/// Current schema version for [`OhmState`], matching `c_api/ohm.f95`.
pub const OHM_STATE_SCHEMA_VERSION: u32 = 6;
/// Canonical ordered names of the 7 SUEWS land-cover surfaces.
pub const SURFACE_NAMES: [&str; NSURF] =
    ["paved", "bldg", "evetr", "dectr", "grass", "bsoil", "water"];

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OhmStateSchema {
    pub schema_version: u32,
    pub flat_len: usize,
    pub nsurf: usize,
    pub surface_names: Vec<String>,
    pub field_names: Vec<String>,
}

pub type OhmStateValuesPayload = ValuesPayload;

#[derive(Debug, Clone, PartialEq)]
pub struct OhmState {
    pub qn_av: f64,
    pub dqndt: f64,
    pub qn_surfs: [f64; NSURF],
    pub dqndt_surf: [f64; NSURF],
    pub qn_s_av: f64,
    pub dqnsdt: f64,
    pub a1: f64,
    pub a2: f64,
    pub a3: f64,
    // Previous midnight air temperatures for the DyOHM a3 update (gh#2847):
    // 2 m for non-building surfaces, half building height for buildings.
    pub t2_prev: f64,
    pub t_hbh_prev: f64,
    pub ws_rav: f64,
    pub qn_rav: [f64; NSURF],
    // Surface order: paved, bldg, evetr, dectr, grass, bsoil, water.
    pub dyn_a1: [f64; NSURF],
    pub dyn_a2: [f64; NSURF],
    pub dyn_a3: [f64; NSURF],
    pub iter_safe: bool,
    // DyOHM start-up flags (gh#2810): `t2_prev` and `t_hbh_prev` hold a midnight sample taken
    // in this run; `dyn_a1`..`dyn_a3` have been computed.
    pub t2_prev_ready: bool,
    pub dyn_coef_ready: bool,
}

impl Default for OhmState {
    fn default() -> Self {
        Self {
            qn_av: 0.0,
            dqndt: 0.0,
            qn_surfs: [0.0; NSURF],
            dqndt_surf: [0.0; NSURF],
            qn_s_av: 0.0,
            dqnsdt: 0.0,
            a1: 0.0,
            a2: 0.0,
            a3: 0.0,
            t2_prev: 0.0,
            t_hbh_prev: 0.0,
            ws_rav: 0.0,
            qn_rav: [0.0; NSURF],
            dyn_a1: [0.0; NSURF],
            dyn_a2: [0.0; NSURF],
            dyn_a3: [0.0; NSURF],
            iter_safe: false,
            t2_prev_ready: false,
            dyn_coef_ready: false,
        }
    }
}

impl OhmState {
    pub fn from_flat(flat: &[f64]) -> Result<Self, BridgeError> {
        validate_flat_len(flat, OHM_STATE_FLAT_LEN)?;

        let mut idx = 0_usize;
        let mut next = || {
            let value = flat[idx];
            idx += 1;
            value
        };

        let mut state = Self {
            qn_av: next(),
            dqndt: next(),
            ..Self::default()
        };

        for slot in &mut state.qn_surfs {
            *slot = next();
        }
        for slot in &mut state.dqndt_surf {
            *slot = next();
        }

        state.qn_s_av = next();
        state.dqnsdt = next();
        state.a1 = next();
        state.a2 = next();
        state.a3 = next();
        state.t2_prev = next();
        state.t_hbh_prev = next();
        state.ws_rav = next();

        for slot in &mut state.qn_rav {
            *slot = next();
        }
        for slot in &mut state.dyn_a1 {
            *slot = next();
        }
        for slot in &mut state.dyn_a2 {
            *slot = next();
        }
        for slot in &mut state.dyn_a3 {
            *slot = next();
        }

        state.iter_safe = next() >= 0.5;
        state.t2_prev_ready = next() >= 0.5;
        state.dyn_coef_ready = next() >= 0.5;
        debug_assert_eq!(idx, OHM_STATE_FLAT_LEN);
        Ok(state)
    }

    pub fn to_flat(&self) -> Vec<f64> {
        let mut flat = Vec::with_capacity(OHM_STATE_FLAT_LEN);

        flat.push(self.qn_av);
        flat.push(self.dqndt);
        flat.extend_from_slice(&self.qn_surfs);
        flat.extend_from_slice(&self.dqndt_surf);

        flat.push(self.qn_s_av);
        flat.push(self.dqnsdt);
        flat.push(self.a1);
        flat.push(self.a2);
        flat.push(self.a3);
        flat.push(self.t2_prev);
        flat.push(self.t_hbh_prev);
        flat.push(self.ws_rav);

        flat.extend_from_slice(&self.qn_rav);
        flat.extend_from_slice(&self.dyn_a1);
        flat.extend_from_slice(&self.dyn_a2);
        flat.extend_from_slice(&self.dyn_a3);
        flat.push(if self.iter_safe { 1.0 } else { 0.0 });
        flat.push(if self.t2_prev_ready { 1.0 } else { 0.0 });
        flat.push(if self.dyn_coef_ready { 1.0 } else { 0.0 });

        flat
    }
}

impl StateCodec for OhmState {
    fn schema() -> TypeSchema {
        TypeSchema {
            type_name: "OHM_STATE".to_string(),
            schema_version: OHM_STATE_SCHEMA_VERSION,
            flat_len: OHM_STATE_FLAT_LEN,
            field_names: ohm_state_field_names(),
        }
    }

    fn from_flat(flat: &[f64]) -> Result<Self, BridgeError> {
        OhmState::from_flat(flat)
    }

    fn to_flat(&self) -> Vec<f64> {
        OhmState::to_flat(self)
    }
}

pub fn ohm_state_schema() -> Result<(usize, usize), BridgeError> {
    let mut n_flat = -1_i32;
    let mut nsurf_out = -1_i32;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_ohm_state_len(
            &mut n_flat as *mut i32,
            &mut nsurf_out as *mut i32,
            &mut err as *mut i32,
        );
    }

    if err != ffi::SUEWS_CAPI_OK {
        return Err(BridgeError::from_code(err));
    }

    Ok((n_flat as usize, nsurf_out as usize))
}

pub fn ohm_state_schema_info() -> Result<OhmStateSchema, BridgeError> {
    let (flat_len, nsurf) = ohm_state_schema()?;
    let schema_version_runtime = ohm_state_schema_version_runtime()?;
    let surface_names = ohm_surface_names();
    let field_names = ohm_state_field_names();

    if schema_version_runtime != OHM_STATE_SCHEMA_VERSION
        || flat_len != field_names.len()
        || nsurf != surface_names.len()
    {
        return Err(BridgeError::BadState);
    }

    Ok(OhmStateSchema {
        schema_version: OHM_STATE_SCHEMA_VERSION,
        flat_len,
        nsurf,
        surface_names,
        field_names,
    })
}

pub fn ohm_state_field_names() -> Vec<String> {
    fn push_surface_fields(names: &mut Vec<String>, prefix: &str) {
        for surface in SURFACE_NAMES {
            names.push(format!("{prefix}.{surface}"));
        }
    }

    let mut names = Vec::with_capacity(OHM_STATE_FLAT_LEN);

    names.push("qn_av".to_string());
    names.push("dqndt".to_string());
    push_surface_fields(&mut names, "qn_surfs");
    push_surface_fields(&mut names, "dqndt_surf");

    names.push("qn_s_av".to_string());
    names.push("dqnsdt".to_string());
    names.push("a1".to_string());
    names.push("a2".to_string());
    names.push("a3".to_string());
    names.push("t2_prev".to_string());
    names.push("t_hbh_prev".to_string());
    names.push("ws_rav".to_string());

    push_surface_fields(&mut names, "qn_rav");
    push_surface_fields(&mut names, "dyn_a1");
    push_surface_fields(&mut names, "dyn_a2");
    push_surface_fields(&mut names, "dyn_a3");

    names.push("iter_safe".to_string());
    names.push("t2_prev_ready".to_string());
    names.push("dyn_coef_ready".to_string());

    debug_assert_eq!(names.len(), OHM_STATE_FLAT_LEN);
    names
}

pub fn ohm_state_schema_version() -> u32 {
    OHM_STATE_SCHEMA_VERSION
}

pub fn ohm_state_schema_version_runtime() -> Result<u32, BridgeError> {
    let mut schema_version = -1_i32;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_ohm_state_schema_version(&mut schema_version as *mut i32, &mut err as *mut i32);
    }

    if err != ffi::SUEWS_CAPI_OK || schema_version < 0 {
        return Err(BridgeError::from_code(err));
    }

    Ok(schema_version as u32)
}

pub fn ohm_state_field_index(name: &str) -> Option<usize> {
    let names = ohm_state_field_names();
    field_index(&names, name)
}

pub fn ohm_surface_names() -> Vec<String> {
    SURFACE_NAMES
        .iter()
        .map(|name| (*name).to_string())
        .collect()
}

pub fn ohm_state_to_map(state: &OhmState) -> BTreeMap<String, f64> {
    to_map(state)
}

pub fn ohm_state_to_ordered_values(state: &OhmState) -> Vec<f64> {
    state.to_flat()
}

pub fn ohm_state_from_ordered_values(values: &[f64]) -> Result<OhmState, BridgeError> {
    OhmState::from_flat(values)
}

pub fn ohm_state_to_values_payload(state: &OhmState) -> OhmStateValuesPayload {
    to_values_payload(state)
}

pub fn ohm_state_from_values_payload(
    payload: &OhmStateValuesPayload,
) -> Result<OhmState, BridgeError> {
    from_values_payload(payload)
}

pub fn ohm_state_from_map(values: &BTreeMap<String, f64>) -> Result<OhmState, BridgeError> {
    let default_state = ohm_state_default_from_fortran()?;
    from_map(values, &default_state)
}

pub fn ohm_state_default_from_fortran() -> Result<OhmState, BridgeError> {
    let (n_flat, nsurf_out) = ohm_state_schema()?;
    if n_flat != OHM_STATE_FLAT_LEN || nsurf_out != NSURF {
        return Err(BridgeError::BadState);
    }

    let mut flat = vec![0.0_f64; n_flat];
    let mut err = -1_i32;

    unsafe {
        ffi::suews_ohm_state_default(flat.as_mut_ptr(), n_flat as i32, &mut err as *mut i32);
    }

    if err != ffi::SUEWS_CAPI_OK {
        return Err(BridgeError::from_code(err));
    }

    OhmState::from_flat(&flat)
}

/// Compute sun azimuth and zenith angles.
///
/// Returns `(azimuth, zenith)` in degrees.
#[cfg(feature = "physics")]
pub fn sunposition_calc(
    year: f64,
    idectime: f64,
    utc: f64,
    lat: f64,
    lon: f64,
    alt: f64,
) -> Result<(f64, f64), BridgeError> {
    let mut azimuth = 0.0_f64;
    let mut zenith = 0.0_f64;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_sunposition_calc(
            year,
            idectime,
            utc,
            lat,
            lon,
            alt,
            &mut azimuth as *mut f64,
            &mut zenith as *mut f64,
            &mut err as *mut i32,
        );
    }

    if err != ffi::SUEWS_CAPI_OK {
        return Err(BridgeError::from_code(err));
    }

    Ok((azimuth, zenith))
}

// contract: C-CODEC, C-RESPONSE
#[cfg(test)]
mod tests {
    use super::*;
    use std::collections::BTreeMap;

    #[test]
    fn state_schema_matches_expected_dimensions() {
        let (n_flat, nsurf_out) = ohm_state_schema().expect("schema call should succeed");
        assert_eq!(n_flat, OHM_STATE_FLAT_LEN);
        assert_eq!(nsurf_out, NSURF);
    }

    #[test]
    fn state_field_names_match_flat_schema() {
        let names = ohm_state_field_names();
        assert_eq!(names.len(), OHM_STATE_FLAT_LEN);
        assert_eq!(
            names.first().expect("field list should not be empty"),
            "qn_av"
        );
        assert_eq!(
            names.last().expect("field list should not be empty"),
            "dyn_coef_ready"
        );
    }

    #[test]
    fn default_state_flat_roundtrip() {
        let mut state =
            ohm_state_default_from_fortran().expect("default state should be available");
        assert!(!state.iter_safe);
        state.dyn_a1 = [0.11, 0.12, 0.13, 0.14, 0.15, 0.16, 0.17];
        state.dyn_a2 = [0.21, 0.22, 0.23, 0.24, 0.25, 0.26, 0.27];
        state.dyn_a3 = [1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 7.0];

        let flat = state.to_flat();
        let state2 = OhmState::from_flat(&flat).expect("flat roundtrip should succeed");
        assert_eq!(state, state2);
    }

    #[test]
    fn state_map_roundtrip() {
        let state = ohm_state_default_from_fortran().expect("default state should be available");
        let mut mapped = ohm_state_to_map(&state);
        mapped.insert("qn_surfs.paved".to_string(), 123.0);

        let updated = ohm_state_from_map(&mapped).expect("map to state should succeed");
        assert!((updated.qn_surfs[0] - 123.0).abs() < 1.0e-12);
    }

    #[test]
    fn state_map_rejects_unknown_keys() {
        let mut mapped = BTreeMap::new();
        mapped.insert("not_a_real_field".to_string(), 1.0);

        let err = ohm_state_from_map(&mapped).expect_err("unknown field should fail");
        assert_eq!(err, BridgeError::BadState);
    }

    #[test]
    fn state_schema_info_is_consistent() {
        let schema = ohm_state_schema_info().expect("schema info should be available");
        assert_eq!(schema.schema_version, OHM_STATE_SCHEMA_VERSION);
        assert_eq!(schema.flat_len, OHM_STATE_FLAT_LEN);
        assert_eq!(schema.nsurf, NSURF);
        assert_eq!(schema.field_names.len(), OHM_STATE_FLAT_LEN);
        assert_eq!(schema.surface_names.len(), NSURF);
        assert!(!schema.field_names.iter().any(|name| name == "tair_prev"));
    }

    #[test]
    fn runtime_schema_version_matches_static() {
        let runtime =
            ohm_state_schema_version_runtime().expect("runtime schema version should work");
        assert_eq!(runtime, OHM_STATE_SCHEMA_VERSION);
    }

    #[test]
    fn values_payload_roundtrip_and_version_guard() {
        let mut state =
            ohm_state_default_from_fortran().expect("default state should be available");
        state.dyn_a1 = [0.31, 0.32, 0.33, 0.34, 0.35, 0.36, 0.37];
        state.dyn_a2 = [0.41, 0.42, 0.43, 0.44, 0.45, 0.46, 0.47];
        state.dyn_a3 = [11.0, 12.0, 13.0, 14.0, 15.0, 16.0, 17.0];
        let payload = ohm_state_to_values_payload(&state);
        let recovered =
            ohm_state_from_values_payload(&payload).expect("payload decode should work");
        assert_eq!(state, recovered);
        assert_eq!(recovered.dyn_a1, state.dyn_a1);
        assert_eq!(recovered.dyn_a2, state.dyn_a2);
        assert_eq!(recovered.dyn_a3, state.dyn_a3);

        let bad_payload = OhmStateValuesPayload {
            schema_version: OHM_STATE_SCHEMA_VERSION + 1,
            values: payload.values,
        };
        let err = ohm_state_from_values_payload(&bad_payload)
            .expect_err("payload with schema mismatch should fail");
        assert_eq!(err, BridgeError::BadState);
    }

    #[test]
    fn values_payload_rejects_legacy_versions() {
        // v4 carried the AnOHM rolling-window buffers (gh#2907): 54 + 5 + 14 * 48 + 3 * 7.
        // v5 lacked `t_hbh_prev` (gh#2847).
        for (schema_version, len) in [
            (1_u32, 53_usize),
            (2_u32, OHM_STATE_FLAT_LEN + 1),
            (4_u32, 752_usize),
            (5_u32, 54_usize),
        ] {
            let payload = OhmStateValuesPayload {
                schema_version,
                values: vec![0.0_f64; len],
            };
            let err = ohm_state_from_values_payload(&payload)
                .expect_err("legacy OHM_STATE payload should be rejected");
            assert_eq!(err, BridgeError::BadState);
        }
    }

    #[test]
    fn from_flat_requires_exact_length() {
        let good = vec![0.0_f64; OHM_STATE_FLAT_LEN];
        assert!(OhmState::from_flat(&good).is_ok());

        let short = vec![0.0_f64; OHM_STATE_FLAT_LEN - 1];
        let err = OhmState::from_flat(&short).expect_err("short payload should fail");
        assert_eq!(err, BridgeError::BadBuffer);

        let long = vec![0.0_f64; OHM_STATE_FLAT_LEN + 1];
        let err = OhmState::from_flat(&long).expect_err("long payload should fail");
        assert_eq!(err, BridgeError::BadBuffer);
    }
}
