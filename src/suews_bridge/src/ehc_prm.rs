use crate::codec::validate_flat_len;
use crate::core::NSURF;
use crate::error::BridgeError;
use crate::ffi;
use std::collections::BTreeMap;

pub const EHC_PRM_SCHEMA_VERSION: u32 = 2;

const EHC_LAYER_VEC_FIELDS: [&str; 8] = [
    "soil_storecap_roof",
    "soil_storecap_wall",
    "state_limit_roof",
    "state_limit_wall",
    "wet_thresh_roof",
    "wet_thresh_wall",
    "tin_roof",
    "tin_wall",
];

const EHC_SURF_VEC_FIELDS: [&str; 1] = ["tin_surf"];

const EHC_LAYER_MAT_FIELDS: [&str; 6] = [
    "k_roof", "k_wall", "cp_roof", "cp_wall", "dz_roof", "dz_wall",
];

const EHC_SURF_MAT_FIELDS: [&str; 3] = ["k_surf", "cp_surf", "dz_surf"];

const EHC_LAYER_MAT_GROUPS: [[&str; 2]; 3] = [
    ["k_roof", "k_wall"],
    ["cp_roof", "cp_wall"],
    ["dz_roof", "dz_wall"],
];

const EHC_SURF_MAT_BY_GROUP: [&str; 3] = ["k_surf", "cp_surf", "dz_surf"];

#[derive(Debug, Clone, PartialEq, Default)]
pub struct EhcPrm {
    pub nlayer: usize,
    pub ndepth: usize,
    pub soil_storecap_roof: Vec<f64>,
    pub soil_storecap_wall: Vec<f64>,
    pub state_limit_roof: Vec<f64>,
    pub state_limit_wall: Vec<f64>,
    pub wet_thresh_roof: Vec<f64>,
    pub wet_thresh_wall: Vec<f64>,
    pub tin_roof: Vec<f64>,
    pub tin_wall: Vec<f64>,
    pub tin_surf: Vec<f64>,
    pub k_roof: Vec<f64>,
    pub k_wall: Vec<f64>,
    pub k_surf: Vec<f64>,
    pub cp_roof: Vec<f64>,
    pub cp_wall: Vec<f64>,
    pub cp_surf: Vec<f64>,
    pub dz_roof: Vec<f64>,
    pub dz_wall: Vec<f64>,
    pub dz_surf: Vec<f64>,
}

fn matrix_len(nlayer: usize, ndepth: usize) -> Result<usize, BridgeError> {
    nlayer.checked_mul(ndepth).ok_or(BridgeError::BadState)
}

fn surface_len(nlayer: usize) -> usize {
    if nlayer == 0 {
        0
    } else {
        NSURF
    }
}

pub fn ehc_prm_expected_flat_len(nlayer: usize, ndepth: usize) -> Result<usize, BridgeError> {
    let surf_len = surface_len(nlayer);
    let layer_vec_len = EHC_LAYER_VEC_FIELDS
        .len()
        .checked_mul(nlayer)
        .ok_or(BridgeError::BadState)?;
    let layer_mat_len = EHC_LAYER_MAT_FIELDS
        .len()
        .checked_mul(matrix_len(nlayer, ndepth)?)
        .ok_or(BridgeError::BadState)?;
    let surf_mat_len = EHC_SURF_MAT_FIELDS
        .len()
        .checked_mul(matrix_len(surf_len, ndepth)?)
        .ok_or(BridgeError::BadState)?;
    layer_vec_len
        .checked_add(surf_len)
        .and_then(|v| v.checked_add(layer_mat_len))
        .and_then(|v| v.checked_add(surf_mat_len))
        .ok_or(BridgeError::BadState)
}

pub fn ehc_prm_field_names_with_dims(nlayer: usize, ndepth: usize) -> Vec<String> {
    let mut names = Vec::new();
    let surf_len = surface_len(nlayer);

    for field in EHC_LAYER_VEC_FIELDS {
        for layer in 0..nlayer {
            names.push(format!("{field}_{:02}", layer + 1));
        }
    }
    for field in EHC_SURF_VEC_FIELDS {
        for surf in 0..surf_len {
            names.push(format!("{field}_{:02}", surf + 1));
        }
    }

    for (layer_fields, surf_field) in EHC_LAYER_MAT_GROUPS
        .iter()
        .zip(EHC_SURF_MAT_BY_GROUP.iter())
    {
        for field in layer_fields {
            for layer in 0..nlayer {
                for depth in 0..ndepth {
                    names.push(format!("{field}_{:02}_{:02}", layer + 1, depth + 1));
                }
            }
        }
        for surf in 0..surf_len {
            for depth in 0..ndepth {
                names.push(format!("{surf_field}_{:02}_{:02}", surf + 1, depth + 1));
            }
        }
    }

    names
}

impl EhcPrm {
    fn validate_layout(&self) -> Result<(), BridgeError> {
        let nlayer = self.nlayer;
        let ndepth = self.ndepth;
        let nsurf_ehc = surface_len(nlayer);
        let layer_mat_len = matrix_len(nlayer, ndepth)?;
        let surf_mat_len = matrix_len(nsurf_ehc, ndepth)?;

        let layer_vec_fields = [
            &self.soil_storecap_roof,
            &self.soil_storecap_wall,
            &self.state_limit_roof,
            &self.state_limit_wall,
            &self.wet_thresh_roof,
            &self.wet_thresh_wall,
            &self.tin_roof,
            &self.tin_wall,
        ];
        for field in layer_vec_fields {
            if field.len() != nlayer {
                return Err(BridgeError::BadState);
            }
        }
        if self.tin_surf.len() != nsurf_ehc {
            return Err(BridgeError::BadState);
        }

        let layer_mat_fields = [
            &self.k_roof,
            &self.k_wall,
            &self.cp_roof,
            &self.cp_wall,
            &self.dz_roof,
            &self.dz_wall,
        ];
        for field in layer_mat_fields {
            if field.len() != layer_mat_len {
                return Err(BridgeError::BadState);
            }
        }
        for field in [&self.k_surf, &self.cp_surf, &self.dz_surf] {
            if field.len() != surf_mat_len {
                return Err(BridgeError::BadState);
            }
        }

        Ok(())
    }

    pub fn from_flat_with_dims(
        flat: &[f64],
        nlayer: usize,
        ndepth: usize,
    ) -> Result<Self, BridgeError> {
        let expected_len = ehc_prm_expected_flat_len(nlayer, ndepth)?;
        validate_flat_len(flat, expected_len)?;

        let layer_vec_len = nlayer;
        let surf_vec_len = surface_len(nlayer);
        let layer_mat_len = matrix_len(nlayer, ndepth)?;
        let surf_mat_len = matrix_len(surf_vec_len, ndepth)?;
        let mut idx = 0_usize;
        let mut take = |count: usize| {
            let out = flat[idx..idx + count].to_vec();
            idx += count;
            out
        };

        let state = Self {
            nlayer,
            ndepth,
            soil_storecap_roof: take(layer_vec_len),
            soil_storecap_wall: take(layer_vec_len),
            state_limit_roof: take(layer_vec_len),
            state_limit_wall: take(layer_vec_len),
            wet_thresh_roof: take(layer_vec_len),
            wet_thresh_wall: take(layer_vec_len),
            tin_roof: take(layer_vec_len),
            tin_wall: take(layer_vec_len),
            tin_surf: take(surf_vec_len),
            k_roof: take(layer_mat_len),
            k_wall: take(layer_mat_len),
            k_surf: take(surf_mat_len),
            cp_roof: take(layer_mat_len),
            cp_wall: take(layer_mat_len),
            cp_surf: take(surf_mat_len),
            dz_roof: take(layer_mat_len),
            dz_wall: take(layer_mat_len),
            dz_surf: take(surf_mat_len),
        };

        state.validate_layout()?;
        Ok(state)
    }

    pub fn to_flat_checked(&self) -> Result<Vec<f64>, BridgeError> {
        self.validate_layout()?;
        let expected_len = ehc_prm_expected_flat_len(self.nlayer, self.ndepth)?;
        let mut flat = Vec::with_capacity(expected_len);

        flat.extend_from_slice(&self.soil_storecap_roof);
        flat.extend_from_slice(&self.soil_storecap_wall);
        flat.extend_from_slice(&self.state_limit_roof);
        flat.extend_from_slice(&self.state_limit_wall);
        flat.extend_from_slice(&self.wet_thresh_roof);
        flat.extend_from_slice(&self.wet_thresh_wall);
        flat.extend_from_slice(&self.tin_roof);
        flat.extend_from_slice(&self.tin_wall);
        flat.extend_from_slice(&self.tin_surf);

        flat.extend_from_slice(&self.k_roof);
        flat.extend_from_slice(&self.k_wall);
        flat.extend_from_slice(&self.k_surf);
        flat.extend_from_slice(&self.cp_roof);
        flat.extend_from_slice(&self.cp_wall);
        flat.extend_from_slice(&self.cp_surf);
        flat.extend_from_slice(&self.dz_roof);
        flat.extend_from_slice(&self.dz_wall);
        flat.extend_from_slice(&self.dz_surf);

        Ok(flat)
    }

    pub fn to_flat(&self) -> Vec<f64> {
        self.to_flat_checked()
            .expect("EhcPrm has inconsistent dynamic dimensions")
    }
}

pub fn ehc_prm_schema() -> Result<(usize, usize, usize), BridgeError> {
    let mut n_flat = -1_i32;
    let mut nlayer = -1_i32;
    let mut ndepth = -1_i32;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_ehc_prm_len(
            &mut n_flat as *mut i32,
            &mut nlayer as *mut i32,
            &mut ndepth as *mut i32,
            &mut err as *mut i32,
        );
    }

    if err != ffi::SUEWS_CAPI_OK || n_flat < 0 || nlayer < 0 || ndepth < 0 {
        return Err(BridgeError::from_code(err));
    }

    Ok((n_flat as usize, nlayer as usize, ndepth as usize))
}

pub fn ehc_prm_schema_version_runtime() -> Result<u32, BridgeError> {
    let mut schema_version = -1_i32;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_ehc_prm_schema_version(&mut schema_version as *mut i32, &mut err as *mut i32);
    }

    if err != ffi::SUEWS_CAPI_OK || schema_version < 0 {
        return Err(BridgeError::from_code(err));
    }

    Ok(schema_version as u32)
}

pub fn ehc_prm_to_map(state: &EhcPrm) -> BTreeMap<String, f64> {
    let names = ehc_prm_field_names_with_dims(state.nlayer, state.ndepth);
    let values = state.to_flat();
    names.into_iter().zip(values).collect()
}

pub fn ehc_prm_from_ordered_values(values: &[f64]) -> Result<EhcPrm, BridgeError> {
    let (_, nlayer, ndepth) = ehc_prm_schema()?;
    EhcPrm::from_flat_with_dims(values, nlayer, ndepth)
}

pub fn ehc_prm_default_from_fortran() -> Result<EhcPrm, BridgeError> {
    let (n_flat, nlayer, ndepth) = ehc_prm_schema()?;
    let mut flat = vec![0.0_f64; n_flat];
    let mut nlayer_runtime = -1_i32;
    let mut ndepth_runtime = -1_i32;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_ehc_prm_default(
            flat.as_mut_ptr(),
            n_flat as i32,
            &mut nlayer_runtime as *mut i32,
            &mut ndepth_runtime as *mut i32,
            &mut err as *mut i32,
        );
    }

    if err != ffi::SUEWS_CAPI_OK || nlayer_runtime < 0 || ndepth_runtime < 0 {
        return Err(BridgeError::from_code(err));
    }

    if nlayer_runtime as usize != nlayer || ndepth_runtime as usize != ndepth {
        return Err(BridgeError::BadState);
    }

    EhcPrm::from_flat_with_dims(&flat, nlayer, ndepth)
}

// contract: C-CODEC
#[cfg(test)]
mod tests {
    use super::*;

    // The Fortran facade and this module must agree on the schema version and
    // the flat length; a version bump or field change on one side only fails here.
    #[test]
    fn fortran_schema_matches_rust_schema() {
        let (flat_len, nlayer, ndepth) = ehc_prm_schema().expect("schema should be available");
        let runtime =
            ehc_prm_schema_version_runtime().expect("runtime schema version should be available");
        assert_eq!(runtime, EHC_PRM_SCHEMA_VERSION);
        assert_eq!(
            flat_len,
            ehc_prm_field_names_with_dims(nlayer, ndepth).len()
        );
    }

    #[test]
    fn schema_matches_expected_dimensions() {
        let (n_flat, nlayer, ndepth) = ehc_prm_schema().expect("schema call should succeed");
        let expected = ehc_prm_expected_flat_len(nlayer, ndepth).expect("expected len should fit");
        assert_eq!(n_flat, expected);
    }

    #[test]
    fn default_state_roundtrip() {
        let state = ehc_prm_default_from_fortran().expect("default state should be available");
        assert_eq!(state, EhcPrm::default());

        let state2 = EhcPrm::from_flat_with_dims(&state.to_flat(), state.nlayer, state.ndepth)
            .expect("flat roundtrip should succeed");
        assert_eq!(state, state2);
    }

    #[test]
    fn to_map_keys_every_flat_value_under_its_own_name() {
        let nlayer = 2;
        let ndepth = 3;
        let n_flat = ehc_prm_expected_flat_len(nlayer, ndepth).expect("layout length should fit");
        let flat: Vec<f64> = (0..n_flat).map(|i| i as f64 + 0.5).collect();
        let state =
            EhcPrm::from_flat_with_dims(&flat, nlayer, ndepth).expect("EHC layout should decode");

        let map = ehc_prm_to_map(&state);
        let names = ehc_prm_field_names_with_dims(nlayer, ndepth);
        assert_eq!(map.len(), n_flat);
        for (name, value) in names.iter().zip(&flat) {
            assert_eq!(map.get(name), Some(value), "{name}");
        }
        assert_eq!(
            map.get("k_roof_02_03"),
            Some(&state.k_roof[nlayer * ndepth - 1])
        );
        assert_eq!(map.get("tin_surf_07"), Some(&state.tin_surf[NSURF - 1]));
    }

    #[test]
    fn mixed_layer_surface_layout_uses_nlayer_and_nsurf() {
        let nlayer = 3;
        let ndepth = 2;
        let expected = 8 * nlayer + NSURF + 6 * nlayer * ndepth + 3 * NSURF * ndepth;
        assert_eq!(
            ehc_prm_expected_flat_len(nlayer, ndepth).expect("layout length should fit"),
            expected
        );

        let flat: Vec<f64> = (0..expected).map(|i| i as f64).collect();
        let state = EhcPrm::from_flat_with_dims(&flat, nlayer, ndepth)
            .expect("mixed EHC layout should decode");

        assert_eq!(state.nlayer, nlayer);
        assert_eq!(state.ndepth, ndepth);
        assert_eq!(state.tin_roof.len(), nlayer);
        assert_eq!(state.tin_wall.len(), nlayer);
        assert_eq!(state.tin_surf.len(), NSURF);
        assert_eq!(state.cp_roof.len(), nlayer * ndepth);
        assert_eq!(state.cp_wall.len(), nlayer * ndepth);
        assert_eq!(state.cp_surf.len(), NSURF * ndepth);

        let names = ehc_prm_field_names_with_dims(nlayer, ndepth);
        assert_eq!(names.len(), expected);
        assert!(names.contains(&"cp_roof_03_02".to_string()));
        assert!(names.contains(&"cp_wall_03_02".to_string()));
        assert!(names.contains(&"cp_surf_07_02".to_string()));
        assert!(!names.contains(&"cp_roof_07_01".to_string()));
    }

    #[test]
    fn zero_layer_layout_keeps_empty_surface_contract() {
        let nlayer = 0;
        let ndepth = 5;

        assert_eq!(
            ehc_prm_expected_flat_len(nlayer, ndepth).expect("zero-layer layout should fit"),
            0
        );

        let state = EhcPrm::from_flat_with_dims(&[], nlayer, ndepth)
            .expect("zero-layer EHC layout should decode as the empty/default contract");
        assert_eq!(state.tin_surf.len(), 0);
        assert_eq!(state.cp_surf.len(), 0);
    }
}
