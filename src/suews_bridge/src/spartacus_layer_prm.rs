use crate::codec::validate_flat_len;
use crate::error::BridgeError;
use crate::ffi;
use std::collections::BTreeMap;

pub const SPARTACUS_LAYER_PRM_SCHEMA_VERSION: u32 = 2;

const SPARTACUS_LAYER_VEC_FIELDS: [&str; 9] = [
    "building_frac",
    "building_scale",
    "veg_frac",
    "veg_scale",
    "veg_ext",
    "alb_roof",
    "emis_roof",
    "alb_wall",
    "emis_wall",
];

const SPARTACUS_LAYER_MAT_FIELDS: [&str; 2] = ["roof_albedo_dir_mult_fact", "wall_specular_frac"];

#[derive(Debug, Clone, PartialEq, Default)]
pub struct SpartacusLayerPrm {
    pub nlayer: usize,
    pub nspec: usize,
    pub building_frac: Vec<f64>,
    pub building_scale: Vec<f64>,
    pub veg_frac: Vec<f64>,
    pub veg_scale: Vec<f64>,
    pub veg_ext: Vec<f64>,
    pub alb_roof: Vec<f64>,
    pub emis_roof: Vec<f64>,
    pub alb_wall: Vec<f64>,
    pub emis_wall: Vec<f64>,
    pub roof_albedo_dir_mult_fact: Vec<f64>,
    pub wall_specular_frac: Vec<f64>,
}

fn matrix_len(nspec: usize, nlayer: usize) -> Result<usize, BridgeError> {
    nspec.checked_mul(nlayer).ok_or(BridgeError::BadState)
}

pub fn spartacus_layer_prm_expected_flat_len(
    nlayer: usize,
    nspec: usize,
) -> Result<usize, BridgeError> {
    let vec_len = SPARTACUS_LAYER_VEC_FIELDS
        .len()
        .checked_mul(nlayer)
        .ok_or(BridgeError::BadState)?;
    let mat_len = SPARTACUS_LAYER_MAT_FIELDS
        .len()
        .checked_mul(matrix_len(nspec, nlayer)?)
        .ok_or(BridgeError::BadState)?;
    vec_len.checked_add(mat_len).ok_or(BridgeError::BadState)
}

pub fn spartacus_layer_prm_field_names_with_dims(nlayer: usize, nspec: usize) -> Vec<String> {
    let mut names = Vec::new();

    for field in SPARTACUS_LAYER_VEC_FIELDS {
        for layer in 0..nlayer {
            names.push(format!("{field}_{:02}", layer + 1));
        }
    }

    for field in SPARTACUS_LAYER_MAT_FIELDS {
        for spec in 0..nspec {
            for layer in 0..nlayer {
                names.push(format!("{field}_{:02}_{:02}", spec + 1, layer + 1));
            }
        }
    }

    names
}

impl SpartacusLayerPrm {
    fn validate_layout(&self) -> Result<(), BridgeError> {
        let nlayer = self.nlayer;
        let nspec = self.nspec;
        let nmat = matrix_len(nspec, nlayer)?;

        let vec_fields = [
            &self.building_frac,
            &self.building_scale,
            &self.veg_frac,
            &self.veg_scale,
            &self.veg_ext,
            &self.alb_roof,
            &self.emis_roof,
            &self.alb_wall,
            &self.emis_wall,
        ];

        for field in vec_fields {
            if field.len() != nlayer {
                return Err(BridgeError::BadState);
            }
        }

        let mat_fields = [&self.roof_albedo_dir_mult_fact, &self.wall_specular_frac];
        for field in mat_fields {
            if field.len() != nmat {
                return Err(BridgeError::BadState);
            }
        }

        Ok(())
    }

    pub fn from_flat_with_dims(
        flat: &[f64],
        nlayer: usize,
        nspec: usize,
    ) -> Result<Self, BridgeError> {
        let expected = spartacus_layer_prm_expected_flat_len(nlayer, nspec)?;
        validate_flat_len(flat, expected)?;

        let vec_len = nlayer;
        let mat_len = matrix_len(nspec, nlayer)?;
        let mut idx = 0_usize;
        let mut take = |count: usize| {
            let out = flat[idx..idx + count].to_vec();
            idx += count;
            out
        };

        let state = Self {
            nlayer,
            nspec,
            building_frac: take(vec_len),
            building_scale: take(vec_len),
            veg_frac: take(vec_len),
            veg_scale: take(vec_len),
            veg_ext: take(vec_len),
            alb_roof: take(vec_len),
            emis_roof: take(vec_len),
            alb_wall: take(vec_len),
            emis_wall: take(vec_len),
            roof_albedo_dir_mult_fact: take(mat_len),
            wall_specular_frac: take(mat_len),
        };

        state.validate_layout()?;
        Ok(state)
    }

    pub fn to_flat_checked(&self) -> Result<Vec<f64>, BridgeError> {
        self.validate_layout()?;
        let expected = spartacus_layer_prm_expected_flat_len(self.nlayer, self.nspec)?;
        let mut flat = Vec::with_capacity(expected);

        flat.extend_from_slice(&self.building_frac);
        flat.extend_from_slice(&self.building_scale);
        flat.extend_from_slice(&self.veg_frac);
        flat.extend_from_slice(&self.veg_scale);
        flat.extend_from_slice(&self.veg_ext);
        flat.extend_from_slice(&self.alb_roof);
        flat.extend_from_slice(&self.emis_roof);
        flat.extend_from_slice(&self.alb_wall);
        flat.extend_from_slice(&self.emis_wall);
        flat.extend_from_slice(&self.roof_albedo_dir_mult_fact);
        flat.extend_from_slice(&self.wall_specular_frac);

        Ok(flat)
    }

    pub fn to_flat(&self) -> Vec<f64> {
        self.to_flat_checked()
            .expect("SpartacusLayerPrm has inconsistent dynamic dimensions")
    }
}

pub fn spartacus_layer_prm_schema() -> Result<(usize, usize, usize), BridgeError> {
    let mut n_flat = -1_i32;
    let mut nlayer = -1_i32;
    let mut nspec = -1_i32;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_spartacus_layer_prm_len(
            &mut n_flat as *mut i32,
            &mut nlayer as *mut i32,
            &mut nspec as *mut i32,
            &mut err as *mut i32,
        );
    }

    if err != ffi::SUEWS_CAPI_OK || n_flat < 0 || nlayer < 0 || nspec < 0 {
        return Err(BridgeError::from_code(err));
    }

    Ok((n_flat as usize, nlayer as usize, nspec as usize))
}

pub fn spartacus_layer_prm_schema_version_runtime() -> Result<u32, BridgeError> {
    let mut schema_version = -1_i32;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_spartacus_layer_prm_schema_version(
            &mut schema_version as *mut i32,
            &mut err as *mut i32,
        );
    }

    if err != ffi::SUEWS_CAPI_OK || schema_version < 0 {
        return Err(BridgeError::from_code(err));
    }

    Ok(schema_version as u32)
}

/// Return Fortran's compile-time spectral band count (`module_ctrl_const_allocate::nspec`).
pub fn spartacus_layer_prm_compile_nspec() -> Result<usize, BridgeError> {
    let mut compile_nspec = -1_i32;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_spartacus_layer_prm_compile_nspec(
            &mut compile_nspec as *mut i32,
            &mut err as *mut i32,
        );
    }

    if err != ffi::SUEWS_CAPI_OK {
        return Err(BridgeError::from_code(err));
    }
    if compile_nspec <= 0 {
        return Err(BridgeError::BadState);
    }

    Ok(compile_nspec as usize)
}

pub fn spartacus_layer_prm_to_map(state: &SpartacusLayerPrm) -> BTreeMap<String, f64> {
    let names = spartacus_layer_prm_field_names_with_dims(state.nlayer, state.nspec);
    let values = state.to_flat();
    names.into_iter().zip(values).collect()
}

pub fn spartacus_layer_prm_from_ordered_values(
    values: &[f64],
) -> Result<SpartacusLayerPrm, BridgeError> {
    let (_, nlayer, nspec) = spartacus_layer_prm_schema()?;
    SpartacusLayerPrm::from_flat_with_dims(values, nlayer, nspec)
}

pub fn spartacus_layer_prm_default_from_fortran() -> Result<SpartacusLayerPrm, BridgeError> {
    let (n_flat, nlayer, nspec) = spartacus_layer_prm_schema()?;
    let mut flat = vec![0.0_f64; n_flat];
    let mut nlayer_runtime = -1_i32;
    let mut nspec_runtime = -1_i32;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_spartacus_layer_prm_default(
            flat.as_mut_ptr(),
            n_flat as i32,
            &mut nlayer_runtime as *mut i32,
            &mut nspec_runtime as *mut i32,
            &mut err as *mut i32,
        );
    }

    if err != ffi::SUEWS_CAPI_OK || nlayer_runtime < 0 || nspec_runtime < 0 {
        return Err(BridgeError::from_code(err));
    }

    if nlayer_runtime as usize != nlayer || nspec_runtime as usize != nspec {
        return Err(BridgeError::BadState);
    }

    SpartacusLayerPrm::from_flat_with_dims(&flat, nlayer, nspec)
}

// contract: C-CODEC
#[cfg(test)]
mod tests {
    use super::*;

    // The Fortran facade and this module must agree on the schema version and
    // the flat length; a version bump or field change on one side only fails here.
    #[test]
    fn fortran_schema_matches_rust_schema() {
        let (flat_len, nlayer, nspec) =
            spartacus_layer_prm_schema().expect("schema should be available");
        let runtime = spartacus_layer_prm_schema_version_runtime()
            .expect("runtime schema version should be available");
        assert_eq!(runtime, SPARTACUS_LAYER_PRM_SCHEMA_VERSION);
        assert_eq!(
            flat_len,
            spartacus_layer_prm_field_names_with_dims(nlayer, nspec).len()
        );
    }

    #[test]
    fn schema_matches_expected_dimensions() {
        let (n_flat, nlayer, nspec) =
            spartacus_layer_prm_schema().expect("schema call should succeed");
        let expected =
            spartacus_layer_prm_expected_flat_len(nlayer, nspec).expect("expected len should fit");
        assert_eq!(n_flat, expected);
    }

    #[test]
    fn default_state_roundtrip() {
        let state =
            spartacus_layer_prm_default_from_fortran().expect("default state should be available");
        assert_eq!(state, SpartacusLayerPrm::default());

        let state2 =
            SpartacusLayerPrm::from_flat_with_dims(&state.to_flat(), state.nlayer, state.nspec)
                .expect("flat roundtrip should succeed");
        assert_eq!(state, state2);
    }

    #[test]
    fn to_map_keys_every_flat_value_under_its_own_name() {
        let nlayer = 3;
        let nspec = 2;
        let n_flat =
            spartacus_layer_prm_expected_flat_len(nlayer, nspec).expect("layout length should fit");
        let flat: Vec<f64> = (0..n_flat).map(|i| i as f64 + 0.5).collect();
        let state = SpartacusLayerPrm::from_flat_with_dims(&flat, nlayer, nspec)
            .expect("SPARTACUS layer layout should decode");

        let map = spartacus_layer_prm_to_map(&state);
        let names = spartacus_layer_prm_field_names_with_dims(nlayer, nspec);
        assert_eq!(map.len(), n_flat);
        for (name, value) in names.iter().zip(&flat) {
            assert_eq!(map.get(name), Some(value), "{name}");
        }
        assert_eq!(map.get("emis_wall_03"), Some(&state.emis_wall[nlayer - 1]));
        assert_eq!(
            map.get("wall_specular_frac_02_03"),
            Some(&state.wall_specular_frac[nspec * nlayer - 1])
        );
    }

    #[test]
    fn compile_nspec_is_positive_and_matches_fortran() {
        let nspec = spartacus_layer_prm_compile_nspec()
            .expect("Fortran compile-time nspec query should succeed");
        assert!(nspec > 0, "compile-time nspec must be positive");
        assert_eq!(
            nspec, 1,
            "Fortran module_ctrl_const_allocate::nspec is expected to be 1"
        );
    }
}
