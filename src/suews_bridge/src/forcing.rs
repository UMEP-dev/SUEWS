use crate::codec::PayloadDims;
use crate::error::BridgeError;
use crate::ffi;

pub const SUEWS_FORCING_SCHEMA_VERSION: u32 = 2;
pub const SUEWS_FORCING_TS5_FIELD: &str = "ts5mindata_ir";

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SuewsForcingSchema {
    pub schema_version: u32,
    pub flat_len: usize,
    pub base_flat_len: usize,
    pub ts5mindata_ir_len: usize,
    pub field_names: Vec<String>,
    pub allocatable_dims: PayloadDims,
}

pub const BASELINE_FORCING_COLUMNS: &[&str] = &[
    "iy", "id", "it", "imin", "tair", "rh", "u", "pres", "kdown", "rain",
];
// Rust-side mirror of supy._load.LANDCOVER_SUFFIXES. No Rust code references
// it directly, but the gh#1372 cross-language guard
// (test/data_model/test_forcing_validation.py::test_python_rust_whitelist_parity)
// parses this source file as text and asserts the two whitelists stay in sync,
// so clippy's dead_code lint is a false positive here.
#[allow(dead_code)]
const LANDCOVER_SUFFIXES: &[&str] = &[
    "paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water",
];
const LAI_LANDCOVER_SUFFIXES: &[&str] = &["evetr", "dectr", "grass"];
// External water use (wuh) is accepted on every surface, so its suffix
// whitelist mirrors the full LANDCOVER_SUFFIXES set. Kept as a separate
// named const (referenced by the WUH var below) so the gh#1372
// cross-language parity guard can assert it against
// supy._load.WUH_LANDCOVER_SUFFIXES.
const WU_LANDCOVER_SUFFIXES: &[&str] = &[
    "paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water",
];

pub struct PerLandcoverVar {
    pub prefix: &'static str,
    pub allowed_suffixes: &'static [&'static str],
}

static LAI: PerLandcoverVar = PerLandcoverVar {
    prefix: "lai",
    allowed_suffixes: LAI_LANDCOVER_SUFFIXES,
};

static WUH: PerLandcoverVar = PerLandcoverVar {
    prefix: "wuh",
    allowed_suffixes: WU_LANDCOVER_SUFFIXES,
};

pub static PER_LANDCOVER_FORCING_VARS: &[&PerLandcoverVar] = &[
    &LAI,
    &WUH,
];

/// Instantaneous: Forcing columns interpolated as instantaneous point values (linear).
/// Average: Forcing columns interpolated as period averages (shift by -tstep_in/2, then linear).
/// Sum: Forcing columns interpolated as period sums (proportional redistribution).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InterpKind {
    Instantaneous,
    Average,
    Sum,
}

pub struct FieldDescriptor {
    pub field: SuewsField,
    pub interp: InterpKind,
    pub csv_names: &'static [&'static str],
    pub required: bool,
}

macro_rules! suews_fields {
    ($(($field:ident, $index:expr, [$($csv:expr),+], $interp:expr, $required:expr)),* $(,)?) => {
        #[repr(usize)]
        #[derive(Debug, Clone, Copy, PartialEq, Eq)]
        pub enum SuewsField {
            $($field = $index),*
        }

        impl SuewsField {
            /// Column of this field in the forcing block passed to the driver.
            pub const fn index(self) -> usize {
                self as usize
            }
            pub const fn name(self) -> &'static str {
                match self {
                    $(Self::$field => stringify!($field)),*
                }
            }
        }

        pub const FIELD_DESCRIPTORS: &[FieldDescriptor] = &[
            $(
                FieldDescriptor {
                    field: SuewsField::$field,
                    csv_names: &[$($csv),+],
                    interp: $interp,
                    required: $required,
                },
            )*
        ];

        pub const SUEWS_FORCING_BASE_FLAT_LEN: usize = {
            let mut n = 0;
            $(let _ = stringify!($field); n += 1;)*
            n
        };
    }
}

suews_fields! {
    (qn1_obs, 4, ["qn1_obs", "qn"], InterpKind::Average, false),
    (qh, 5, ["qh"], InterpKind::Average, false),
    (qe, 6, ["qe"], InterpKind::Average, false),
    (qs_obs, 7, ["qs_obs", "qs"], InterpKind::Average, false),
    (qf_obs, 8, ["qf_obs", "qf"], InterpKind::Average, false),

    (u, 9, ["u"], InterpKind::Instantaneous, true),
    (rh, 10, ["rh"], InterpKind::Instantaneous, true),

    (temp_c, 11, ["temp_c", "tair"], InterpKind::Instantaneous, true),

    (pres, 12, ["pres"], InterpKind::Instantaneous, true),

    (rain, 13, ["rain"], InterpKind::Sum, true),

    (kdown, 14, ["kdown"], InterpKind::Average, true),

    (snowfrac, 15, ["snowfrac", "snow"], InterpKind::Instantaneous, false),

    (ldown, 16, ["ldown"], InterpKind::Average, false),

    (fcld, 17, ["fcld"], InterpKind::Instantaneous, false),

    (wu_mm, 18, ["wu_mm", "wuh"], InterpKind::Sum, false),

    (xsmd, 19, ["sm"], InterpKind::Instantaneous, false),

    (lai_evetr, 20, ["lai_evetr"], InterpKind::Instantaneous, false),
    (lai_dectr, 21, ["lai_dectr"], InterpKind::Instantaneous, false),
    (lai_grass, 22, ["lai_grass"], InterpKind::Instantaneous, false),

    (wu_mm_paved, 23, ["wu_mm_paved", "wuh_paved"], InterpKind::Sum, false),
    (wu_mm_bldgs, 24, ["wu_mm_bldgs", "wuh_bldgs"], InterpKind::Sum, false),
    (wu_mm_evetr, 25, ["wu_mm_evetr", "wuh_evetr"], InterpKind::Sum, false),
    (wu_mm_dectr, 26, ["wu_mm_dectr", "wuh_dectr"], InterpKind::Sum, false),
    (wu_mm_grass, 27, ["wu_mm_grass", "wuh_grass"], InterpKind::Sum, false),
    (wu_mm_bsoil, 28, ["wu_mm_bsoil", "wuh_bsoil"], InterpKind::Sum, false),
    (wu_mm_water, 29, ["wu_mm_water", "wuh_water"], InterpKind::Sum, false),

    (kdiff, 30, ["kdiff"], InterpKind::Average, false),
    (kdir, 31, ["kdir"], InterpKind::Average, false),

    // (tair_av_5d, 1, ["tair_av_5d"], InterpKind::Instantaneous),
}

pub fn descriptor_by_index(index: usize) -> Option<&'static FieldDescriptor> {
    FIELD_DESCRIPTORS
        .iter()
        .find(|d| d.field.index() == index)
}

pub fn suews_forcing_schema() -> Result<(usize, usize), BridgeError> {
    let mut n_flat = -1_i32;
    let mut ts5mindata_ir_len = -1_i32;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_forcing_len(
            &mut n_flat as *mut i32,
            &mut ts5mindata_ir_len as *mut i32,
            &mut err as *mut i32,
        );
    }

    if err != ffi::SUEWS_CAPI_OK {
        return Err(BridgeError::from_code(err));
    }
    if n_flat < 0 || ts5mindata_ir_len < 0 {
        return Err(BridgeError::BadState);
    }

    Ok((n_flat as usize, ts5mindata_ir_len as usize))
}

pub fn suews_forcing_schema_info() -> Result<SuewsForcingSchema, BridgeError> {
    let (flat_len, ts5mindata_ir_len) = suews_forcing_schema()?;
    let schema_version_runtime = suews_forcing_schema_version_runtime()?;
    let field_names = suews_forcing_field_names_with_ts_len(ts5mindata_ir_len);

    let mut allocatable_dims = PayloadDims::new();
    allocatable_dims.insert(SUEWS_FORCING_TS5_FIELD.to_string(), vec![ts5mindata_ir_len]);

    let expected_flat_len = SUEWS_FORCING_BASE_FLAT_LEN + ts5mindata_ir_len;

    if schema_version_runtime != SUEWS_FORCING_SCHEMA_VERSION {
        return Err(BridgeError::BadState);
    }

    if flat_len != expected_flat_len {
        return Err(BridgeError::BadState);
    }

    if field_names.len() != expected_flat_len {
        return Err(BridgeError::BadState);
    }

    Ok(SuewsForcingSchema {
        schema_version: SUEWS_FORCING_SCHEMA_VERSION,
        flat_len,
        base_flat_len: SUEWS_FORCING_BASE_FLAT_LEN,
        ts5mindata_ir_len,
        field_names,
        allocatable_dims,
    })
}

pub fn suews_forcing_schema_version_runtime() -> Result<u32, BridgeError> {
    let mut schema_version = -1_i32;
    let mut err = -1_i32;

    unsafe {
        ffi::suews_forcing_schema_version(&mut schema_version as *mut i32, &mut err as *mut i32);
    }

    if err != ffi::SUEWS_CAPI_OK || schema_version < 0 {
        return Err(BridgeError::from_code(err));
    }

    Ok(schema_version as u32)
}

pub fn suews_forcing_field_names_with_ts_len(ts5mindata_ir_len: usize) -> Vec<String> {
    let mut names: Vec<String> = FIELD_DESCRIPTORS
        .iter()
        .map(|d| d.field.name().to_string())
        .collect();

    for idx in 0..ts5mindata_ir_len {
        names.push(format!("ts5mindata_ir_{}", idx + 1));
    }

    names
}

// contract: C-CODEC, C-FORCING
#[cfg(test)]
mod tests {
    use super::*;

    // The Fortran facade and this module must agree on the schema version and
    // the flat length; a version bump or field change on one side only fails here.
    #[test]
    fn fortran_schema_matches_rust_schema() {
        suews_forcing_schema_info()
            .expect("Fortran schema version and length should match the Rust schema");
    }

    #[test]
    fn schema_matches_expected_dimensions() {
        let (flat_len, ts5mindata_ir_len) =
            suews_forcing_schema().expect("schema call should succeed");
        // The base layout carries no 5-minute radiation series.
        assert_eq!(
            (flat_len, ts5mindata_ir_len),
            (SUEWS_FORCING_BASE_FLAT_LEN, 0)
        );
    }
}
