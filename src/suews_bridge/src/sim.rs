use crate::anthro_emis_prm::anthro_emis_prm_from_ordered_values;
use crate::anthroemis::anthroemis_state_from_ordered_values;
use crate::atm::atm_state_from_ordered_values;
use crate::building_archetype_prm::building_archetype_prm_from_ordered_values;
use crate::checkpoint::suews_checkpoint_from_json;
use crate::conductance::conductance_prm_from_ordered_values;
use crate::config::SuewsConfig;
use crate::core::{ohm_state_from_ordered_values, SURFACE_NAMES};
use crate::ehc_prm::{ehc_prm_from_ordered_values, EhcPrm};
use crate::error::BridgeError;
use crate::ffi;
use crate::flag::flag_state_from_ordered_values;
use crate::forcing_io::validate_forcing_block_for_emissions;
use crate::heat_state::HeatState;
use crate::hydro_state::HydroState;
use crate::irrigation_prm::irrigation_prm_from_ordered_values;
use crate::lc_bldg_prm::lc_bldg_prm_from_ordered_values;
use crate::lc_bsoil_prm::lc_bsoil_prm_from_ordered_values;
use crate::lc_dectr_prm::lc_dectr_prm_from_ordered_values;
use crate::lc_evetr_prm::lc_evetr_prm_from_ordered_values;
use crate::lc_grass_prm::lc_grass_prm_from_ordered_values;
use crate::lc_paved_prm::lc_paved_prm_from_ordered_values;
use crate::lc_water_prm::lc_water_prm_from_ordered_values;
use crate::lumps::lumps_prm_from_ordered_values;
use crate::nhood::nhood_state_from_ordered_values;
use crate::option_codes::{is_dyohm, StebbsMethod, StorageHeatMethod};
use crate::phenology::phenology_state_from_ordered_values;
use crate::roughness::roughness_state_from_ordered_values;
use crate::snow::snow_state_from_ordered_values;
use crate::snow_prm::snow_prm_from_ordered_values;
use crate::solar::solar_state_from_ordered_values;
use crate::spartacus_layer_prm::{spartacus_layer_prm_from_ordered_values, SpartacusLayerPrm};
use crate::spartacus_prm::SpartacusPrm;
use crate::stebbs_prm::stebbs_prm_from_ordered_values;
use crate::stebbs_state::{stebbs_state_expected_flat_len, StebbsState};
use crate::suews_site::SuewsSite;
use crate::suews_state::SuewsState;
use crate::surf_store::surf_store_prm_from_ordered_values;
use crate::timer::{SuewsTimer, SUEWS_TIMER_FLAT_LEN};
use crate::yaml_config::{ehc_is_on, field_named_in, load_run_config_from_str, RunConfig};
use std::ffi::CStr;
use std::marker::PhantomData;
use std::os::raw::c_char;
use std::ptr::NonNull;

pub const MET_FORCING_COLS: usize = 32;
const BUILDING_SURFACE_INDEX: usize = 1;

// Per-group output column counts (including 5-column datetime prefix).
// Auto-generated from Fortran ncolumnsDataOut* constants in suews_ctrl_const.f95.
include!(concat!(env!("OUT_DIR"), "/output_cols.rs"));

/// Total columns across all 11 output groups (concatenated flat buffer).
pub const OUTPUT_ALL_COLS: usize = OUTPUT_SUEWS_COLS
    + OUTPUT_SNOW_COLS
    + OUTPUT_BEERS_COLS
    + OUTPUT_ESTM_COLS
    + OUTPUT_EHC_COLS
    + OUTPUT_DAILYSTATE_COLS
    + OUTPUT_RSL_COLS
    + OUTPUT_DEBUG_COLS
    + OUTPUT_SPARTACUS_COLS
    + OUTPUT_STEBBS_COLS
    + OUTPUT_NHOOD_COLS;

/// Datetime columns that prefix every output group in the legacy flat layout.
pub const OUTPUT_DATETIME_COLS: usize = 5;

/// Data columns across all output groups, excluding the per-group datetime
/// prefixes: the column count of the table SuPy builds (gh#1849).
pub const OUTPUT_DATA_COLS: usize =
    OUTPUT_ALL_COLS - OUTPUT_DATETIME_COLS * OUTPUT_GROUP_LAYOUT.len();

/// Ordered list of (group_name, column_count) for all output groups.
/// Order matches the Fortran concatenation layout.
pub const OUTPUT_GROUP_LAYOUT: &[(&str, usize)] = &[
    ("SUEWS", OUTPUT_SUEWS_COLS),
    ("snow", OUTPUT_SNOW_COLS),
    ("BEERS", OUTPUT_BEERS_COLS),
    ("ESTM", OUTPUT_ESTM_COLS),
    ("EHC", OUTPUT_EHC_COLS),
    ("DailyState", OUTPUT_DAILYSTATE_COLS),
    ("RSL", OUTPUT_RSL_COLS),
    ("debug", OUTPUT_DEBUG_COLS),
    ("SPARTACUS", OUTPUT_SPARTACUS_COLS),
    ("STEBBS", OUTPUT_STEBBS_COLS),
    ("NHood", OUTPUT_NHOOD_COLS),
];

const SITE_MEMBER_COUNT: usize = 18;
const STATE_MEMBER_COUNT: usize = 13;

const SITE_MEMBER_SPARTACUS: usize = 0;
const SITE_MEMBER_LUMPS: usize = 1;
const SITE_MEMBER_EHC: usize = 2;
const SITE_MEMBER_SPARTACUS_LAYER: usize = 3;
const SITE_MEMBER_SURF_STORE: usize = 4;
const SITE_MEMBER_IRRIGATION: usize = 5;
const SITE_MEMBER_ANTHROEMIS: usize = 6;
const SITE_MEMBER_SNOW: usize = 7;
const SITE_MEMBER_CONDUCTANCE: usize = 8;
const SITE_MEMBER_LC_PAVED: usize = 9;
const SITE_MEMBER_LC_BLDG: usize = 10;
const SITE_MEMBER_LC_DECTR: usize = 11;
const SITE_MEMBER_LC_EVETR: usize = 12;
const SITE_MEMBER_LC_GRASS: usize = 13;
const SITE_MEMBER_LC_BSOIL: usize = 14;
const SITE_MEMBER_LC_WATER: usize = 15;
const SITE_MEMBER_BUILDING_ARCHTYPE: usize = 16;
const SITE_MEMBER_STEBBS: usize = 17;

const STATE_MEMBER_ERROR_STATE: usize = 0;
const STATE_MEMBER_FLAG_STATE: usize = 1;
const STATE_MEMBER_ANTHROEMIS_STATE: usize = 2;
const STATE_MEMBER_OHM_STATE: usize = 3;
const STATE_MEMBER_SOLAR_STATE: usize = 4;
const STATE_MEMBER_ATM_STATE: usize = 5;
const STATE_MEMBER_PHENOLOGY_STATE: usize = 6;
const STATE_MEMBER_SNOW_STATE: usize = 7;
const STATE_MEMBER_HYDRO_STATE: usize = 8;
const STATE_MEMBER_HEAT_STATE: usize = 9;
const STATE_MEMBER_ROUGHNESS_STATE: usize = 10;
const STATE_MEMBER_STEBBS_STATE: usize = 11;
const STATE_MEMBER_NHOOD_STATE: usize = 12;
/// Length of the site-scalars buffer; must equal `SUEWS_CAPI_SITE_SCALARS_LEN`
/// in `c_api/driver.f95`. This pair is separate from the per-type `*_LEN`
/// constants; the Fortran side rejects a buffer of any other length with
/// `SUEWS_CAPI_BAD_BUFFER`.
pub const SUEWS_CAPI_SITE_SCALARS_LEN: usize = 23;

/// Site-level scalars that the driver passes to Fortran as one fixed buffer
/// (`encode_site_scalars` here, `unpack_site_scalars` in `c_api/driver.f95`),
/// outside the bridged `SuewsSite` member types.
///
/// Unlike the bridged types, the defaults below are Rust's own and are all
/// zero (except `gridiv`). The YAML reader
/// (`yaml_config::apply_site_scalar_overrides`) requires finite coordinates,
/// altitude, time zone, site area and measurement height. Other legacy reads
/// still overwrite only the keys they find. SuPy's data model supplies the
/// resolved values and owns their defaults. These Rust-side zeros are
/// legacy: under the bridge's pass-through rule (`yaml_config.rs` module
/// docs) a site scalar the kernel needs must come from the YAML or the run
/// stops; do not rely on, or add to, these defaults.
///
/// Adding a field: append it here, in `Default`, in `encode_site_scalars`
/// (its index), in `unpack_site_scalars` (same index), and raise both
/// `SUEWS_CAPI_SITE_SCALARS_LEN` constants.
#[derive(Debug, Clone, PartialEq)]
pub struct SiteScalars {
    pub lat: f64,
    pub lon: f64,
    pub alt: f64,
    pub timezone: f64,
    pub surfacearea: f64,
    pub z: f64,
    pub z0m_in: f64,
    pub zdm_in: f64,
    pub pipecapacity: f64,
    pub runofftowater: f64,
    pub co2_point_source: f64,
    pub flowchange: f64,
    pub n_buildings: f64,
    pub h_std: f64,
    pub lambda_c: f64,
    pub sfr_surf: [f64; 7],
    pub gridiv: i32,
}

impl Default for SiteScalars {
    fn default() -> Self {
        Self {
            lat: 0.0,
            lon: 0.0,
            alt: 0.0,
            timezone: 0.0,
            surfacearea: 0.0,
            z: 0.0,
            z0m_in: 0.0,
            zdm_in: 0.0,
            pipecapacity: 0.0,
            runofftowater: 0.0,
            co2_point_source: 0.0,
            flowchange: 0.0,
            n_buildings: 0.0,
            h_std: 0.0,
            lambda_c: 0.0,
            sfr_surf: [0.0; 7],
            gridiv: 1,
        }
    }
}

#[derive(Debug, Clone)]
pub struct SimulationInput {
    pub timer: SuewsTimer,
    pub config: SuewsConfig,
    pub site: SuewsSite,
    pub site_scalars: SiteScalars,
    pub state: SuewsState,
    pub forcing_block: Vec<f64>,
    pub len_sim: usize,
    pub nlayer: i32,
    pub ndepth: i32,
}

#[derive(Debug, Clone)]
pub struct SimulationOutput {
    pub timer: SuewsTimer,
    pub state: SuewsState,
    pub output_block: Vec<f64>,
    pub warnings: KernelWarnings,
}

/// A column-major table the kernel writes output into (gh#1849).
///
/// Element `(r, c)` lives `c * ld + r` elements after the first. With
/// `ld == nrows` the table is a whole Fortran-ordered array; with a larger
/// `ld` it is a row block of a taller one, for example one grid's rows of an
/// output table that several grids share. Row blocks of one array interleave
/// in memory, so the table is held as a raw pointer rather than a slice:
/// two blocks never form overlapping Rust references.
pub struct OutputMatrix<'a> {
    ptr: NonNull<f64>,
    nrows: usize,
    ncols: usize,
    ld: usize,
    _memory: PhantomData<&'a mut [f64]>,
}

impl<'a> OutputMatrix<'a> {
    /// Use all of `data` as a contiguous `(nrows, ncols)` column-major table.
    pub fn from_slice(
        data: &'a mut [f64],
        nrows: usize,
        ncols: usize,
    ) -> Result<Self, BridgeError> {
        if nrows.checked_mul(ncols) != Some(data.len()) {
            return Err(simulation_error(format!(
                "output buffer of {} values cannot hold a {nrows} x {ncols} table",
                data.len()
            )));
        }
        Ok(Self {
            ptr: NonNull::from(data).cast(),
            nrows,
            ncols,
            ld: nrows,
            _memory: PhantomData,
        })
    }

    /// Use the `(nrows, ncols)` table at `ptr` whose columns start `ld`
    /// elements apart.
    ///
    /// # Safety
    ///
    /// `ld >= nrows`, and for all of `'a` every element `c * ld + r` with
    /// `r < nrows` and `c < ncols` must be valid for reads and writes through
    /// `ptr` and accessed by nothing else: no reference, and no other
    /// `OutputMatrix`. Elements between the rows of the table (other rows of
    /// the same array) are never touched, so they may belong to another table.
    pub unsafe fn from_raw_parts(ptr: NonNull<f64>, nrows: usize, ncols: usize, ld: usize) -> Self {
        debug_assert!(ld >= nrows, "leading dimension shorter than the table");
        Self {
            ptr,
            nrows,
            ncols,
            ld,
            _memory: PhantomData,
        }
    }

    /// Number of elements from the first one to the last one inclusive,
    /// `(ncols - 1) * ld + nrows`, or `None` on overflow.
    fn reach(&self) -> Option<usize> {
        match self.ncols {
            0 => Some(0),
            ncols => (ncols - 1).checked_mul(self.ld)?.checked_add(self.nrows),
        }
    }
}

// SAFETY: an `OutputMatrix` is the only accessor of its elements (see
// `from_raw_parts`; `from_slice` holds the exclusive borrow), so moving it to
// another thread, as a parallel multi-grid run does, cannot cause a data race.
unsafe impl Send for OutputMatrix<'_> {}

/// Caller-owned destination the kernel writes its output into (gh#1849), so
/// a caller can lend the memory of Fortran-ordered arrays and use it as the
/// final output table without a copy.
pub struct OutputBuffers<'a> {
    /// Data columns of all output groups, shape `(len_sim, OUTPUT_DATA_COLS)`.
    pub data: OutputMatrix<'a>,
    /// Datetime prefix shared by the groups, shape `(len_sim, OUTPUT_DATETIME_COLS)`.
    pub datetime: OutputMatrix<'a>,
}

/// Everything a run returns apart from the output written to [`OutputBuffers`].
#[derive(Debug, Clone)]
pub struct SimulationResult {
    pub timer: SuewsTimer,
    pub state: SuewsState,
    pub warnings: KernelWarnings,
}

/// Maximum number of per-grid warning records fetched from one kernel call.
/// Matches `MAX_WARNING_LOG` in the Fortran `error_state` type.
pub const KERNEL_WARNING_MAX: usize = 512;
/// Fixed record width for one `location: message` warning text (bytes,
/// including the NUL terminator). Fortran stores 64 + 256 characters.
pub const KERNEL_WARNING_TEXT_LEN: usize = 384;

/// One non-fatal warning raised inside the Fortran kernel (GH#1737).
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct KernelWarning {
    pub iy: i32,
    pub id: i32,
    pub it: i32,
    pub imin: i32,
    pub location: String,
    pub message: String,
}

/// All warnings raised during one kernel call for one grid.
///
/// `total` counts every report the kernel received, including those beyond
/// the in-kernel log cap, so `total > entries.len()` signals a capped log.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct KernelWarnings {
    pub total: usize,
    pub entries: Vec<KernelWarning>,
}

fn decode_kernel_warnings(
    total: i32,
    stored: i32,
    timer: &[i32],
    text: &[c_char],
    text_len: usize,
) -> KernelWarnings {
    let stored = usize::try_from(stored).unwrap_or(0);
    let n = stored
        .min(timer.len() / 4)
        .min(text.len().checked_div(text_len).unwrap_or(0));
    let mut entries = Vec::with_capacity(n);
    for i in 0..n {
        let record = &text[i * text_len..(i + 1) * text_len];
        let bytes: Vec<u8> = record.iter().map(|&ch| ch as u8).collect();
        let nul = bytes.iter().position(|&b| b == 0).unwrap_or(bytes.len());
        let joined = String::from_utf8_lossy(&bytes[..nul]).trim().to_string();
        let (location, message) = match joined.split_once(": ") {
            Some((loc, msg)) => (loc.trim().to_string(), msg.trim().to_string()),
            None => (String::new(), joined),
        };
        entries.push(KernelWarning {
            iy: timer[4 * i],
            id: timer[4 * i + 1],
            it: timer[4 * i + 2],
            imin: timer[4 * i + 3],
            location,
            message,
        });
    }
    KernelWarnings {
        total: usize::try_from(total).unwrap_or(0).max(entries.len()),
        entries,
    }
}

/// Test-only access to the production diagnostic decoder for the native witness.
#[cfg(feature = "capi-observer")]
pub fn observe_kernel_warnings(
    total: i32,
    stored: i32,
    timer: &[i32],
    text: &[c_char],
    text_len: usize,
) -> KernelWarnings {
    decode_kernel_warnings(total, stored, timer, text, text_len)
}

#[derive(Debug, Clone)]
struct MemberBuffers {
    flat: Vec<f64>,
    toc: Vec<i32>,
}

impl MemberBuffers {
    fn new(member_count: usize) -> Self {
        Self {
            flat: Vec::new(),
            toc: vec![0_i32; member_count * 2],
        }
    }

    fn push_member(&mut self, member_idx: usize, values: &[f64]) -> Result<(), BridgeError> {
        let toc_base = member_idx.checked_mul(2).ok_or(BridgeError::BadState)?;
        if toc_base + 1 >= self.toc.len() {
            return Err(BridgeError::BadState);
        }

        let offset = i32_len(self.flat.len(), "member offset")?;
        let len = i32_len(values.len(), "member length")?;
        self.toc[toc_base] = offset;
        self.toc[toc_base + 1] = len;
        self.flat.extend_from_slice(values);
        Ok(())
    }
}

/// The reach of an output table (see [`OutputMatrix::reach`]) as the
/// 64-bit count the C API takes.
fn reach_i64(table: &OutputMatrix<'_>, label: &str) -> Result<i64, BridgeError> {
    table
        .reach()
        .and_then(|reach| i64::try_from(reach).ok())
        .ok_or_else(|| simulation_error(format!("{label} table extent overflows")))
}

fn i32_len(value: usize, label: &str) -> Result<i32, BridgeError> {
    i32::try_from(value).map_err(|_| BridgeError::SimulationError {
        code: -1,
        message: format!("{label} exceeds i32 range"),
    })
}

fn member_slice<'a>(
    flat: &'a [f64],
    toc: &[i32],
    member_idx: usize,
) -> Result<&'a [f64], BridgeError> {
    let toc_base = member_idx.checked_mul(2).ok_or(BridgeError::BadState)?;
    if toc_base + 1 >= toc.len() {
        return Err(BridgeError::BadBuffer);
    }

    let offset = usize::try_from(toc[toc_base]).map_err(|_| BridgeError::BadBuffer)?;
    let len = usize::try_from(toc[toc_base + 1]).map_err(|_| BridgeError::BadBuffer)?;
    let end = offset.checked_add(len).ok_or(BridgeError::BadBuffer)?;
    if end > flat.len() {
        return Err(BridgeError::BadBuffer);
    }

    Ok(&flat[offset..end])
}

fn encode_site_members(site: &SuewsSite) -> Result<MemberBuffers, BridgeError> {
    let mut out = MemberBuffers::new(SITE_MEMBER_COUNT);
    out.push_member(SITE_MEMBER_SPARTACUS, &site.spartacus.to_flat())?;
    out.push_member(SITE_MEMBER_LUMPS, &site.lumps.to_flat())?;
    out.push_member(SITE_MEMBER_EHC, &site.ehc.to_flat())?;
    out.push_member(SITE_MEMBER_SPARTACUS_LAYER, &site.spartacus_layer.to_flat())?;
    out.push_member(SITE_MEMBER_SURF_STORE, &site.surf_store.to_flat())?;
    out.push_member(SITE_MEMBER_IRRIGATION, &site.irrigation.to_flat())?;
    out.push_member(SITE_MEMBER_ANTHROEMIS, &site.anthroemis.to_flat())?;
    out.push_member(SITE_MEMBER_SNOW, &site.snow.to_flat())?;
    out.push_member(SITE_MEMBER_CONDUCTANCE, &site.conductance.to_flat())?;
    out.push_member(SITE_MEMBER_LC_PAVED, &site.lc_paved.to_flat())?;
    out.push_member(SITE_MEMBER_LC_BLDG, &site.lc_bldg.to_flat())?;
    out.push_member(SITE_MEMBER_LC_DECTR, &site.lc_dectr.to_flat())?;
    out.push_member(SITE_MEMBER_LC_EVETR, &site.lc_evetr.to_flat())?;
    out.push_member(SITE_MEMBER_LC_GRASS, &site.lc_grass.to_flat())?;
    out.push_member(SITE_MEMBER_LC_BSOIL, &site.lc_bsoil.to_flat())?;
    out.push_member(SITE_MEMBER_LC_WATER, &site.lc_water.to_flat())?;
    out.push_member(
        SITE_MEMBER_BUILDING_ARCHTYPE,
        &site.building_archtype.to_flat(),
    )?;
    out.push_member(SITE_MEMBER_STEBBS, &site.stebbs.to_flat())?;
    Ok(out)
}

fn encode_state_members(state: &SuewsState) -> Result<MemberBuffers, BridgeError> {
    let mut out = MemberBuffers::new(STATE_MEMBER_COUNT);
    // ErrorState contains text/log payloads and is transported separately via sim error outputs.
    out.push_member(STATE_MEMBER_ERROR_STATE, &[])?;
    out.push_member(STATE_MEMBER_FLAG_STATE, &state.flag_state.to_flat())?;
    out.push_member(
        STATE_MEMBER_ANTHROEMIS_STATE,
        &state.anthroemis_state.to_flat(),
    )?;
    out.push_member(STATE_MEMBER_OHM_STATE, &state.ohm_state.to_flat())?;
    out.push_member(STATE_MEMBER_SOLAR_STATE, &state.solar_state.to_flat())?;
    out.push_member(STATE_MEMBER_ATM_STATE, &state.atm_state.to_flat())?;
    out.push_member(
        STATE_MEMBER_PHENOLOGY_STATE,
        &state.phenology_state.to_flat(),
    )?;
    out.push_member(STATE_MEMBER_SNOW_STATE, &state.snow_state.to_flat())?;
    out.push_member(STATE_MEMBER_HYDRO_STATE, &state.hydro_state.to_flat())?;
    out.push_member(STATE_MEMBER_HEAT_STATE, &state.heat_state.to_flat())?;
    out.push_member(
        STATE_MEMBER_ROUGHNESS_STATE,
        &state.roughness_state.to_flat(),
    )?;
    let stebbs_flat = state.stebbs_state.to_flat_checked()?;
    out.push_member(STATE_MEMBER_STEBBS_STATE, &stebbs_flat)?;
    out.push_member(STATE_MEMBER_NHOOD_STATE, &state.nhood_state.to_flat())?;
    Ok(out)
}

fn encode_site_scalars(site_scalars: &SiteScalars) -> [f64; SUEWS_CAPI_SITE_SCALARS_LEN] {
    let mut out = [0.0_f64; SUEWS_CAPI_SITE_SCALARS_LEN];
    out[0] = site_scalars.lat;
    out[1] = site_scalars.lon;
    out[2] = site_scalars.alt;
    out[3] = site_scalars.timezone;
    out[4] = site_scalars.surfacearea;
    out[5] = site_scalars.z;
    out[6] = site_scalars.z0m_in;
    out[7] = site_scalars.zdm_in;
    out[8] = site_scalars.pipecapacity;
    out[9] = site_scalars.runofftowater;
    out[10] = site_scalars.co2_point_source;
    out[11] = site_scalars.flowchange;
    out[12] = site_scalars.n_buildings;
    out[13] = site_scalars.h_std;
    out[14] = site_scalars.lambda_c;
    out[15..22].copy_from_slice(&site_scalars.sfr_surf);
    out[22] = f64::from(site_scalars.gridiv);
    out
}

/// Test-only helper exposing the real `SiteScalars` flat encoder to the C-API field observer.
#[cfg(feature = "capi-observer")]
pub fn encode_site_scalars_flat(site_scalars: &SiteScalars) -> Vec<f64> {
    encode_site_scalars(site_scalars).to_vec()
}

/// Test-only helper exposing the real `SuewsSite` TOC encoder to the C-API field observer.
#[cfg(feature = "capi-observer")]
pub fn encode_site_members_flat(site: &SuewsSite) -> Result<(Vec<f64>, Vec<i32>), BridgeError> {
    let buf = encode_site_members(site)?;
    Ok((buf.flat, buf.toc))
}

/// Test-only helper exposing the real `SuewsState` TOC encoder to the C-API field observer.
#[cfg(feature = "capi-observer")]
pub fn encode_state_members_flat(state: &SuewsState) -> Result<(Vec<f64>, Vec<i32>), BridgeError> {
    let buf = encode_state_members(state)?;
    Ok((buf.flat, buf.toc))
}

/// Decode the aggregate return buffer using the same member offsets as the input state.
pub fn decode_state_members(
    state_template: &SuewsState,
    state_flat: &[f64],
    state_toc: &[i32],
    nlayer: usize,
    ndepth: usize,
    stebbs_bldg_nlayer: usize,
) -> Result<SuewsState, BridgeError> {
    let flag_state = flag_state_from_ordered_values(member_slice(
        state_flat,
        state_toc,
        STATE_MEMBER_FLAG_STATE,
    )?)?;
    let anthroemis_state = anthroemis_state_from_ordered_values(member_slice(
        state_flat,
        state_toc,
        STATE_MEMBER_ANTHROEMIS_STATE,
    )?)?;
    let ohm_state = ohm_state_from_ordered_values(member_slice(
        state_flat,
        state_toc,
        STATE_MEMBER_OHM_STATE,
    )?)?;
    let solar_state = solar_state_from_ordered_values(member_slice(
        state_flat,
        state_toc,
        STATE_MEMBER_SOLAR_STATE,
    )?)?;
    let atm_state = atm_state_from_ordered_values(member_slice(
        state_flat,
        state_toc,
        STATE_MEMBER_ATM_STATE,
    )?)?;
    let phenology_state = phenology_state_from_ordered_values(member_slice(
        state_flat,
        state_toc,
        STATE_MEMBER_PHENOLOGY_STATE,
    )?)?;
    let snow_state = snow_state_from_ordered_values(member_slice(
        state_flat,
        state_toc,
        STATE_MEMBER_SNOW_STATE,
    )?)?;
    let hydro_alloc_lens = [nlayer, nlayer, nlayer, nlayer, nlayer, nlayer];
    let hydro_state = HydroState::from_flat_with_lens(
        member_slice(state_flat, state_toc, STATE_MEMBER_HYDRO_STATE)?,
        hydro_alloc_lens,
    )?;
    let heat_state = HeatState::from_flat_with_dims(
        member_slice(state_flat, state_toc, STATE_MEMBER_HEAT_STATE)?,
        nlayer,
        ndepth,
    )?;
    let roughness_state = roughness_state_from_ordered_values(member_slice(
        state_flat,
        state_toc,
        STATE_MEMBER_ROUGHNESS_STATE,
    )?)?;
    let stebbs_state = StebbsState::from_flat_with_bldg_nlayer(
        member_slice(state_flat, state_toc, STATE_MEMBER_STEBBS_STATE)?,
        stebbs_bldg_nlayer,
    )?;
    let nhood_state = nhood_state_from_ordered_values(member_slice(
        state_flat,
        state_toc,
        STATE_MEMBER_NHOOD_STATE,
    )?)?;

    Ok(SuewsState {
        error_state: state_template.error_state.clone(),
        flag_state,
        anthroemis_state,
        ohm_state,
        solar_state,
        atm_state,
        phenology_state,
        snow_state,
        hydro_state,
        heat_state,
        roughness_state,
        stebbs_state,
        nhood_state,
    })
}

fn validate_site_codec(
    site_flat: &[f64],
    site_toc: &[i32],
    nlayer: i32,
    ndepth: i32,
) -> Result<(), BridgeError> {
    let nlayer_usize = usize::try_from(nlayer).map_err(|_| BridgeError::BadBuffer)?;

    let spartacus_slice = member_slice(site_flat, site_toc, SITE_MEMBER_SPARTACUS)?;
    let legacy_spartacus_len = 14usize
        .checked_add(nlayer_usize + 1)
        .ok_or(BridgeError::BadBuffer)?;
    let v2_spartacus_len = 16usize
        .checked_add(nlayer_usize + 1)
        .ok_or(BridgeError::BadBuffer)?;
    let spartacus = if spartacus_slice.len() == 14 {
        SpartacusPrm::from_legacy_flat_with_height_len(spartacus_slice, 0)?
    } else if spartacus_slice.len() == legacy_spartacus_len {
        SpartacusPrm::from_legacy_flat_with_height_len(spartacus_slice, nlayer_usize + 1)?
    } else if spartacus_slice.len() == 16 {
        SpartacusPrm::from_v2_flat_with_height_len(spartacus_slice, 0)?
    } else if spartacus_slice.len() == v2_spartacus_len {
        SpartacusPrm::from_v2_flat_with_height_len(spartacus_slice, nlayer_usize + 1)?
    } else {
        SpartacusPrm::from_flat_with_height_len(spartacus_slice, nlayer_usize + 1)?
    };
    let lumps =
        lumps_prm_from_ordered_values(member_slice(site_flat, site_toc, SITE_MEMBER_LUMPS)?)?;
    let ehc_slice = member_slice(site_flat, site_toc, SITE_MEMBER_EHC)?;
    let ehc = if ehc_slice.is_empty() {
        ehc_prm_from_ordered_values(ehc_slice)?
    } else {
        EhcPrm::from_flat_with_dims(ehc_slice, nlayer_usize, ndepth as usize)?
    };
    let spartacus_layer_slice = member_slice(site_flat, site_toc, SITE_MEMBER_SPARTACUS_LAYER)?;
    let spartacus_layer = if spartacus_layer_slice.is_empty() {
        spartacus_layer_prm_from_ordered_values(spartacus_layer_slice)?
    } else {
        let base_len = 9usize
            .checked_mul(nlayer_usize)
            .ok_or(BridgeError::BadBuffer)?;
        if spartacus_layer_slice.len() < base_len {
            return Err(BridgeError::BadBuffer);
        }
        let remainder = spartacus_layer_slice.len() - base_len;
        let denom = 2usize
            .checked_mul(nlayer_usize)
            .ok_or(BridgeError::BadBuffer)?;
        if denom == 0 || remainder % denom != 0 {
            return Err(BridgeError::BadBuffer);
        }
        let nspec = remainder / denom;
        SpartacusLayerPrm::from_flat_with_dims(spartacus_layer_slice, nlayer_usize, nspec)?
    };
    let surf_store = surf_store_prm_from_ordered_values(member_slice(
        site_flat,
        site_toc,
        SITE_MEMBER_SURF_STORE,
    )?)?;
    let irrigation = irrigation_prm_from_ordered_values(member_slice(
        site_flat,
        site_toc,
        SITE_MEMBER_IRRIGATION,
    )?)?;
    let anthroemis = anthro_emis_prm_from_ordered_values(member_slice(
        site_flat,
        site_toc,
        SITE_MEMBER_ANTHROEMIS,
    )?)?;
    let snow = snow_prm_from_ordered_values(member_slice(site_flat, site_toc, SITE_MEMBER_SNOW)?)?;
    let conductance = conductance_prm_from_ordered_values(member_slice(
        site_flat,
        site_toc,
        SITE_MEMBER_CONDUCTANCE,
    )?)?;
    let lc_paved =
        lc_paved_prm_from_ordered_values(member_slice(site_flat, site_toc, SITE_MEMBER_LC_PAVED)?)?;
    let lc_bldg =
        lc_bldg_prm_from_ordered_values(member_slice(site_flat, site_toc, SITE_MEMBER_LC_BLDG)?)?;
    let lc_dectr =
        lc_dectr_prm_from_ordered_values(member_slice(site_flat, site_toc, SITE_MEMBER_LC_DECTR)?)?;
    let lc_evetr =
        lc_evetr_prm_from_ordered_values(member_slice(site_flat, site_toc, SITE_MEMBER_LC_EVETR)?)?;
    let lc_grass =
        lc_grass_prm_from_ordered_values(member_slice(site_flat, site_toc, SITE_MEMBER_LC_GRASS)?)?;
    let lc_bsoil =
        lc_bsoil_prm_from_ordered_values(member_slice(site_flat, site_toc, SITE_MEMBER_LC_BSOIL)?)?;
    let lc_water =
        lc_water_prm_from_ordered_values(member_slice(site_flat, site_toc, SITE_MEMBER_LC_WATER)?)?;
    let building_archtype = building_archetype_prm_from_ordered_values(member_slice(
        site_flat,
        site_toc,
        SITE_MEMBER_BUILDING_ARCHTYPE,
    )?)?;
    let stebbs =
        stebbs_prm_from_ordered_values(member_slice(site_flat, site_toc, SITE_MEMBER_STEBBS)?)?;

    let _ = SuewsSite {
        spartacus,
        lumps,
        ehc,
        spartacus_layer,
        surf_store,
        irrigation,
        anthroemis,
        snow,
        conductance,
        lc_paved,
        lc_bldg,
        lc_dectr,
        lc_evetr,
        lc_grass,
        lc_bsoil,
        lc_water,
        building_archtype,
        stebbs,
    };

    Ok(())
}

fn simulation_error(message: impl Into<String>) -> BridgeError {
    BridgeError::SimulationError {
        code: -1,
        message: message.into(),
    }
}

/// An error about the configuration alone, so that a checkpoint preflight does
/// not take it for a saved state that does not fit.
fn config_refused(source: BridgeError, field: Option<String>) -> BridgeError {
    BridgeError::ConfigRefused {
        source: Box::new(source),
        field,
    }
}

fn parse_time_cell(value: f64, label: &str) -> Result<i32, BridgeError> {
    if !value.is_finite() {
        return Err(simulation_error(format!("forcing `{label}` is not finite")));
    }
    let rounded = value.round();
    if (rounded - value).abs() > 1.0e-9 || rounded < i32::MIN as f64 || rounded > i32::MAX as f64 {
        return Err(simulation_error(format!(
            "forcing `{label}` is not an integer-compatible value"
        )));
    }
    Ok(rounded as i32)
}

fn is_leap_year(year: i32) -> bool {
    (year % 4 == 0 && year % 100 != 0) || year % 400 == 0
}

fn day_of_year_to_month(year: i32, day_of_year: i32) -> Result<i32, BridgeError> {
    if day_of_year <= 0 {
        return Err(simulation_error(format!(
            "forcing `id` must be positive, got {day_of_year}"
        )));
    }

    let month_days_common = [31_i32, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31];
    let month_days_leap = [31_i32, 29, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31];
    let month_days = if is_leap_year(year) {
        &month_days_leap
    } else {
        &month_days_common
    };

    let mut remaining = day_of_year;
    for (idx, days) in month_days.iter().enumerate() {
        if remaining <= *days {
            return Ok((idx + 1) as i32);
        }
        remaining -= *days;
    }

    Err(simulation_error(format!(
        "forcing `id`={day_of_year} is out of range for year {year}"
    )))
}

/// Reject a resumed state whose EHC initial temperatures are not finite when
/// the configuration selects EHC (storage heat method 5), which reads the
/// first `ndepth` entries of each surface and of the `nlayer` roofs and
/// walls. A run under another method carries an unread `null` initial
/// temperature as NaN into its returned checkpoint (the heat state is packed
/// unconditionally), and the checks on `initial_states` at load do not cover
/// a resume, because the checkpoint state replaces it. Without this check
/// such a checkpoint, continued under method 5, would hand NaN to the kernel.
fn validate_checkpoint_ehc_temperatures(run_cfg: &RunConfig) -> Result<(), BridgeError> {
    if !ehc_is_on(run_cfg.config.storage_heat_method) {
        return Ok(());
    }
    let ndepth = usize::try_from(run_cfg.ndepth).unwrap_or(0);
    let nlayer = usize::try_from(run_cfg.nlayer).unwrap_or(0);
    let heat = &run_cfg.state.heat_state;
    // The checkpoint's heat-state arrays are laid out by the layer and depth
    // counts it was written with; reading them by this configuration's counts
    // would check the wrong entries and misname them, and the kernel would
    // unpack them shifted.
    if (heat.nlayer, heat.ndepth) != (nlayer, ndepth) {
        return Err(simulation_error(format!(
            "checkpoint heat state has nlayer = {}, ndepth = {}, but the configuration has \
             nlayer = {nlayer}, ndepth = {ndepth}; storage heat method 5 (EHC) reads the \
             checkpoint's initial temperatures by the configuration's layout, so the two \
             must match",
            heat.nlayer, heat.ndepth,
        )));
    }
    if ndepth == 0 {
        return Ok(());
    }
    let checks: [(&str, &[f64], usize); 3] = [
        ("temp_surf", &heat.temp_surf, SURFACE_NAMES.len()),
        ("temp_roof", &heat.temp_roof, nlayer),
        ("temp_wall", &heat.temp_wall, nlayer),
    ];
    for (field, values, rows) in checks {
        let Some((index, value)) = values
            .iter()
            .take(rows * ndepth)
            .enumerate()
            .find(|(_, value)| !value.is_finite())
        else {
            continue;
        };
        let row = index / ndepth;
        let owner = match field {
            "temp_surf" => SURFACE_NAMES[row].to_string(),
            "temp_roof" => format!("roof {}", row + 1),
            _ => format!("wall {}", row + 1),
        };
        return Err(simulation_error(format!(
            "checkpoint `heat_state.{field}[{index}]` ({owner}, depth {}) is {value}; storage \
             heat method 5 (EHC) reads this initial temperature, so it must be finite. The \
             checkpoint was likely written by a run whose options did not read it",
            index % ndepth + 1,
        )));
    }
    Ok(())
}

/// Reject an active-STEBBS checkpoint whose `stebbs_bldg_init` or
/// `buildings(:)` dimensions are incompatible with the resumed configuration
/// (`BR-06`).
fn validate_checkpoint_stebbs_state(run_cfg: &RunConfig) -> Result<(), BridgeError> {
    if !matches!(
        StebbsMethod::try_from(run_cfg.config.stebbs_method),
        Ok(StebbsMethod::Default | StebbsMethod::Provided)
    ) {
        return Ok(());
    }
    let nlayer = usize::try_from(run_cfg.nlayer).unwrap_or(0);
    let stebbs = &run_cfg.state.stebbs_state;
    if run_cfg.state.flag_state.stebbs_bldg_init != 0 && stebbs.buildings.is_empty() {
        return Err(simulation_error(format!(
            "checkpoint has stebbs_bldg_init = {} but omits STEBBS_STATE%buildings(:) state; \
             regenerate the checkpoint with stebbs_state schema version {}",
            run_cfg.state.flag_state.stebbs_bldg_init,
            crate::stebbs_state::STEBBS_STATE_SCHEMA_VERSION,
        )));
    }
    if !stebbs.buildings.is_empty() && stebbs.bldg_nlayer != nlayer {
        return Err(simulation_error(format!(
            "checkpoint stebbs_state has bldg_nlayer = {}, but the configuration has \
             nlayer = {nlayer}; STEBBS buildings(:)%Textwall_C/Textroof_C layer counts \
             must match",
            stebbs.bldg_nlayer,
        )));
    }
    Ok(())
}

/// Reject a checkpoint written with another number of vertical layers.
///
/// Every storage heat method carries the roof and wall members of the heat and
/// hydrology states, so the kernel cannot unpack them under another layer
/// count. The EHC and STEBBS checks above say which inputs they read.
fn validate_checkpoint_layer_count(run_cfg: &RunConfig) -> Result<(), BridgeError> {
    let nlayer = usize::try_from(run_cfg.nlayer).unwrap_or(0);
    let saved = run_cfg.state.heat_state.nlayer;
    if saved != nlayer {
        return Err(simulation_error(format!(
            "checkpoint was written with nlayer = {saved}, but the configuration runs with \
             nlayer = {nlayer}; a run can continue only with the same number of vertical \
             layers"
        )));
    }
    Ok(())
}

/// Reads the configuration only, so every error here is a `ConfigRefused`.
/// The document holds one site, hence `sites[0]` in the field paths.
fn validate_dyohm_material_inputs(run_cfg: &RunConfig) -> Result<(), BridgeError> {
    let storage_heat_method = run_cfg.config.storage_heat_method;
    if !is_dyohm(storage_heat_method) {
        return Ok(());
    }

    if storage_heat_method == StorageHeatMethod::Stebbs.as_i32()
        && !matches!(run_cfg.config.net_radiation_method, 1001..=1003)
    {
        return Err(config_refused(
            simulation_error(format!(
                "STEBBS storage heat (method 7) requires SPARTACUS-Surface net radiation (1001, 1002, or 1003); got {}",
                run_cfg.config.net_radiation_method
            )),
            None,
        ));
    }

    let ndepth = usize::try_from(run_cfg.ndepth)
        .ok()
        .filter(|&value| value > 0)
        .ok_or_else(|| {
            config_refused(
                simulation_error("DyOHM requires a positive material-layer count"),
                None,
            )
        })?;

    // Methods 6 and 8 calculate building DyOHM coefficients, whose
    // parameterisation uses the building surface-to-plan-area ratio.
    if matches!(
        StorageHeatMethod::try_from(storage_heat_method),
        Ok(StorageHeatMethod::Dyohm | StorageHeatMethod::DyohmBuilding)
    ) {
        let lambda_c = run_cfg.site_scalars.lambda_c;
        if !lambda_c.is_finite() || lambda_c <= 0.0 {
            return Err(config_refused(
                simulation_error(format!(
                    "invalid site scalar for building DyOHM: lambda_c={lambda_c}"
                )),
                Some("sites[0].properties.lambda_c".into()),
            ));
        }
    }

    for (surf_idx, &surface_name) in SURFACE_NAMES.iter().enumerate() {
        let material_is_used = match StorageHeatMethod::try_from(storage_heat_method) {
            // Full DyOHM uses every SUEWS surface. STEBBS owns the building
            // storage heat and temperatures in method 7, so only non-building
            // surfaces use DyOHM materials. Building-only DyOHM uses buildings.
            Ok(StorageHeatMethod::Dyohm) => true,
            Ok(StorageHeatMethod::Stebbs) => surf_idx != BUILDING_SURFACE_INDEX,
            Ok(StorageHeatMethod::DyohmBuilding) => surf_idx == BUILDING_SURFACE_INDEX,
            _ => false,
        };
        if !material_is_used {
            continue;
        }

        let offset = surf_idx.checked_mul(ndepth).ok_or_else(|| {
            config_refused(
                simulation_error("DyOHM material-layer offset overflow"),
                None,
            )
        })?;
        let dz = run_cfg.site.ehc.dz_surf.get(offset).copied().unwrap_or(0.0);
        let cp = run_cfg.site.ehc.cp_surf.get(offset).copied().unwrap_or(0.0);
        let k = run_cfg.site.ehc.k_surf.get(offset).copied().unwrap_or(0.0);
        let bad_layer = [("dz", dz), ("rho_cp", cp), ("k", k)]
            .into_iter()
            .find(|(_, value)| !value.is_finite() || *value <= 0.0);
        if let Some((name, _)) = bad_layer {
            let surface_name = if surf_idx == BUILDING_SURFACE_INDEX {
                "bldgs"
            } else {
                surface_name
            };
            return Err(config_refused(
                simulation_error(format!(
                    "invalid outermost material layer for DyOHM surface `{surface_name}`: dz={dz}, rho_cp={cp}, k={k}"
                )),
                Some(format!(
                    "sites[0].properties.land_cover.{surface_name}.thermal_layers.{name}"
                )),
            ));
        }
    }

    Ok(())
}

pub fn run_from_config_str_and_forcing(
    config_yaml: &str,
    forcing_block: Vec<f64>,
    len_sim: usize,
) -> Result<(Vec<f64>, SuewsState, SuewsTimer, usize, KernelWarnings), BridgeError> {
    let sim_out = run_simulation(prepare_fresh_input(config_yaml, forcing_block, len_sim)?)?;
    Ok((
        sim_out.output_block,
        sim_out.state,
        sim_out.timer,
        len_sim,
        sim_out.warnings,
    ))
}

/// Like [`run_from_config_str_and_forcing`] but writes the output into
/// caller-owned buffers instead of returning the legacy flat block.
pub fn run_from_config_str_and_forcing_into(
    config_yaml: &str,
    forcing_block: Vec<f64>,
    len_sim: usize,
    out: OutputBuffers<'_>,
) -> Result<SimulationResult, BridgeError> {
    run_simulation_into(
        prepare_fresh_input(config_yaml, forcing_block, len_sim)?,
        out,
    )
}

/// Build the simulation input for a fresh run from YAML config and forcing.
fn prepare_fresh_input(
    config_yaml: &str,
    forcing_block: Vec<f64>,
    len_sim: usize,
) -> Result<SimulationInput, BridgeError> {
    let mut run_cfg = load_run_config_from_str(config_yaml).map_err(simulation_error)?;

    if len_sim == 0 {
        return Err(simulation_error(
            "forcing block must contain at least one timestep",
        ));
    }

    let expected_forcing_len = len_sim
        .checked_mul(MET_FORCING_COLS)
        .ok_or_else(|| simulation_error("forcing block length overflow"))?;
    if forcing_block.len() != expected_forcing_len {
        return Err(simulation_error(format!(
            "forcing block length mismatch: got {}, expected {}",
            forcing_block.len(),
            expected_forcing_len
        )));
    }

    let first_row = &forcing_block[..MET_FORCING_COLS];
    run_cfg.timer.iy = parse_time_cell(first_row[0], "iy")?;
    run_cfg.timer.id = parse_time_cell(first_row[1], "id")?;
    run_cfg.timer.it = parse_time_cell(first_row[2], "it")?;
    run_cfg.timer.imin = parse_time_cell(first_row[3], "imin")?;
    run_cfg.timer.isec = 0;
    run_cfg.timer.tstep_prev = run_cfg.timer.tstep;
    // Match SUEWS standalone stepping semantics: first physics step uses one
    // full timestep elapsed, avoiding dt_since_start/tstep == 0 in DyOHM.
    run_cfg.timer.dt_since_start = run_cfg.timer.tstep;

    validate_dyohm_material_inputs(&run_cfg)?;

    // The kernel derives the calendar (weekday, month, season, decimal time)
    // from the timer itself (gh#2333); only the day of year is checked here.
    day_of_year_to_month(run_cfg.timer.iy, run_cfg.timer.id)?;

    // Cold-start state initialisation, as in the removed legacy Fortran
    // multi-timestep driver:
    // heatState%temp_surf_dyohm = MetForcingBlock(1,12)  [first-row air temp]
    // heatState%tsfc_surf_dyohm = MetForcingBlock(1,12)
    // ohmState%ws_rav = 2.0
    let first_tair = first_row[11]; // column 12 (1-indexed) = Tair
    for v in run_cfg.state.heat_state.temp_surf_dyohm.iter_mut() {
        *v = first_tair;
    }
    for v in run_cfg.state.heat_state.tsfc_surf_dyohm.iter_mut() {
        *v = first_tair;
    }
    run_cfg.state.ohm_state.ws_rav = 2.0;

    Ok(SimulationInput {
        timer: run_cfg.timer,
        config: run_cfg.config,
        site: run_cfg.site,
        site_scalars: run_cfg.site_scalars,
        state: run_cfg.state,
        forcing_block,
        len_sim,
        nlayer: run_cfg.nlayer,
        ndepth: run_cfg.ndepth,
    })
}

/// Like [`run_from_config_str_and_forcing`] but replaces the config-derived
/// initial state and elapsed timer with a checkpoint decoded from *state_json*.
pub fn run_from_config_str_and_forcing_with_state(
    config_yaml: &str,
    forcing_block: Vec<f64>,
    len_sim: usize,
    state_json: &str,
) -> Result<(Vec<f64>, SuewsState, SuewsTimer, usize, KernelWarnings), BridgeError> {
    let sim_out = run_simulation(prepare_checkpoint_input(
        config_yaml,
        forcing_block,
        len_sim,
        state_json,
    )?)?;
    Ok((
        sim_out.output_block,
        sim_out.state,
        sim_out.timer,
        len_sim,
        sim_out.warnings,
    ))
}

/// Like [`run_from_config_str_and_forcing_with_state`] but writes the output
/// into caller-owned buffers instead of returning the legacy flat block.
pub fn run_from_config_str_and_forcing_with_state_into(
    config_yaml: &str,
    forcing_block: Vec<f64>,
    len_sim: usize,
    state_json: &str,
    out: OutputBuffers<'_>,
) -> Result<SimulationResult, BridgeError> {
    run_simulation_into(
        prepare_checkpoint_input(config_yaml, forcing_block, len_sim, state_json)?,
        out,
    )
}

/// Decode a checkpoint JSON envelope onto *run_cfg* and validate runtime compatibility.
///
/// Enforces the exact preflight checks required before stepping the kernel:
/// checkpoint JSON decoding, timestep equality, DyOHM material inputs, EHC
/// temperature dimensions/finiteness, STEBBS building-state compatibility, and
/// the number of vertical layers.
/// Shared by `prepare_checkpoint_input` and `validate_checkpoint_for_config`.
fn apply_and_validate_checkpoint(
    run_cfg: &mut RunConfig,
    state_json: &str,
) -> Result<i32, BridgeError> {
    let checkpoint = suews_checkpoint_from_json(state_json)?;
    if checkpoint.timer.tstep != run_cfg.timer.tstep {
        return Err(simulation_error(format!(
            "checkpoint timestep {} s does not match configuration timestep {} s",
            checkpoint.timer.tstep, run_cfg.timer.tstep
        )));
    }
    run_cfg.state = checkpoint.state;
    // A saved state owns its envelope profile, even if its elapsed timer was
    // reset externally. The configuration-start option must never replace it.
    run_cfg.config.control_ehc_initial_profile = false;
    // `iter_safe` describes the OHM state type, not the model state: OHM and
    // DyOHM histories must be reset on every inner surface-temperature
    // pass. Checkpoints written before that was fixed carry `iter_safe = true`,
    // which would silently switch the reset off on resume, so the stored flag
    // is ignored here.
    run_cfg.state.ohm_state.iter_safe = false;

    validate_dyohm_material_inputs(run_cfg)?;
    validate_checkpoint_ehc_temperatures(run_cfg)?;
    validate_checkpoint_stebbs_state(run_cfg)?;
    validate_checkpoint_layer_count(run_cfg)?;
    Ok(checkpoint.timer.dt_since_start)
}

/// Validate a checkpoint JSON envelope against a single-grid configuration without stepping.
///
/// A fault of the configuration is a `ConfigRefused`; any other error says that
/// the checkpoint cannot be read or does not fit.
pub fn validate_checkpoint_for_config(
    config_yaml: &str,
    state_json: &str,
) -> Result<(), BridgeError> {
    let mut run_cfg = load_run_config_from_str(config_yaml).map_err(|message| {
        let field = field_named_in(&message).map(str::to_string);
        config_refused(simulation_error(message), field)
    })?;
    apply_and_validate_checkpoint(&mut run_cfg, state_json)?;
    Ok(())
}

/// Build the simulation input for a run continuing from a checkpoint.
fn prepare_checkpoint_input(
    config_yaml: &str,
    forcing_block: Vec<f64>,
    len_sim: usize,
    state_json: &str,
) -> Result<SimulationInput, BridgeError> {
    let mut run_cfg = load_run_config_from_str(config_yaml).map_err(simulation_error)?;

    if len_sim == 0 {
        return Err(simulation_error(
            "forcing block must contain at least one timestep",
        ));
    }

    let expected_forcing_len = len_sim
        .checked_mul(MET_FORCING_COLS)
        .ok_or_else(|| simulation_error("forcing block length overflow"))?;
    if forcing_block.len() != expected_forcing_len {
        return Err(simulation_error(format!(
            "forcing block length mismatch: got {}, expected {}",
            forcing_block.len(),
            expected_forcing_len
        )));
    }

    // Decode state and elapsed timer from the previous chunk's checkpoint and
    // run the shared native compatibility checks (timestep, DyOHM, EHC, STEBBS).
    let dt_since_start = apply_and_validate_checkpoint(&mut run_cfg, state_json)?;

    // Set timer fields from the first forcing row.
    let first_row = &forcing_block[..MET_FORCING_COLS];
    run_cfg.timer.iy = parse_time_cell(first_row[0], "iy")?;
    run_cfg.timer.id = parse_time_cell(first_row[1], "id")?;
    run_cfg.timer.it = parse_time_cell(first_row[2], "it")?;
    run_cfg.timer.imin = parse_time_cell(first_row[3], "imin")?;
    run_cfg.timer.isec = 0;
    run_cfg.timer.tstep_prev = run_cfg.timer.tstep;
    // The elapsed timer carries on, so a resumed step is never treated as the
    // first step of the run, while genuine day boundaries still fire normally
    // (gh#2333).
    run_cfg.timer.dt_since_start = dt_since_start;

    // The kernel derives the calendar (weekday, month, season, decimal time)
    // from the timer itself (gh#2333); only the day of year is checked here.
    day_of_year_to_month(run_cfg.timer.iy, run_cfg.timer.id)?;

    // NOTE: Do NOT override temp_surf_dyohm / tsfc_surf_dyohm / ws_rav
    // here — the injected state already carries correct evolved values.

    Ok(SimulationInput {
        timer: run_cfg.timer,
        config: run_cfg.config,
        site: run_cfg.site,
        site_scalars: run_cfg.site_scalars,
        state: run_cfg.state,
        forcing_block,
        len_sim,
        nlayer: run_cfg.nlayer,
        ndepth: run_cfg.ndepth,
    })
}

/// Run the kernel and return its output as the legacy row-major flat block:
/// `len_sim` rows of `OUTPUT_ALL_COLS`, each group with its datetime prefix.
pub fn run_simulation(input: SimulationInput) -> Result<SimulationOutput, BridgeError> {
    let len_sim = input.len_sim;
    let data_len = output_len(len_sim, OUTPUT_DATA_COLS)?;
    let datetime_len = output_len(len_sim, OUTPUT_DATETIME_COLS)?;
    let mut data = vec![0.0_f64; data_len];
    let mut datetime = vec![0.0_f64; datetime_len];
    let result = run_simulation_into(
        input,
        OutputBuffers {
            data: OutputMatrix::from_slice(&mut data, len_sim, OUTPUT_DATA_COLS)?,
            datetime: OutputMatrix::from_slice(&mut datetime, len_sim, OUTPUT_DATETIME_COLS)?,
        },
    )?;
    Ok(SimulationOutput {
        timer: result.timer,
        state: result.state,
        output_block: interleave_output_block(&data, &datetime, len_sim),
        warnings: result.warnings,
    })
}

fn output_len(len_sim: usize, ncols: usize) -> Result<usize, BridgeError> {
    len_sim
        .checked_mul(ncols)
        .ok_or_else(|| simulation_error("output block length overflow"))
}

/// Rebuild the legacy row-major layout from column-major data and datetime
/// buffers, repeating the datetime prefix in front of every group.
///
/// The kernel never fills the NHood output line, so that group's prefix,
/// -999 when the kernel wrote the full layout itself, now carries the shared
/// timestamp like every other group; its data column is still -999.
fn interleave_output_block(data: &[f64], datetime: &[f64], len_sim: usize) -> Vec<f64> {
    let mut block = Vec::with_capacity(len_sim * OUTPUT_ALL_COLS);
    for row in 0..len_sim {
        let mut data_col = 0;
        for &(_, ncols) in OUTPUT_GROUP_LAYOUT {
            for col in 0..OUTPUT_DATETIME_COLS {
                block.push(datetime[col * len_sim + row]);
            }
            for _ in OUTPUT_DATETIME_COLS..ncols {
                block.push(data[data_col * len_sim + row]);
                data_col += 1;
            }
        }
    }
    block
}

/// Run the kernel, writing its output straight into the caller's buffers.
pub fn run_simulation_into(
    input: SimulationInput,
    out: OutputBuffers<'_>,
) -> Result<SimulationResult, BridgeError> {
    if input.len_sim == 0 {
        return Err(BridgeError::SimulationError {
            code: -1,
            message: "forcing block must contain at least one timestep".to_string(),
        });
    }

    let expected_forcing_len = input.len_sim.checked_mul(MET_FORCING_COLS).ok_or_else(|| {
        BridgeError::SimulationError {
            code: -1,
            message: "forcing block length overflow".to_string(),
        }
    })?;

    if input.forcing_block.len() != expected_forcing_len {
        return Err(BridgeError::SimulationError {
            code: -1,
            message: format!(
                "forcing block length mismatch: got {}, expected {}",
                input.forcing_block.len(),
                expected_forcing_len
            ),
        });
    }

    if input.nlayer <= 0 || input.ndepth <= 0 {
        return Err(BridgeError::SimulationError {
            code: -1,
            message: "nlayer and ndepth must be positive".to_string(),
        });
    }

    validate_forcing_block_for_emissions(
        &input.forcing_block,
        input.len_sim,
        MET_FORCING_COLS,
        input.config.emissions_method,
    )
    .map_err(simulation_error)?;

    let timer_in = input.timer.to_flat();
    let config_in = input.config.to_flat();
    let site_members = encode_site_members(&input.site)?;
    let site_scalars = encode_site_scalars(&input.site_scalars);
    let state_members = encode_state_members(&input.state)?;

    if timer_in.len() != SUEWS_TIMER_FLAT_LEN {
        return Err(BridgeError::BadState);
    }

    validate_site_codec(
        &site_members.flat,
        &site_members.toc,
        input.nlayer,
        input.ndepth,
    )?;

    let out_stebbs_bldg_count = if !input.state.stebbs_state.buildings.is_empty() {
        input.state.stebbs_state.buildings.len()
    } else if matches!(
        StebbsMethod::try_from(input.config.stebbs_method),
        Ok(StebbsMethod::Default | StebbsMethod::Provided)
    ) {
        1
    } else {
        0
    };
    let out_stebbs_bldg_nlayer = if out_stebbs_bldg_count > 0 {
        input.nlayer as usize
    } else {
        0
    };
    let out_stebbs_len =
        stebbs_state_expected_flat_len(out_stebbs_bldg_count, out_stebbs_bldg_nlayer)?;

    let mut state_out_toc = vec![0_i32; STATE_MEMBER_COUNT * 2];
    let mut state_out_total_len = 0_usize;
    for member_idx in 0..STATE_MEMBER_COUNT {
        let len = if member_idx == STATE_MEMBER_STEBBS_STATE {
            out_stebbs_len
        } else {
            usize::try_from(state_members.toc[2 * member_idx + 1])
                .map_err(|_| BridgeError::BadBuffer)?
        };
        state_out_toc[2 * member_idx] = i32_len(state_out_total_len, "state output offset")?;
        state_out_toc[2 * member_idx + 1] = i32_len(len, "state output member length")?;
        state_out_total_len = state_out_total_len
            .checked_add(len)
            .ok_or(BridgeError::BadBuffer)?;
    }

    let mut timer_out = vec![0.0_f64; SUEWS_TIMER_FLAT_LEN];
    let mut state_out = vec![0.0_f64; state_out_total_len];
    for (label, table, ncols) in [
        ("data", &out.data, OUTPUT_DATA_COLS),
        ("datetime", &out.datetime, OUTPUT_DATETIME_COLS),
    ] {
        if table.nrows != input.len_sim || table.ncols != ncols {
            return Err(simulation_error(format!(
                "output {label} table is {} x {}, expected {} x {ncols}",
                table.nrows, table.ncols, input.len_sim
            )));
        }
    }

    let mut sim_err_code = 0_i32;
    let mut sim_err_message = vec![0 as c_char; 1024];
    let mut warn_total = 0_i32;
    let mut warn_stored = 0_i32;
    let mut warn_timer = vec![0_i32; 4 * KERNEL_WARNING_MAX];
    let mut warn_text = vec![0 as c_char; KERNEL_WARNING_MAX * KERNEL_WARNING_TEXT_LEN];
    let mut err = -1_i32;

    let timer_len_i32 = i32_len(timer_in.len(), "timer length")?;
    let config_len_i32 = i32_len(config_in.len(), "config length")?;
    let site_flat_len_i32 = i32_len(site_members.flat.len(), "site flat length")?;
    let site_scalars_len_i32 = i32_len(site_scalars.len(), "site scalars length")?;
    let site_toc_len_i32 = i32_len(site_members.toc.len(), "site toc length")?;
    let site_member_count_i32 = i32_len(SITE_MEMBER_COUNT, "site member count")?;
    let state_flat_len_i32 = i32_len(state_members.flat.len(), "state flat length")?;
    let state_toc_len_i32 = i32_len(state_members.toc.len(), "state toc length")?;
    let state_member_count_i32 = i32_len(STATE_MEMBER_COUNT, "state member count")?;
    let len_sim_i32 = i32_len(input.len_sim, "len_sim")?;
    let forcing_cols_i32 = i32_len(MET_FORCING_COLS, "forcing column count")?;
    let state_out_len_i32 = i32_len(state_out.len(), "state output length")?;
    let state_out_toc_len_i32 = i32_len(state_out_toc.len(), "state output toc length")?;
    let output_reach = reach_i64(&out.data, "output")?;
    let output_ld_i32 = i32_len(out.data.ld, "output leading dimension")?;
    let datetime_reach = reach_i64(&out.datetime, "datetime output")?;
    let datetime_ld_i32 = i32_len(out.datetime.ld, "datetime output leading dimension")?;
    let sim_err_message_len_i32 = i32_len(sim_err_message.len(), "error message length")?;
    let warn_max_i32 = i32_len(KERNEL_WARNING_MAX, "warning record count")?;
    let warn_text_len_i32 = i32_len(KERNEL_WARNING_TEXT_LEN, "warning text length")?;

    unsafe {
        ffi::suews_cal_multitsteps_c(
            timer_in.as_ptr(),
            timer_len_i32,
            config_in.as_ptr(),
            config_len_i32,
            site_scalars.as_ptr(),
            site_scalars_len_i32,
            site_members.flat.as_ptr(),
            site_flat_len_i32,
            site_members.toc.as_ptr(),
            site_toc_len_i32,
            site_member_count_i32,
            state_members.flat.as_ptr(),
            state_flat_len_i32,
            state_members.toc.as_ptr(),
            state_toc_len_i32,
            state_member_count_i32,
            input.forcing_block.as_ptr(),
            len_sim_i32,
            forcing_cols_i32,
            input.nlayer,
            input.ndepth,
            timer_out.as_mut_ptr(),
            timer_len_i32,
            state_out.as_mut_ptr(),
            state_out_len_i32,
            state_out_toc.as_ptr(),
            state_out_toc_len_i32,
            out.data.ptr.as_ptr(),
            output_reach,
            output_ld_i32,
            out.datetime.ptr.as_ptr(),
            datetime_reach,
            datetime_ld_i32,
            &mut sim_err_code as *mut i32,
            sim_err_message.as_mut_ptr(),
            sim_err_message_len_i32,
            &mut warn_total as *mut i32,
            &mut warn_stored as *mut i32,
            warn_max_i32,
            warn_timer.as_mut_ptr(),
            warn_text.as_mut_ptr(),
            warn_text_len_i32,
            &mut err as *mut i32,
        );
    }

    if err != ffi::SUEWS_CAPI_OK {
        let message = unsafe { CStr::from_ptr(sim_err_message.as_ptr()) }
            .to_string_lossy()
            .trim()
            .to_string();
        if err == ffi::SUEWS_CAPI_BAD_BUFFER && !message.is_empty() {
            return Err(BridgeError::BadBufferDetail(message));
        }
        return Err(BridgeError::from_code(err));
    }

    if sim_err_code != 0 {
        let message = unsafe { CStr::from_ptr(sim_err_message.as_ptr()) }
            .to_string_lossy()
            .trim()
            .to_string();
        return Err(BridgeError::SimulationError {
            code: sim_err_code,
            message,
        });
    }

    let timer = SuewsTimer::from_flat(&timer_out)?;
    let state = decode_state_members(
        &input.state,
        &state_out,
        &state_out_toc,
        input.nlayer as usize,
        input.ndepth as usize,
        out_stebbs_bldg_nlayer,
    )?;

    let warnings = decode_kernel_warnings(
        warn_total,
        warn_stored,
        &warn_timer,
        &warn_text,
        KERNEL_WARNING_TEXT_LEN,
    );

    Ok(SimulationResult {
        timer,
        state,
        warnings,
    })
}

// contract: C-STRICT, C-NATIVE-ERROR, C-OUTPUT, C-RESTART
#[cfg(test)]
mod tests {
    use super::{
        validate_checkpoint_ehc_temperatures, validate_checkpoint_layer_count,
        validate_dyohm_material_inputs,
        BUILDING_SURFACE_INDEX, OUTPUT_GROUP_LAYOUT,
    };
    use crate::ffi;
    use crate::heat_state::{heat_state_expected_flat_len, HeatState};
    use crate::yaml_config::load_run_config_from_str;

    #[test]
    fn preflight_tags_only_configuration_errors() {
        let err = super::validate_checkpoint_for_config("[", "{}").unwrap_err();
        let original = load_run_config_from_str("[").err().unwrap();
        assert_eq!(
            err.to_string(),
            super::simulation_error(original).to_string()
        );
        assert!(matches!(err, super::BridgeError::ConfigRefused { .. }));

        let yaml = crate::yaml_config::stebbs_fixture_yaml();
        let err = super::validate_checkpoint_for_config(yaml, "{}").unwrap_err();
        assert!(!matches!(err, super::BridgeError::ConfigRefused { .. }));
    }

    #[test]
    fn field_named_in_reads_only_a_leading_yaml_path() {
        for (message, field) in [
            ("`sites[gridiv=1].a.b` is null", Some("sites[gridiv=1].a.b")),
            ("`model.physics.x` is missing", Some("model.physics.x")),
            ("`holiday` is missing", None),
            ("anohm needs `sites[gridiv=1].a`", None),
            ("`sites[gridiv=1].a", None),
            ("", None),
        ] {
            assert_eq!(super::field_named_in(message), field, "{message}");
        }
    }

    fn fixture_run_config(storage_heat_method: i32) -> crate::yaml_config::RunConfig {
        let yaml = crate::yaml_config::stebbs_fixture_yaml();
        let mut run_cfg = load_run_config_from_str(yaml).expect("fixture config should parse");
        run_cfg.config.storage_heat_method = storage_heat_method;
        run_cfg
    }

    #[test]
    fn resumed_ehc_temperatures_must_be_finite_only_under_ehc() {
        let mut run_cfg = fixture_run_config(5);
        let ndepth = run_cfg.ndepth as usize;
        assert!(ndepth > 1 && run_cfg.nlayer > 0, "fixture needs layers");
        validate_checkpoint_ehc_temperatures(&run_cfg)
            .expect("finite resumed temperatures should pass under EHC");

        run_cfg.state.heat_state.temp_surf[BUILDING_SURFACE_INDEX * ndepth + 1] = f64::NAN;
        let error = validate_checkpoint_ehc_temperatures(&run_cfg)
            .expect_err("a NaN surface temperature EHC reads should be rejected")
            .to_string();
        assert!(
            error.contains(&format!(
                "heat_state.temp_surf[{}]",
                BUILDING_SURFACE_INDEX * ndepth + 1
            )) && error.contains("bldg, depth 2"),
            "unexpected error: {error}"
        );

        run_cfg.config.storage_heat_method = 1;
        validate_checkpoint_ehc_temperatures(&run_cfg)
            .expect("an unread resumed temperature may be NaN outside EHC");

        let mut run_cfg = fixture_run_config(5);
        run_cfg.state.heat_state.temp_wall[0] = f64::INFINITY;
        let error = validate_checkpoint_ehc_temperatures(&run_cfg)
            .expect_err("a non-finite wall temperature EHC reads should be rejected")
            .to_string();
        assert!(
            error.contains("heat_state.temp_wall[0]") && error.contains("wall 1, depth 1"),
            "unexpected error: {error}"
        );
    }

    /// A checkpoint written with more layers or depths than the resuming
    /// configuration is rejected under EHC by its shape, before any entry is
    /// read, even when the extra entries hold an unread NaN.
    #[test]
    fn resumed_ehc_checkpoint_must_match_the_configured_layout() {
        let mut run_cfg = fixture_run_config(5);
        let nlayer = run_cfg.nlayer as usize;
        let ndepth = run_cfg.ndepth as usize;
        let flat_len = heat_state_expected_flat_len(nlayer + 1, ndepth).expect("flat length");
        let mut heat = HeatState::from_flat_with_dims(&vec![290.0; flat_len], nlayer + 1, ndepth)
            .expect("a heat state with one extra layer should be well formed");
        // An unread NaN in the extra roof layer, which a check by the
        // configured layout would not reach.
        heat.temp_roof[nlayer * ndepth] = f64::NAN;
        heat.to_flat_checked()
            .expect("the mismatched state is itself well formed");
        run_cfg.state.heat_state = heat;
        let error = validate_checkpoint_ehc_temperatures(&run_cfg)
            .expect_err("a checkpoint with more layers than configured should be rejected")
            .to_string();
        assert!(
            error.contains(&format!("nlayer = {}, ndepth = {ndepth}", nlayer + 1))
                && error.contains(&format!("nlayer = {nlayer}, ndepth = {ndepth}")),
            "unexpected error: {error}"
        );

        run_cfg.config.storage_heat_method = 1;
        validate_checkpoint_ehc_temperatures(&run_cfg)
            .expect("this check is for the temperatures EHC reads");
        let error = validate_checkpoint_layer_count(&run_cfg)
            .expect_err("the layer count must match for every storage heat method")
            .to_string();
        assert!(
            error.contains(&format!("nlayer = {}", nlayer + 1))
                && error.contains(&format!("nlayer = {nlayer};")),
            "unexpected error: {error}"
        );

        validate_checkpoint_layer_count(&fixture_run_config(1))
            .expect("a checkpoint with the configured layers should be accepted");
    }

    #[test]
    fn native_spartacus_failure_preserves_output_buffers() {
        use super::{
            prepare_fresh_input, run_simulation_into, OutputBuffers, OutputMatrix,
            MET_FORCING_COLS, OUTPUT_DATA_COLS, OUTPUT_DATETIME_COLS,
        };
        use crate::error::BridgeError;

        let yaml = include_str!("../../../test/fixtures/bridge/sample_resolved.yml");
        let mut row = vec![-999.0; MET_FORCING_COLS];
        row[..4].copy_from_slice(&[2012.0, 1.0, 12.0, 0.0]);
        row[9..15].copy_from_slice(&[2.0, 60.0, 20.0, 1013.0, 0.0, 500.0]);
        row[16] = 350.0;
        let mut input = prepare_fresh_input(yaml, row.repeat(3), 3).unwrap();
        // Exercise the native API, bypassing the YAML validator deliberately:
        // callers of run_simulation_into can supply typed in-memory inputs.
        input.config.net_radiation_method = 1003;
        input.site.spartacus_layer.building_frac[0] = 0.2;
        input.site.spartacus_layer.building_frac[1] = 0.4;
        let sentinel = 12345.0;
        let mut data = vec![sentinel; 3 * OUTPUT_DATA_COLS];
        let mut datetime = vec![sentinel; 3 * OUTPUT_DATETIME_COLS];
        let result = run_simulation_into(
            input,
            OutputBuffers {
                data: OutputMatrix::from_slice(&mut data, 3, OUTPUT_DATA_COLS).unwrap(),
                datetime: OutputMatrix::from_slice(&mut datetime, 3, OUTPUT_DATETIME_COLS).unwrap(),
            },
        );
        assert!(matches!(
            result,
            Err(BridgeError::SimulationError { code: 111, .. })
        ));
        // No failed or later timestep may publish any output, including time.
        assert!(data.iter().all(|value| *value == sentinel));
        assert!(datetime.iter().all(|value| *value == sentinel));
    }

    #[test]
    fn spartacus_layer_nspec_mismatch_is_rejected_at_ffi_boundary() {
        use super::{
            prepare_fresh_input, run_simulation_into, OutputBuffers, OutputMatrix,
            MET_FORCING_COLS, OUTPUT_DATA_COLS, OUTPUT_DATETIME_COLS,
        };
        use crate::error::BridgeError;

        let yaml = include_str!("../../../test/fixtures/bridge/sample_resolved.yml");
        let mut row = vec![-999.0; MET_FORCING_COLS];
        row[..4].copy_from_slice(&[2012.0, 1.0, 12.0, 0.0]);
        row[9..15].copy_from_slice(&[2.0, 60.0, 20.0, 1013.0, 0.0, 500.0]);
        row[16] = 350.0;
        let mut input = prepare_fresh_input(yaml, row, 1).unwrap();
        let nlayer = input.site.spartacus_layer.nlayer;
        assert_eq!(input.site.spartacus_layer.nspec, 1);

        // Oversized nspec = 2 must be rejected rather than silently unpacking
        // spec-2 roof_albedo_dir_mult_fact into wall_specular_frac.
        input.site.spartacus_layer.nspec = 2;
        input
            .site
            .spartacus_layer
            .roof_albedo_dir_mult_fact
            .resize(2 * nlayer, 1.0);
        input
            .site
            .spartacus_layer
            .wall_specular_frac
            .resize(2 * nlayer, 0.0);

        let mut data = vec![0.0; OUTPUT_DATA_COLS];
        let mut datetime = vec![0.0; OUTPUT_DATETIME_COLS];
        let result = run_simulation_into(
            input,
            OutputBuffers {
                data: OutputMatrix::from_slice(&mut data, 1, OUTPUT_DATA_COLS).unwrap(),
                datetime: OutputMatrix::from_slice(&mut datetime, 1, OUTPUT_DATETIME_COLS).unwrap(),
            },
        );
        let expected_len = 9 * nlayer + 2 * nlayer;
        let received_len = 9 * nlayer + 2 * 2 * nlayer;
        let err = result.expect_err("oversized spartacus_layer nspec must be rejected");
        let msg = match &err {
            BridgeError::BadBufferDetail(msg) => msg.as_str(),
            other => panic!(
                "expected BadBufferDetail for oversized spartacus_layer nspec, got {other:?}"
            ),
        };
        assert!(
            msg.contains("spartacus_layer"),
            "expected spartacus_layer in diagnostic, got: {msg}"
        );
        assert!(
            msg.contains(&format!("received {received_len}"))
                && msg.contains(&format!("expected {expected_len}")),
            "expected received/expected lengths in diagnostic, got: {msg}"
        );
        assert!(
            msg.contains(&format!("nlayer={nlayer}")) && msg.contains("nspec=1"),
            "expected nlayer and compile-time nspec in diagnostic, got: {msg}"
        );
        assert!(
            err.to_string().contains("spartacus_layer"),
            "expected Display formatting to preserve diagnostic, got: {err}"
        );
    }

    #[test]
    fn native_invalid_emissions_method_triggers_fortran_error_73() {
        use super::{
            prepare_fresh_input, run_simulation_into, OutputBuffers, OutputMatrix,
            MET_FORCING_COLS, OUTPUT_DATA_COLS, OUTPUT_DATETIME_COLS,
        };
        use crate::error::BridgeError;

        let yaml = include_str!("../../../test/fixtures/bridge/sample_resolved.yml");
        let mut row = vec![-999.0; MET_FORCING_COLS];
        row[..4].copy_from_slice(&[2012.0, 1.0, 12.0, 0.0]);
        row[9..15].copy_from_slice(&[2.0, 60.0, 20.0, 1013.0, 0.0, 500.0]);
        row[16] = 350.0;

        for invalid_code in [8, 17, 20, 47] {
            let mut input = prepare_fresh_input(yaml, row.repeat(3), 3).unwrap();
            // Bypass YAML allowlist to exercise the Fortran kernel guard directly.
            input.config.emissions_method = invalid_code;
            let sentinel = 12345.0;
            let mut data = vec![sentinel; 3 * OUTPUT_DATA_COLS];
            let mut datetime = vec![sentinel; 3 * OUTPUT_DATETIME_COLS];
            let result = run_simulation_into(
                input,
                OutputBuffers {
                    data: OutputMatrix::from_slice(&mut data, 3, OUTPUT_DATA_COLS).unwrap(),
                    datetime: OutputMatrix::from_slice(&mut datetime, 3, OUTPUT_DATETIME_COLS)
                        .unwrap(),
                },
            );
            match result {
                Err(BridgeError::SimulationError { code: 73, message }) => {
                    assert!(
                        message.contains("EmissionsMethod"),
                        "emissions={invalid_code} error message should mention EmissionsMethod: {message}"
                    );
                }
                other => panic!(
                    "expected SimulationError code 73 for emissions={invalid_code}, got {other:?}"
                ),
            }
            assert!(data.iter().all(|value| *value == sentinel));
            assert!(datetime.iter().all(|value| *value == sentinel));
        }
    }

    #[test]
    fn observed_emissions_rejects_missing_qf_and_accepts_valid_qf() {
        use super::{
            prepare_fresh_input, run_simulation_into, OutputBuffers, OutputMatrix,
            MET_FORCING_COLS, OUTPUT_DATA_COLS, OUTPUT_DATETIME_COLS,
        };
        use crate::error::BridgeError;
        use crate::forcing::SuewsField;

        let yaml = include_str!("../../../test/fixtures/bridge/sample_resolved.yml");
        let mut row = vec![-999.0; MET_FORCING_COLS];
        row[..4].copy_from_slice(&[2012.0, 1.0, 12.0, 0.0]);
        row[9..15].copy_from_slice(&[2.0, 60.0, 20.0, 1013.0, 0.0, 500.0]);
        row[16] = 350.0;

        // Missing qf (-999) with emissions=0 must fail before stepping Fortran.
        let mut input = prepare_fresh_input(yaml, row.repeat(3), 3).unwrap();
        input.config.emissions_method = 0;
        let sentinel = 12345.0;
        let mut data = vec![sentinel; 3 * OUTPUT_DATA_COLS];
        let mut datetime = vec![sentinel; 3 * OUTPUT_DATETIME_COLS];
        let err = run_simulation_into(
            input,
            OutputBuffers {
                data: OutputMatrix::from_slice(&mut data, 3, OUTPUT_DATA_COLS).unwrap(),
                datetime: OutputMatrix::from_slice(&mut datetime, 3, OUTPUT_DATETIME_COLS).unwrap(),
            },
        )
        .expect_err("emissions=0 with missing qf must fail");
        assert!(
            matches!(err, BridgeError::SimulationError { ref message, .. }
                if message.contains("forcing column 'qf'") && message.contains("emissions=0")),
            "unexpected error: {err}"
        );
        assert!(data.iter().all(|value| *value == sentinel));
        assert!(datetime.iter().all(|value| *value == sentinel));

        // Valid observed qf (25.0 W m-2) succeeds and flows into SUEWS QF (data col 5).
        row[SuewsField::qf_obs.index()] = 25.0;
        let mut valid_input = prepare_fresh_input(yaml, row.repeat(3), 3).unwrap();
        valid_input.config.emissions_method = 0;
        let mut data_ok = vec![0.0; 3 * OUTPUT_DATA_COLS];
        let mut datetime_ok = vec![0.0; 3 * OUTPUT_DATETIME_COLS];
        run_simulation_into(
            valid_input,
            OutputBuffers {
                data: OutputMatrix::from_slice(&mut data_ok, 3, OUTPUT_DATA_COLS).unwrap(),
                datetime: OutputMatrix::from_slice(&mut datetime_ok, 3, OUTPUT_DATETIME_COLS)
                    .unwrap(),
            },
        )
        .expect("emissions=0 with valid observed qf must succeed");
        // Column-major layout: element (r, c) is at c * nrows + r. SUEWS QF is col 5.
        let qf_col = 5;
        for step in 0..3 {
            let qf_out = data_ok[qf_col * 3 + step];
            assert!(
                (qf_out - 25.0).abs() < 1e-12,
                "step {step}: expected QF=25.0, got {qf_out}"
            );
        }
    }

    #[test]
    fn dyohm_building_validation_uses_building_not_wall() {
        let mut run_cfg = fixture_run_config(8);
        run_cfg.site.ehc.dz_wall[0] = 0.0;
        run_cfg.site.ehc.cp_wall[0] = 0.0;
        run_cfg.site.ehc.k_wall[0] = 0.0;

        validate_dyohm_material_inputs(&run_cfg)
            .expect("wall materials should not be required by building DyOHM");

        let building_offset = BUILDING_SURFACE_INDEX * run_cfg.ndepth as usize;
        run_cfg.site.ehc.dz_surf[building_offset] = 0.0;
        let error = validate_dyohm_material_inputs(&run_cfg)
            .expect_err("invalid building material should be rejected")
            .to_string();
        assert!(error.contains("bldgs"), "unexpected error: {error}");
    }

    #[test]
    fn stebbs_with_dyohm_does_not_require_building_material() {
        let mut run_cfg = fixture_run_config(7);
        let building_offset = BUILDING_SURFACE_INDEX * run_cfg.ndepth as usize;
        run_cfg.site.ehc.dz_surf[building_offset] = 0.0;
        run_cfg.site.ehc.cp_surf[building_offset] = 0.0;
        run_cfg.site.ehc.k_surf[building_offset] = 0.0;

        validate_dyohm_material_inputs(&run_cfg)
            .expect("STEBBS owns building storage heat and temperatures in method 7");

        let evetr_offset = 2 * run_cfg.ndepth as usize;
        run_cfg.site.ehc.cp_surf[evetr_offset] = 0.0;
        let error = validate_dyohm_material_inputs(&run_cfg)
            .expect_err("method 7 still requires non-building DyOHM materials")
            .to_string();
        assert!(error.contains("evetr"), "unexpected error: {error}");
    }

    #[test]
    fn stebbs_with_dyohm_requires_spartacus_radiation() {
        let mut run_cfg = fixture_run_config(7);
        run_cfg.config.net_radiation_method = 3;

        let error = validate_dyohm_material_inputs(&run_cfg)
            .expect_err("method 7 should reject non-SPARTACUS radiation")
            .to_string();

        assert!(
            error.contains("1001, 1002, or 1003"),
            "unexpected error: {error}"
        );
    }

    #[test]
    fn dyohm_methods_do_not_require_spartacus_radiation() {
        for storage_heat_method in [6, 8] {
            let mut run_cfg = fixture_run_config(storage_heat_method);
            run_cfg.config.net_radiation_method = 3;

            validate_dyohm_material_inputs(&run_cfg)
                .expect("DyOHM methods 6 and 8 should allow NARP radiation");
        }
    }

    #[test]
    fn dyohm_validation_indexes_outermost_layer_for_each_surface() {
        let mut run_cfg = fixture_run_config(6);
        let evetr_offset = 2 * run_cfg.ndepth as usize;
        run_cfg.site.ehc.k_surf[evetr_offset] = 0.0;

        let error = validate_dyohm_material_inputs(&run_cfg)
            .expect_err("invalid evergreen-tree outermost layer should be rejected");
        assert!(
            error.to_string().contains("evetr"),
            "unexpected error: {error}"
        );
        assert!(
            matches!(
                &error,
                super::BridgeError::ConfigRefused { field: Some(field), .. }
                    if field == "sites[0].properties.land_cover.evetr.thermal_layers.k"
            ),
            "unexpected error: {error:?}"
        );
    }

    #[test]
    fn stebbs_with_dyohm_does_not_require_building_lambda_c() {
        let mut run_cfg = fixture_run_config(7);
        run_cfg.site_scalars.lambda_c = 0.0;

        validate_dyohm_material_inputs(&run_cfg)
            .expect("method 7 uses a fixed non-building lambda and STEBBS for buildings");
    }

    #[test]
    fn dyohm_validation_rejects_nonfinite_inputs() {
        let mut run_cfg = fixture_run_config(6);
        let building_offset = BUILDING_SURFACE_INDEX * run_cfg.ndepth as usize;
        run_cfg.site.ehc.k_surf[building_offset] = f64::NAN;

        let error = validate_dyohm_material_inputs(&run_cfg)
            .expect_err("non-finite material properties should be rejected")
            .to_string();
        assert!(error.contains("bldgs"), "unexpected error: {error}");

        run_cfg.site.ehc.k_surf[building_offset] = 1.0;
        run_cfg.site_scalars.lambda_c = f64::INFINITY;
        let error = validate_dyohm_material_inputs(&run_cfg)
            .expect_err("non-finite lambda_c should be rejected")
            .to_string();
        assert!(error.contains("lambda_c"), "unexpected error: {error}");
    }

    #[test]
    fn output_group_layout_matches_fortran_ncolumns() {
        const N_GROUPS: usize = 13;
        const OUTPUT_TIME_COLS: usize = 5;

        let group_names = [
            "datetime",
            "SUEWS",
            "snow",
            "ESTM",
            "EHC",
            "RSL",
            "BL",
            "debug",
            "BEERS",
            "DailyState",
            "SPARTACUS",
            "STEBBS",
            "NHood",
        ];

        let mut ncols_arr = [0_i32; N_GROUPS];
        let mut n_groups = 0_i32;
        let mut err = -1_i32;

        unsafe {
            ffi::suews_output_group_ncolumns(ncols_arr.as_mut_ptr(), &mut n_groups, &mut err);
        }

        assert_eq!(
            err,
            ffi::SUEWS_CAPI_OK,
            "suews_output_group_ncolumns returned error code {err}"
        );
        assert_eq!(
            usize::try_from(n_groups).expect("n_groups should be non-negative"),
            N_GROUPS,
            "unexpected number of output groups returned by Fortran"
        );
        assert_eq!(
            usize::try_from(ncols_arr[0]).expect("datetime cols should be non-negative"),
            OUTPUT_TIME_COLS,
            "Fortran datetime column count should stay at {OUTPUT_TIME_COLS}"
        );

        for &(group_name, rust_total_cols) in OUTPUT_GROUP_LAYOUT {
            let fortran_data_cols = group_names
                .iter()
                .zip(ncols_arr.iter())
                .find_map(|(name, cols)| {
                    if *name == group_name {
                        Some(
                            usize::try_from(*cols)
                                .expect("Fortran output column counts should be non-negative"),
                        )
                    } else {
                        None
                    }
                })
                .expect("group from Rust layout should exist in Fortran metadata");

            assert_eq!(
                rust_total_cols - OUTPUT_TIME_COLS,
                fortran_data_cols,
                "Rust constant for group '{group_name}' drifted from compiled Fortran metadata"
            );
        }
    }
}

#[cfg(test)]
mod kernel_warning_tests {
    use super::*;

    fn record(text: &str, len: usize) -> Vec<c_char> {
        let mut buf = vec![0 as c_char; len];
        for (dst, src) in buf.iter_mut().zip(text.bytes()) {
            *dst = src as c_char;
        }
        buf
    }

    #[test]
    fn decodes_records_with_timer_and_split_location() {
        let text_len = 32;
        let mut text = record("SPARTACUS: LW full NaN", text_len);
        text.extend(record("no separator here", text_len));
        let timer = vec![2012, 15, 13, 5, 2012, 16, 0, 0];
        let decoded = decode_kernel_warnings(7, 2, &timer, &text, text_len);
        assert_eq!(decoded.total, 7);
        assert_eq!(decoded.entries.len(), 2);
        assert_eq!(
            decoded.entries[0],
            KernelWarning {
                iy: 2012,
                id: 15,
                it: 13,
                imin: 5,
                location: "SPARTACUS".to_string(),
                message: "LW full NaN".to_string(),
            }
        );
        assert_eq!(decoded.entries[1].location, "");
        assert_eq!(decoded.entries[1].message, "no separator here");
        assert_eq!((decoded.entries[1].iy, decoded.entries[1].imin), (2012, 0));
    }

    #[test]
    fn clamps_stored_to_buffer_capacity_and_total_to_stored() {
        let text = record("A: b", 8);
        let timer = vec![1, 2, 3, 4];
        let decoded = decode_kernel_warnings(-3, 5, &timer, &text, 8);
        assert_eq!(decoded.entries.len(), 1);
        assert_eq!(decoded.total, 1);
        let empty = decode_kernel_warnings(0, 0, &timer, &text, 8);
        assert_eq!(empty, KernelWarnings::default());
    }
}

#[cfg(test)]
mod stebbs_checkpoint_validation_tests {
    use super::*;
    use crate::stebbs_state::StebbsBldg;

    fn sample_stebbs_run_cfg(stebbs_method: i32, nlayer: i32) -> RunConfig {
        let yaml_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../test/fixtures/bridge/stebbs_resolved.yml");
        let yaml_str =
            std::fs::read_to_string(&yaml_path).expect("stebbs_resolved.yml fixture must be readable");
        let mut run_cfg = crate::yaml_config::load_run_config_from_str(&yaml_str)
            .expect("stebbs_resolved.yml fixture must load");
        run_cfg.config.stebbs_method = stebbs_method;
        run_cfg.nlayer = nlayer;
        run_cfg
    }

    #[test]
    fn rejects_initialized_stebbs_without_buildings() {
        let mut run_cfg = sample_stebbs_run_cfg(1, 3);
        run_cfg.state.flag_state.stebbs_bldg_init = 1;
        run_cfg.state.stebbs_state.buildings.clear();
        run_cfg.state.stebbs_state.bldg_nlayer = 0;

        let err = validate_checkpoint_stebbs_state(&run_cfg)
            .expect_err("stebbs_bldg_init=1 with empty buildings must fail");
        assert!(
            err.to_string().contains("STEBBS_STATE%buildings(:)"),
            "unexpected error: {err}"
        );
    }

    #[test]
    fn rejects_mismatched_bldg_nlayer() {
        let mut run_cfg = sample_stebbs_run_cfg(1, 3);
        run_cfg.state.flag_state.stebbs_bldg_init = 1;
        run_cfg.state.stebbs_state.bldg_nlayer = 5;
        run_cfg.state.stebbs_state.buildings = vec![StebbsBldg::with_nlayer(5)];

        let err = validate_checkpoint_stebbs_state(&run_cfg)
            .expect_err("mismatched bldg_nlayer must fail");
        assert!(
            err.to_string().contains("bldg_nlayer = 5"),
            "unexpected error: {err}"
        );
    }

    #[test]
    fn accepts_valid_initialized_and_cold_start_stebbs() {
        let mut cold = sample_stebbs_run_cfg(1, 3);
        cold.state.flag_state.stebbs_bldg_init = 0;
        cold.state.stebbs_state.buildings.clear();
        cold.state.stebbs_state.bldg_nlayer = 0;
        validate_checkpoint_stebbs_state(&cold).expect("cold start STEBBS should be accepted");

        let mut warm = sample_stebbs_run_cfg(1, 3);
        warm.state.flag_state.stebbs_bldg_init = 1;
        warm.state.stebbs_state.bldg_nlayer = 3;
        warm.state.stebbs_state.buildings = vec![StebbsBldg::with_nlayer(3)];
        validate_checkpoint_stebbs_state(&warm).expect("warm start STEBBS should be accepted");

        let mut disabled = sample_stebbs_run_cfg(0, 3);
        disabled.state.flag_state.stebbs_bldg_init = 1;
        disabled.state.stebbs_state.buildings.clear();
        validate_checkpoint_stebbs_state(&disabled)
            .expect("STEBBS disabled skips STEBBS buildings validation");
    }
}

#[cfg(all(test, feature = "physics"))]
mod dailystate_timestep_change_tests {
    use super::*;

    fn met_row(id: f64, it: f64, imin: f64, temp_c: f64, rain: f64, kdown: f64) -> Vec<f64> {
        let mut row = vec![-999.0_f64; MET_FORCING_COLS];
        row[0] = 2012.0; // iy
        row[1] = id; // id (DOY)
        row[2] = it; // it (hour)
        row[3] = imin; // imin (minute)
        row[9] = 2.0; // U
        row[10] = 60.0; // RH
        row[11] = temp_c; // Tair
        row[12] = 101.3; // pres [kPa]
        row[13] = rain; // rain [mm]
        row[14] = kdown; // kdown [W m-2]
        row[15] = 0.0; // snow
        row[16] = 320.0; // ldown
        row[17] = 0.5; // fcld
        row[18] = 0.0; // Wuh
        row[19] = 0.0; // xsmd
        row[20] = 4.0; // lai
        row[21] = 0.0; // kdiff
        row[22] = 0.0; // kdir
        row[23] = 180.0; // wdir
        row
    }

    fn load_sample_run_cfg() -> crate::yaml_config::RunConfig {
        let yaml_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../test/fixtures/bridge/sample_resolved.yml");
        let yaml_str = std::fs::read_to_string(&yaml_path)
            .expect("sample_resolved.yml fixture must be readable");
        let mut run_cfg =
            load_run_config_from_str(&yaml_str).expect("sample_resolved.yml fixture must load");
        // Use direct forcing temperature in DailyState (RSLLevel = 0).
        run_cfg.config.rsl_level = crate::option_codes::RslLevel::None.as_i32();
        run_cfg
    }

    /// Run one step with a configuration changed after the reader, which would
    /// refuse these methods itself.
    fn run_past_the_reader(change: impl FnOnce(&mut RunConfig)) -> Result<(), String> {
        let mut run_cfg = load_sample_run_cfg();
        run_cfg.timer.iy = 2012;
        run_cfg.timer.id = 2;
        run_cfg.timer.it = 12;
        run_cfg.timer.tstep_prev = run_cfg.timer.tstep;
        run_cfg.timer.dt_since_start = run_cfg.timer.tstep;
        change(&mut run_cfg);
        run_simulation(SimulationInput {
            timer: run_cfg.timer,
            config: run_cfg.config,
            site: run_cfg.site,
            site_scalars: run_cfg.site_scalars,
            state: run_cfg.state,
            forcing_block: met_row(2.0, 12.0, 0.0, 20.0, 0.0, 300.0),
            len_sim: 1,
            nlayer: run_cfg.nlayer,
            ndepth: run_cfg.ndepth,
        })
        .map(|_| ())
        .map_err(|error| error.to_string())
    }

    #[test]
    fn the_kernel_stops_at_a_method_it_has_no_scheme_for() {
        run_past_the_reader(|_| ()).expect("the unchanged sample runs");
        let error = run_past_the_reader(|run| run.config.net_radiation_method = 10)
            .expect_err("net radiation");
        assert!(
            error.contains("(code 100)") && error.contains("NetRadiationMethod value not usable"),
            "{error}"
        );
        for method in [2, 4, 14] {
            let error = run_past_the_reader(|run| run.config.storage_heat_method = method)
                .expect_err("storage heat");
            assert!(
                error.contains("(code 106)")
                    && error.contains(&format!("StorageHeatMethod {method}"))
                    && error.contains("not available"),
                "{error}"
            );
        }
        for method in [0, 1, -1, -999, 99] {
            let error = run_past_the_reader(|run| run.config.stability_method = method)
                .expect_err("stability");
            assert!(
                error.contains("(code 107)")
                    && error.contains(&format!("stability={method} is reserved or unsupported")),
                "{error}"
            );
        }
        for method in [5, 99] {
            for all_paved in [false, true] {
                let error = run_past_the_reader(|run| {
                    run.config.rough_len_mom_method = method;
                    if all_paved {
                        run.site_scalars.sfr_surf = [1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0];
                    }
                })
                .expect_err("momentum roughness");
                assert!(
                    error.contains("(code 113)")
                        && error.contains("SUEWS_cal_RoughnessParameters")
                        && error.contains(&format!("RoughLenMomMethod {method}")),
                    "all paved {all_paved}: {error}"
                );
            }
        }
    }

    #[test]
    fn between_day_timestep_change_at_closed_midnight_preserves_daily_state() {
        let mut run_cfg = load_sample_run_cfg();

        // Seed Day 1 state just before its closing 00:00 step (287 five-minute steps done).
        let steps_before = 287;
        run_cfg.state.anthroemis_state.hdd_id = [0.0; 12];
        run_cfg.state.anthroemis_state.hdd_id[2] = 20.0 * (steps_before as f64);
        run_cfg.state.anthroemis_state.hdd_id[3] = 99.0;
        run_cfg.state.anthroemis_state.hdd_id[4] = 4.0;
        run_cfg.state.phenology_state.tmin_id = 18.0;
        run_cfg.state.phenology_state.tmax_id = 22.0;

        // Step 1: Day 1 closing midnight DOY 2 00:00 at tstep=300 closes and emits Day 1.
        run_cfg.timer.tstep = 300;
        run_cfg.timer.tstep_prev = 300;
        run_cfg.timer.dt_since_start = (steps_before + 1) * 300;

        let out1 = run_simulation(SimulationInput {
            timer: run_cfg.timer.clone(),
            config: run_cfg.config.clone(),
            site: run_cfg.site.clone(),
            site_scalars: run_cfg.site_scalars.clone(),
            state: run_cfg.state.clone(),
            forcing_block: met_row(2.0, 0.0, 0.0, 20.0, 1.5, 0.0),
            len_sim: 1,
            nlayer: run_cfg.nlayer,
            ndepth: run_cfg.ndepth,
        })
        .expect("Day 1 closing midnight step should succeed");

        assert!(
            (out1.state.anthroemis_state.hdd_id[8] - 20.0).abs() < 1e-12,
            "Day 1 Tmean must close cleanly at 20.0, got {}",
            out1.state.anthroemis_state.hdd_id[8]
        );
        assert!(
            (out1.state.anthroemis_state.hdd_id[10] - 5.5).abs() < 1e-12,
            "Day 1 Rain_daily must close cleanly at 5.5 mm, got {}",
            out1.state.anthroemis_state.hdd_id[10]
        );

        // Step 2: Day 2 opens cleanly at DOY 2 00:20 with a new tstep=1200 (tstep_prev=300)
        // and continues to 00:40 in the same batch (verifying SUEWS_cal_multitsteps updates
        // tstep_prev after 00:20 so 00:40 does not falsely trip error 118).
        let mut timer2 = out1.timer.clone();
        timer2.tstep = 1200;
        timer2.tstep_prev = 300;
        timer2.dt_since_start = (steps_before + 1) * 300 + 1200;

        let mut forcing_day2 = met_row(2.0, 0.0, 20.0, 6.0, 0.75, 0.0);
        forcing_day2.extend(met_row(2.0, 0.0, 40.0, 12.0, 0.50, 0.0));

        let out2 = run_simulation(SimulationInput {
            timer: timer2,
            config: run_cfg.config,
            site: run_cfg.site,
            site_scalars: run_cfg.site_scalars,
            state: out1.state,
            forcing_block: forcing_day2,
            len_sim: 2,
            nlayer: run_cfg.nlayer,
            ndepth: run_cfg.ndepth,
        })
        .expect("clean between-day timestep change across multi-step batch should succeed");

        assert_eq!(out2.timer.tstep_prev, 1200);
        assert!(
            (out2.state.anthroemis_state.hdd_id[4] - 1.25).abs() < 1e-12,
            "Day 2 Rain_daily must reset at 00:20 and accumulate through 00:40 (0.75 + 0.50 = 1.25 mm), got {}",
            out2.state.anthroemis_state.hdd_id[4]
        );
        assert!(
            (out2.state.phenology_state.tmin_id - 6.0).abs() < 1e-12
                && (out2.state.phenology_state.tmax_id - 12.0).abs() < 1e-12,
            "Day 2 Tmin/Tmax must span 6.0..12.0 across 00:20..00:40, got {}/{}",
            out2.state.phenology_state.tmin_id,
            out2.state.phenology_state.tmax_id
        );
    }

    #[test]
    fn intraday_timestep_change_is_rejected_with_code_118() {
        let mut run_cfg = load_sample_run_cfg();

        // Step 1: Day 2 opens at 00:05 with tstep=300 (dt_since_start > tstep).
        run_cfg.timer.tstep = 300;
        run_cfg.timer.tstep_prev = 300;
        run_cfg.timer.dt_since_start = 86_400;

        let out1 = run_simulation(SimulationInput {
            timer: run_cfg.timer.clone(),
            config: run_cfg.config.clone(),
            site: run_cfg.site.clone(),
            site_scalars: run_cfg.site_scalars.clone(),
            state: run_cfg.state.clone(),
            forcing_block: met_row(2.0, 0.0, 5.0, 20.0, 1.0, 0.0),
            len_sim: 1,
            nlayer: run_cfg.nlayer,
            ndepth: run_cfg.ndepth,
        })
        .expect("step 1 (00:05) should succeed");

        // Step 2: changing tstep mid-day (00:05 -> 00:25, tstep=1200, tstep_prev=300)
        // must fail loudly with error code 118 rather than corrupting update_HDD means.
        let mut timer2 = out1.timer.clone();
        timer2.tstep = 1200;
        timer2.tstep_prev = 300;
        timer2.dt_since_start = 86_400 + 1200;

        let err = run_simulation(SimulationInput {
            timer: timer2,
            config: run_cfg.config,
            site: run_cfg.site,
            site_scalars: run_cfg.site_scalars,
            state: out1.state,
            forcing_block: met_row(2.0, 0.0, 25.0, 20.0, 1.0, 0.0),
            len_sim: 1,
            nlayer: run_cfg.nlayer,
            ndepth: run_cfg.ndepth,
        })
        .expect_err("intra-day timestep change must be rejected");

        assert!(
            matches!(
                err,
                crate::error::BridgeError::SimulationError {
                    code: 118,
                    ref message,
                } if message.contains("SUEWS_cal_DailyState")
            ),
            "expected SimulationError code 118 from SUEWS_cal_DailyState, got {err:?}"
        );
    }

    #[test]
    fn midnight_skipping_timestep_change_is_rejected_with_code_118() {
        let mut run_cfg = load_sample_run_cfg();

        // Step 1: DOY 16 23:55 at tstep=300 leaves DOY 16 open (predicts 00:00 next).
        let steps_before = 286;
        run_cfg.timer.tstep = 300;
        run_cfg.timer.tstep_prev = 300;
        run_cfg.timer.dt_since_start = (steps_before + 1) * 300;

        let out1 = run_simulation(SimulationInput {
            timer: run_cfg.timer.clone(),
            config: run_cfg.config.clone(),
            site: run_cfg.site.clone(),
            site_scalars: run_cfg.site_scalars.clone(),
            state: run_cfg.state.clone(),
            forcing_block: met_row(16.0, 23.0, 55.0, 20.0, 1.5, 0.0),
            len_sim: 1,
            nlayer: run_cfg.nlayer,
            ndepth: run_cfg.ndepth,
        })
        .expect("step 1 (23:55) should succeed");

        // Step 2: jumping across midnight without closing DOY 16 (23:55 -> 00:15,
        // tstep=1200, tstep_prev=300) must fail loudly with error code 118 instead
        // of silently dropping DOY 16's DailyStateLine record.
        let mut timer2 = out1.timer.clone();
        timer2.tstep = 1200;
        timer2.tstep_prev = 300;
        timer2.dt_since_start = (steps_before + 1) * 300 + 1200;

        let err = run_simulation(SimulationInput {
            timer: timer2,
            config: run_cfg.config,
            site: run_cfg.site,
            site_scalars: run_cfg.site_scalars,
            state: out1.state,
            forcing_block: met_row(17.0, 0.0, 15.0, 3.0, 0.25, 0.0),
            len_sim: 1,
            nlayer: run_cfg.nlayer,
            ndepth: run_cfg.ndepth,
        })
        .expect_err("midnight-skipping timestep change must be rejected");

        assert!(
            matches!(
                err,
                crate::error::BridgeError::SimulationError {
                    code: 118,
                    ref message,
                } if message.contains("SUEWS_cal_DailyState")
            ),
            "expected SimulationError code 118 from SUEWS_cal_DailyState, got {err:?}"
        );
    }

    #[test]
    fn between_day_timestep_reduction_does_not_repeat_dyohm_daily_update() {
        let mut run_cfg = load_sample_run_cfg();
        run_cfg.config.storage_heat_method = 6; // DyOHM (all surfaces)

        // Step 1: Day 1 closing midnight DOY 2 00:00 at tstep=3600 (24th hour).
        // DyOHM updates daily coefficients at 00:00 (previous endpoint D1 23:00).
        run_cfg.timer.tstep = 3600;
        run_cfg.timer.tstep_prev = 3600;
        run_cfg.timer.dt_since_start = 24 * 3600;
        run_cfg.state.ohm_state.ws_rav = 2.5;
        run_cfg.state.ohm_state.qn_rav = [50.0; 7];
        run_cfg.state.ohm_state.t2_prev = 10.0;
        run_cfg.state.ohm_state.t_hbh_prev = 10.0;
        run_cfg.state.ohm_state.t2_prev_ready = true;

        let out1 = run_simulation(SimulationInput {
            timer: run_cfg.timer.clone(),
            config: run_cfg.config.clone(),
            site: run_cfg.site.clone(),
            site_scalars: run_cfg.site_scalars.clone(),
            state: run_cfg.state.clone(),
            forcing_block: met_row(2.0, 0.0, 0.0, 20.0, 0.0, 0.0),
            len_sim: 1,
            nlayer: run_cfg.nlayer,
            ndepth: run_cfg.ndepth,
        })
        .expect("Day 1 closing midnight step at tstep=3600 should succeed");

        let a1_after_midnight = out1.state.ohm_state.dyn_a1[1];
        let a2_after_midnight = out1.state.ohm_state.dyn_a2[1];
        let a3_after_midnight = out1.state.ohm_state.dyn_a3[1];
        let t2_prev_after_midnight = out1.state.ohm_state.t2_prev;
        let t_hbh_prev_after_midnight = out1.state.ohm_state.t_hbh_prev;
        assert!(
            (t_hbh_prev_after_midnight - 10.0).abs() > 1e-6,
            "DyOHM must update t_hbh_prev at midnight (00:00), got {t_hbh_prev_after_midnight}"
        );
        assert!(
            (t2_prev_after_midnight - 10.0).abs() > 1e-6,
            "DyOHM must update T_prev at midnight (00:00), got {t2_prev_after_midnight}"
        );

        // Step 2: reduce tstep from 3600 s to 300 s at DOY 2 00:05 (tstep_prev=3600).
        // This is a valid between-day timestep change after a closed day boundary,
        // and its interval is (00:00, 00:05] on DOY 2, so DyOHM must NOT fire its
        // daily coefficient update a second time.
        let mut timer2 = out1.timer.clone();
        timer2.tstep = 300;
        timer2.tstep_prev = 3600;
        timer2.dt_since_start = 24 * 3600 + 300;

        let out2 = run_simulation(SimulationInput {
            timer: timer2,
            config: run_cfg.config,
            site: run_cfg.site,
            site_scalars: run_cfg.site_scalars,
            state: out1.state,
            forcing_block: met_row(2.0, 0.0, 5.0, 25.0, 0.0, 100.0),
            len_sim: 1,
            nlayer: run_cfg.nlayer,
            ndepth: run_cfg.ndepth,
        })
        .expect("clean between-day timestep reduction at 00:05 should succeed");

        assert_eq!(out2.timer.tstep_prev, 300);
        assert_eq!(
            out2.state.ohm_state.dyn_a1[1].to_bits(),
            a1_after_midnight.to_bits(),
            "DyOHM dyn_a1[bldg] must not recompute at 00:05 after timestep reduction"
        );
        assert_eq!(
            out2.state.ohm_state.dyn_a2[1].to_bits(),
            a2_after_midnight.to_bits(),
            "DyOHM dyn_a2[bldg] must not recompute at 00:05 after timestep reduction"
        );
        assert_eq!(
            out2.state.ohm_state.dyn_a3[1].to_bits(),
            a3_after_midnight.to_bits(),
            "DyOHM dyn_a3[bldg] must not recompute at 00:05 after timestep reduction"
        );
        assert_eq!(
            out2.state.ohm_state.t2_prev.to_bits(),
            t2_prev_after_midnight.to_bits(),
            "DyOHM t2_prev must not be overwritten at 00:05 after timestep reduction"
        );
        assert_eq!(
            out2.state.ohm_state.t_hbh_prev.to_bits(),
            t_hbh_prev_after_midnight.to_bits(),
            "DyOHM t_hbh_prev must not be overwritten at 00:05 after timestep reduction"
        );
    }

    /// Run the single closing-midnight step (DOY 2 00:00, tstep 3600 s) of a
    /// fresh DyOHM state after `dt_since_start` seconds (gh#2810).
    fn run_dyohm_midnight_step(storage_heat_method: i32, dt_since_start: i32) -> SimulationOutput {
        run_dyohm_midnight_step_with(storage_heat_method, dt_since_start, |_| {})
    }

    fn run_dyohm_midnight_step_with(
        storage_heat_method: i32,
        dt_since_start: i32,
        seed: impl FnOnce(&mut crate::core::OhmState),
    ) -> SimulationOutput {
        let mut run_cfg = load_sample_run_cfg();
        run_cfg.config.storage_heat_method = storage_heat_method;
        run_cfg.timer.tstep = 3600;
        run_cfg.timer.tstep_prev = 3600;
        run_cfg.timer.dt_since_start = dt_since_start;
        run_cfg.state.ohm_state.ws_rav = 2.5;
        run_cfg.state.ohm_state.qn_rav = [50.0; 7];
        // OHM runs before RSLProfile, so the update reads the air temperatures
        // diagnosed at the end of the previous step: half building height for
        // buildings, 2 m for the other surfaces (gh#2847).
        run_cfg.state.atm_state.t_half_bldg_c = 18.0;
        run_cfg.state.atm_state.t2_c = 15.0;
        // Fresh-run flags: no midnight sample and no dynamic coefficients;
        // t2_prev and t_hbh_prev keep their 0 degC type default, which must
        // not be read.
        assert!(!run_cfg.state.ohm_state.t2_prev_ready);
        assert!(!run_cfg.state.ohm_state.dyn_coef_ready);
        assert_eq!(run_cfg.state.ohm_state.t2_prev, 0.0);
        assert_eq!(run_cfg.state.ohm_state.t_hbh_prev, 0.0);
        seed(&mut run_cfg.state.ohm_state);
        run_simulation(SimulationInput {
            timer: run_cfg.timer,
            config: run_cfg.config,
            site: run_cfg.site,
            site_scalars: run_cfg.site_scalars,
            state: run_cfg.state,
            forcing_block: met_row(2.0, 0.0, 0.0, 20.0, 0.0, 0.0),
            len_sim: 1,
            nlayer: run_cfg.nlayer,
            ndepth: run_cfg.ndepth,
        })
        .expect("DyOHM closing-midnight step should succeed")
    }

    #[test]
    fn dyohm_cold_start_seeds_surface_temperatures_from_first_air_temperature() {
        // gh#2810: a fresh run seeds the DyOHM surface temperature profiles from
        // the first forcing air temperature and starts with both start-up flags
        // false, so the first day uses ordinary OHM.
        let yaml_path = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("../../test/fixtures/bridge/sample_resolved.yml");
        let yaml_str = std::fs::read_to_string(&yaml_path)
            .expect("sample_resolved.yml fixture must be readable");
        let first_tair = 13.5;
        let forcing = met_row(2.0, 0.0, 5.0, first_tair, 0.0, 0.0);
        let input = prepare_fresh_input(&yaml_str, forcing, 1).expect("fresh input should prepare");
        let heat = &input.state.heat_state;
        assert!(
            heat.temp_surf_dyohm.iter().all(|&t| t == first_tair),
            "temp_surf_dyohm must be seeded from the first Tair: {:?}",
            heat.temp_surf_dyohm
        );
        assert!(
            heat.tsfc_surf_dyohm.iter().all(|&t| t == first_tair),
            "tsfc_surf_dyohm must be seeded from the first Tair: {:?}",
            heat.tsfc_surf_dyohm
        );
        assert!(!input.state.ohm_state.t2_prev_ready);
        assert!(!input.state.ohm_state.dyn_coef_ready);
    }

    #[test]
    fn dyohm_first_update_after_full_day_assumes_no_midnight_temperature_change() {
        let out = run_dyohm_midnight_step(6, 24 * 3600);
        let ohm = &out.state.ohm_state;
        assert!(ohm.t2_prev_ready, "the midnight temperature must be stored");
        assert!(
            ohm.dyn_coef_ready,
            "a full day of means must compute coefficients"
        );
        assert_eq!(
            ohm.t2_prev, 15.0,
            "t2_prev must hold this midnight's 2 m temperature"
        );
        assert_eq!(
            ohm.t_hbh_prev, 18.0,
            "t_hbh_prev must hold this midnight's half-building-height temperature"
        );
        // With dT = 0 K, calculate_a3 reduces to a3 = -a1 * Q* for every surface.
        for i in 0..crate::core::NSURF {
            assert!(ohm.dyn_a1[i] != 0.0, "dyn_a1[{i}] must be computed");
            assert_eq!(
                ohm.dyn_a3[i].to_bits(),
                (-ohm.dyn_a1[i] * ohm.qn_rav[i]).to_bits(),
                "dyn_a3[{i}] must equal -a1 Q* when no previous midnight is stored"
            );
        }
    }

    #[test]
    fn dyohm_stored_zero_degree_midnight_is_a_valid_sample() {
        // A stored 0 degC midnight is a real temperature, not a missing value:
        // with the flag set, a3 must use dT = T_now - 0 rather than dT = 0.
        let fresh = run_dyohm_midnight_step(6, 24 * 3600);
        let stored_zero = run_dyohm_midnight_step_with(6, 24 * 3600, |ohm| {
            ohm.t2_prev = 0.0;
            ohm.t_hbh_prev = 0.0;
            ohm.t2_prev_ready = true;
        });
        assert_eq!(stored_zero.state.ohm_state.t2_prev, 15.0);
        assert_eq!(stored_zero.state.ohm_state.t_hbh_prev, 18.0);
        assert_eq!(
            stored_zero.state.ohm_state.dyn_a1[1].to_bits(),
            fresh.state.ohm_state.dyn_a1[1].to_bits(),
            "a1 does not depend on the midnight temperature"
        );
        assert_ne!(
            stored_zero.state.ohm_state.dyn_a3[1].to_bits(),
            fresh.state.ohm_state.dyn_a3[1].to_bits(),
            "a stored 0 degC midnight must change a3 relative to dT = 0"
        );
    }

    /// Run the DyOHM midnight update with stored midnight temperatures and
    /// return the dynamic a3 of every surface (gh#2847).
    fn dyohm_a3_with_previous_midnight(method: i32, t2_prev: f64, t_hbh_prev: f64) -> [f64; 7] {
        run_dyohm_midnight_step_with(method, 24 * 3600, |ohm| {
            ohm.t2_prev = t2_prev;
            ohm.t_hbh_prev = t_hbh_prev;
            ohm.t2_prev_ready = true;
        })
        .state
        .ohm_state
        .dyn_a3
    }

    #[test]
    fn dyohm_a3_uses_2m_temperature_for_non_building_surfaces() {
        // gh#2847: the building a3 follows the change in half-building-height
        // temperature and the other surfaces follow the change in 2 m
        // temperature, so each stored midnight value moves only its own a3.
        const BLDG: usize = 1;
        let base = dyohm_a3_with_previous_midnight(6, 12.0, 14.0);
        let t2_moved = dyohm_a3_with_previous_midnight(6, 13.0, 14.0);
        let hbh_moved = dyohm_a3_with_previous_midnight(6, 12.0, 15.0);
        for i in 0..crate::core::NSURF {
            if i == BLDG {
                assert_eq!(
                    t2_moved[i].to_bits(),
                    base[i].to_bits(),
                    "building a3 must not read the 2 m midnight temperature"
                );
                assert_ne!(
                    hbh_moved[i].to_bits(),
                    base[i].to_bits(),
                    "building a3 must read the half-building-height midnight temperature"
                );
            } else {
                assert_ne!(
                    t2_moved[i].to_bits(),
                    base[i].to_bits(),
                    "a3[{i}] must read the 2 m midnight temperature"
                );
                assert_eq!(
                    hbh_moved[i].to_bits(),
                    base[i].to_bits(),
                    "a3[{i}] must not read the half-building-height midnight temperature"
                );
            }
        }
    }

    #[test]
    fn dyohm_building_only_ignores_2m_midnight_temperature() {
        // Method 8 applies DyOHM to buildings only, so the 2 m midnight
        // temperature must not change any dynamic coefficient.
        let base = dyohm_a3_with_previous_midnight(8, 12.0, 14.0);
        let t2_moved = dyohm_a3_with_previous_midnight(8, 13.0, 14.0);
        assert_eq!(
            base.map(f64::to_bits),
            t2_moved.map(f64::to_bits),
            "method 8 must not read the 2 m midnight temperature"
        );
    }

    #[test]
    fn dyohm_partial_day_midnight_stores_temperature_without_coefficients() {
        // Method 7 needs a STEBBS building set-up; its first day is covered by
        // test_dyohm_stebbs_first_day_stores_heat_on_non_building_surfaces.
        for method in [6, 8] {
            let out = run_dyohm_midnight_step(method, 12 * 3600);
            let ohm = &out.state.ohm_state;
            assert!(
                ohm.t2_prev_ready,
                "method {method}: midnight temperature must be stored"
            );
            assert!(
                !ohm.dyn_coef_ready,
                "method {method}: half a day of means must not compute coefficients"
            );
            assert_eq!(
                ohm.dyn_a1,
                [0.0; crate::core::NSURF],
                "method {method}: dyn_a1 must stay unset"
            );
            assert_eq!(
                ohm.dyn_a2,
                [0.0; crate::core::NSURF],
                "method {method}: dyn_a2 must stay unset"
            );
            assert_eq!(
                ohm.dyn_a3,
                [0.0; crate::core::NSURF],
                "method {method}: dyn_a3 must stay unset"
            );
        }
    }
}
