//! Python/engine boundary for transporting SUEWS parameters, state and outputs.
//!
//! ## Architecture and module families
//!
//! This crate sits between Python (`src/supy/`) or the standalone `suews-engine`
//! CLI (`src/main.rs`) and the Fortran `bind(c)` facades in `c_api/` (see
//! `src/suews_bridge/README.md` for the full end-to-end file map):
//!
//! - **Orchestration and FFI**: `sim` (`physics`), `ffi`, `error`.
//! - **Configuration and naming**: `yaml_config` (`physics`), `field_renames`,
//!   `config`, `timer`.
//! - **Codecs, composite containers and restart**: `codec`, `suews_site`
//!   (18 site parameter members), `suews_state` (13 state members),
//!   `suews_debug`, `checkpoint`.
//! - **Per-type parameter and state codecs**: 40 modules pairing 1:1 with
//!   `c_api/<type>.f95` (including `core`, which also wraps the legacy scalar
//!   OHM helpers -- a recorded BR-01 deviation).
//! - **Forcing and outputs**: `forcing`, `forcing_io` (`physics`),
//!   `forcing_time`, `run_period`, `output_line`, `output_io`
//!   (`physics` + `arrow-output`).
//! - **PyO3 extension (`python_bindings`, gated on `python`)**: exposes
//!   `#[pyclass]` wrappers, simulation entry points (`run_suews*` and
//!   direct-output `run_suews*_into`) and output-layout helpers to
//!   `supy._run_rust`.
//!
//! ## Cargo features (no defaults)
//!
//! - `physics`: compiles `c_api/driver.f95` and `c_api/sunposition.f95`, links
//!   SUEWS static libraries, and enables `sim`, `yaml_config` and `forcing_io`.
//! - `python` / `python-extension`: enables PyO3 (`abi3-py312`) bindings and
//!   extension-module linking.
//! - `arrow-output`: enables Apache Arrow IPC writing in `output_io` (requires
//!   `physics`).
//! - `capi-observer`: test-only feature (implies `physics`, incompatible with
//!   `python-extension`) exposing raw TOC encoders for the generated Fortran
//!   C-API field-binding observer tests.
//!
//! ## Boundary contract
//!
//! The parameter/state codecs and the forcing/output buffer contracts are
//! distinct representations. Python's direct-output entry points validate and
//! lend buffers; `sim` owns the checked native invocation. Keep buffer guards
//! alive through that call and preserve the caller's exclusive-access contract.
//!
//! Configuration defaults belong upstream and scientific calculations belong
//! in the model. Existing YAML fallback behaviour is tracked separately from
//! this required boundary; see `dev-ref/RUST_BRIDGE_DESIGN.md` and the BR rules
//! in `.claude/rules/rust/bridge-contract.md` before extending the interface.

// Crate-level lint allowances for the SUEWS Rust bridge. Each is justified;
// every other clippy lint is gated (`-D warnings`) by .github/workflows/rust-clippy.yml.
//
// useless_conversion: pyo3's `#[pymethods]` proc-macro expands every
//   PyResult-returning method with an internal conversion to `PyErr`, which
//   clippy flags as useless against the generated (unmodifiable) code -- there
//   is no `.into()` in our source to remove. Standard pyo3 macro noise.
// non_camel_case_types: the bridge mirrors SUEWS's community-standard forcing
//   and variable identifiers (qh, qe, kdown, temp_c, ...), deliberately
//   lower-case per .claude/rules/naming-convention.md Rule 5.
// type_complexity / too_many_arguments: the FFI/binding surface has wide tuple
//   returns and many-parameter constructors inherent to the model.
//   .claude/rules/rust/conventions.md treats both as informal signals,
//   explicitly "not an automated gate".
#![allow(clippy::useless_conversion)]
#![allow(non_camel_case_types)]
#![allow(clippy::type_complexity)]
#![allow(clippy::too_many_arguments)]

// ---------------------------------------------------------------------------
// Internal bridge modules (private; public API is flat-re-exported below)
// ---------------------------------------------------------------------------
mod anthro_emis_prm;
mod anthro_heat_prm;
mod anthroemis;
mod atm;
mod bioco2;
mod building_archetype_prm;
mod checkpoint;
mod codec;
mod conductance;
mod config;
mod core;
mod ehc_prm;
mod error;
mod error_entry;
mod error_state;
mod ffi;
mod field_renames;
mod flag;
mod forcing;
#[cfg(feature = "physics")]
mod forcing_io;
mod forcing_time;
mod heat_state;
mod hydro_state;
mod irrig_daywater;
mod irrigation_prm;
mod lai;
mod lc_bldg_prm;
mod lc_bsoil_prm;
mod lc_dectr_prm;
mod lc_evetr_prm;
mod lc_grass_prm;
mod lc_paved_prm;
mod lc_water_prm;
mod lumps;
mod nhood;
mod ohm_coef_lc;
mod ohm_prm;
pub mod option_codes;
#[cfg(all(feature = "physics", feature = "arrow-output"))]
mod output_io;
mod output_line;
mod phenology;
mod roughness;
mod run_period;
#[cfg(feature = "physics")]
mod sim;
mod snow;
mod snow_prm;
mod soil;
mod solar;
mod spartacus_layer_prm;
mod spartacus_prm;
mod stebbs_prm;
mod stebbs_state;
mod suews_debug;
mod suews_site;
mod suews_state;
mod surf_store;
mod timer;
mod water_dist;
#[cfg(feature = "physics")]
mod yaml_config;

// ---------------------------------------------------------------------------
// Public crate re-exports (consumed by `main.rs`, integration tests and PyO3)
// ---------------------------------------------------------------------------
pub use anthro_emis_prm::*;
pub use anthro_heat_prm::*;
pub use anthroemis::*;
pub use atm::*;
pub use bioco2::*;
pub use building_archetype_prm::*;
pub use checkpoint::*;
pub use codec::*;
pub use conductance::*;
pub use config::*;
pub use core::*;
pub use ehc_prm::*;
pub use error::*;
pub use error_entry::*;
pub use error_state::*;
pub use field_renames::*;
pub use flag::*;
pub use forcing::*;
#[cfg(feature = "physics")]
pub use forcing_io::*;
pub use forcing_time::*;
pub use heat_state::*;
pub use hydro_state::*;
pub use irrig_daywater::*;
pub use irrigation_prm::*;
pub use lai::*;
pub use lc_bldg_prm::*;
pub use lc_bsoil_prm::*;
pub use lc_dectr_prm::*;
pub use lc_evetr_prm::*;
pub use lc_grass_prm::*;
pub use lc_paved_prm::*;
pub use lc_water_prm::*;
pub use lumps::*;
pub use nhood::*;
pub use ohm_coef_lc::*;
pub use ohm_prm::*;
#[cfg(all(feature = "physics", feature = "arrow-output"))]
pub use output_io::*;
pub use output_line::*;
pub use phenology::*;
pub use roughness::*;
pub use run_period::*;
#[cfg(feature = "capi-observer")]
pub use sim::{
    decode_state_members, encode_site_members_flat, encode_site_scalars_flat,
    encode_state_members_flat, observe_kernel_warnings,
};
#[cfg(feature = "physics")]
pub use sim::{
    run_from_config_str_and_forcing, run_from_config_str_and_forcing_into,
    run_from_config_str_and_forcing_with_state, run_from_config_str_and_forcing_with_state_into,
    run_simulation, run_simulation_into, validate_checkpoint_for_config, KernelWarning,
    KernelWarnings, OutputBuffers, OutputMatrix, SimulationInput, SimulationOutput,
    SimulationResult, SiteScalars, KERNEL_WARNING_MAX, KERNEL_WARNING_TEXT_LEN, OUTPUT_ALL_COLS,
    OUTPUT_DATA_COLS, OUTPUT_DATETIME_COLS, OUTPUT_GROUP_LAYOUT, OUTPUT_SUEWS_COLS,
};
pub use snow::*;
pub use snow_prm::*;
pub use soil::*;
pub use solar::*;
pub use spartacus_layer_prm::*;
pub use spartacus_prm::*;
pub use stebbs_prm::*;
pub use stebbs_state::*;
pub use suews_debug::*;
pub use suews_site::*;
pub use suews_state::*;
pub use surf_store::*;
pub use timer::*;
pub use water_dist::*;
#[cfg(feature = "physics")]
pub use yaml_config::*;

/// Minimum OS thread stack size (8 MiB) for Rayon worker threads executing
/// `-frecursive` Fortran physics routines (`suews_cal_multitsteps_c` ->
/// `SUEWS_cal_multitsteps` -> `SUEWS_cal_Main` -> `SUEWS_cal_Main_impl`).
///
/// Linux `std::thread` defaults to 2 MiB worker stacks (compared with 8 MiB
/// on the main thread), which can overflow under recursive Fortran stack
/// frames on manylinux/GCC 14 builds (#2291).
pub const FORTRAN_WORKER_STACK_SIZE: usize = 8 * 1024 * 1024;

static DEFAULT_FORTRAN_POOL: std::sync::OnceLock<Result<rayon::ThreadPool, String>> =
    std::sync::OnceLock::new();

/// Execute a parallel Fortran workload on a Rayon pool whose worker threads
/// carry [`FORTRAN_WORKER_STACK_SIZE`].
///
/// - `max_workers == Some(0)` returns an error.
/// - `max_workers == Some(n)` runs inside a scoped pool of `n` workers.
/// - `max_workers == None` reuses a lazily-initialised dedicated pool
///   (honouring `RAYON_NUM_THREADS` when set) rather than Rayon's global pool,
///   which may already have been initialised with Linux's 2 MiB default stack.
pub fn run_in_fortran_pool<R, F>(max_workers: Option<usize>, op: F) -> Result<R, String>
where
    F: FnOnce() -> R + Send,
    R: Send,
{
    match max_workers {
        Some(0) => Err("max_workers must be a positive integer".to_string()),
        Some(workers) => {
            let pool = rayon::ThreadPoolBuilder::new()
                .num_threads(workers)
                .stack_size(FORTRAN_WORKER_STACK_SIZE)
                .thread_name(|idx| format!("suews-fortran-{idx}"))
                .build()
                .map_err(|e| e.to_string())?;
            Ok(pool.install(op))
        }
        None => {
            let pool = DEFAULT_FORTRAN_POOL
                .get_or_init(|| {
                    rayon::ThreadPoolBuilder::new()
                        .stack_size(FORTRAN_WORKER_STACK_SIZE)
                        .thread_name(|idx| format!("suews-fortran-{idx}"))
                        .build()
                        .map_err(|e| e.to_string())
                })
                .as_ref()
                .map_err(Clone::clone)?;
            Ok(pool.install(op))
        }
    }
}

// contract: C-ISOLATION
#[cfg(test)]
mod fortran_pool_tests {
    use super::{run_in_fortran_pool, FORTRAN_WORKER_STACK_SIZE};
    use std::collections::HashSet;

    /// Allocate `depth` recursive frames of 64 KiB each on the current thread
    /// stack, touching the buffer so the OS faults pages in and preventing
    /// tail-call or dead-store elimination.
    #[inline(never)]
    fn touch_stack_frames(depth: usize, seed: u8) -> u8 {
        let mut buf = [seed; 64 * 1024];
        buf[0] = seed.wrapping_add(depth as u8);
        buf[buf.len() - 1] = seed.wrapping_sub(depth as u8);
        let guard = std::hint::black_box(&buf);
        let edge = guard[0] ^ guard[guard.len() - 1];
        if depth <= 1 {
            edge
        } else {
            edge ^ touch_stack_frames(depth - 1, seed.wrapping_add(1))
        }
    }

    #[test]
    fn fortran_pool_rejects_zero_workers() {
        let err = run_in_fortran_pool(Some(0), || 42_usize)
            .expect_err("max_workers=Some(0) must be rejected");
        assert!(
            err.contains("positive integer"),
            "unexpected error for zero workers: {err}"
        );
    }

    #[test]
    fn fortran_pool_workers_support_3mib_stack_for_default_and_explicit_counts() {
        const _: () = assert!(FORTRAN_WORKER_STACK_SIZE >= 8 * 1024 * 1024);

        // 48 * 64 KiB = 3 MiB per worker: exceeds Linux's 2 MiB default
        // std::thread stack so an unconfigured Rayon worker would SIGSEGV.
        const FRAMES: usize = 48;

        let scoped = run_in_fortran_pool(Some(2), || {
            rayon::broadcast(|ctx| {
                let name = std::thread::current()
                    .name()
                    .unwrap_or_default()
                    .to_string();
                let checksum = touch_stack_frames(FRAMES, ctx.index() as u8);
                (ctx.index(), name, checksum)
            })
        })
        .expect("scoped Fortran Rayon pool should run");
        assert_eq!(scoped.len(), 2);
        for (idx, name, _) in &scoped {
            assert_eq!(name, &format!("suews-fortran-{idx}"));
        }

        let default_first = run_in_fortran_pool(None, || {
            rayon::broadcast(|ctx| {
                let current = std::thread::current();
                let name = current.name().unwrap_or_default().to_string();
                let checksum = touch_stack_frames(FRAMES, ctx.index() as u8);
                (ctx.index(), current.id(), name, checksum)
            })
        })
        .expect("default Fortran Rayon pool should run");
        assert!(!default_first.is_empty());
        for (idx, _, name, _) in &default_first {
            assert_eq!(name, &format!("suews-fortran-{idx}"));
        }

        // Second call reuses the lazily-initialised default pool (identical worker ThreadIds).
        let default_second = run_in_fortran_pool(None, || {
            rayon::broadcast(|ctx| {
                (
                    ctx.index(),
                    std::thread::current().id(),
                    touch_stack_frames(FRAMES, 7),
                )
            })
        })
        .expect("default Fortran Rayon pool should remain reusable");
        let first_ids: HashSet<_> = default_first.iter().map(|(_, id, _, _)| *id).collect();
        let second_ids: HashSet<_> = default_second.iter().map(|(_, id, _)| *id).collect();
        assert_eq!(second_ids, first_ids);
    }
}

// ---------------------------------------------------------------------------
// PyO3 Python extension module (`--features python` / `python-extension`)
//
// Layout of `python_bindings`:
// 1. Error mapping and zero-copy `f64` -> `bytes` marshalling helpers.
// 2. `#[pyclass]` wrappers for the state structs SuPy and its tests decode
//    from checkpoints (`OhmState`, `HydroState`, `PhenologyState`, `SnowState`).
// 3. Batch simulation entry points (`run_suews*` and direct-output
//    `run_suews*_into` with NumPy buffer validation and overlap checks).
// 4. `ohm_state_schema_version` for checkpoint payload checks.
// 5. `#[pymodule] fn suews_bridge` registration (`gil_used = true`).
// ---------------------------------------------------------------------------
#[cfg(feature = "python")]
mod python_bindings {
    use crate::*;
    #[cfg(feature = "physics")]
    use pyo3::buffer::PyBuffer;
    use pyo3::exceptions::{PyRuntimeError, PyTypeError, PyValueError};
    use pyo3::prelude::*;
    use pyo3::types::PyBytes;
    use std::collections::{BTreeMap, HashMap};

    /// Convert any [`BridgeError`] into a Python `RuntimeError` carrying its
    /// diagnostic message.
    fn map_bridge_error(err: BridgeError) -> PyErr {
        PyRuntimeError::new_err(err.to_string())
    }

    /// View a `[f64]` slice as native-endian bytes and hand it to Python as a
    /// `bytes` object. Returning bytes instead of `Vec<f64>` avoids PyO3
    /// boxing every element into a Python float (a ~4x memory blow-up for a
    /// grid-year output block, GH-1718); the Python side reconstructs the
    /// array zero-copy with `np.frombuffer(..., dtype=np.float64)`.
    fn f64s_to_pybytes(py: Python<'_>, values: &[f64]) -> Py<PyBytes> {
        // SAFETY: f64 has no padding and any byte pattern is a valid u8;
        // the slice length in bytes is exactly `size_of_val(values)`.
        let bytes: &[u8] = unsafe {
            std::slice::from_raw_parts(values.as_ptr() as *const u8, std::mem::size_of_val(values))
        };
        PyBytes::new(py, bytes).unbind()
    }

    #[pyclass(name = "OhmModel")]
    pub struct PyOhmModel {
        model: OhmModel,
    }

    #[pymethods]
    impl PyOhmModel {
        #[new]
        #[pyo3(signature = (a1, a2, a3, dt_seconds, qn1_av=0.0, dqndt=0.0, dt_since_start=0))]
        fn new(
            a1: f64,
            a2: f64,
            a3: f64,
            dt_seconds: i32,
            qn1_av: f64,
            dqndt: f64,
            dt_since_start: i32,
        ) -> Self {
            Self {
                model: OhmModel::new(a1, a2, a3, dt_seconds, qn1_av, dqndt, dt_since_start),
            }
        }

        fn step(&mut self, qn1: f64) -> PyResult<f64> {
            self.model.step(qn1).map_err(map_bridge_error)
        }

        fn state(&self) -> (f64, f64, i32, i32, f64, f64, f64) {
            let st = self.model.state();
            (
                st.qn1_av,
                st.dqndt,
                st.dt_since_start,
                st.dt_seconds,
                st.a1,
                st.a2,
                st.a3,
            )
        }
    }

    #[pyclass(name = "OhmState")]
    pub struct PyOhmState {
        state: OhmState,
    }

    #[pymethods]
    impl PyOhmState {
        #[staticmethod]
        fn default() -> PyResult<Self> {
            let state = ohm_state_default_from_fortran().map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_flat(flat: Vec<f64>) -> PyResult<Self> {
            let state = OhmState::from_flat(&flat).map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_values(values: Vec<f64>) -> PyResult<Self> {
            let state = ohm_state_from_ordered_values(&values).map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_values_payload(schema_version: u32, values: Vec<f64>) -> PyResult<Self> {
            let payload = OhmStateValuesPayload {
                schema_version,
                values,
            };
            let state = ohm_state_from_values_payload(&payload).map_err(|err| {
                PyValueError::new_err(format!("invalid OHM_STATE values payload: {err}"))
            })?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_dict(values: HashMap<String, f64>) -> PyResult<Self> {
            let mapped: BTreeMap<String, f64> = values.into_iter().collect();
            let state = ohm_state_from_map(&mapped).map_err(|err| {
                PyValueError::new_err(format!("invalid OHM_STATE field mapping: {err}"))
            })?;
            Ok(Self { state })
        }

        fn to_flat(&self) -> Vec<f64> {
            self.state.to_flat()
        }

        fn to_values(&self) -> Vec<f64> {
            ohm_state_to_ordered_values(&self.state)
        }

        fn to_values_payload(&self) -> (u32, Vec<f64>) {
            let payload = ohm_state_to_values_payload(&self.state);
            (payload.schema_version, payload.values)
        }

        fn flat_pairs(&self) -> Vec<(String, f64)> {
            let names = ohm_state_field_names();
            let values = self.state.to_flat();
            names.into_iter().zip(values).collect()
        }

        fn to_dict(&self) -> BTreeMap<String, f64> {
            ohm_state_to_map(&self.state)
        }

        fn update_from_dict(&mut self, values: HashMap<String, f64>) -> PyResult<()> {
            let mut mapped = ohm_state_to_map(&self.state);
            for (name, value) in values {
                mapped.insert(name, value);
            }

            self.state = ohm_state_from_map(&mapped).map_err(|err| {
                PyValueError::new_err(format!("invalid OHM_STATE field mapping: {err}"))
            })?;
            Ok(())
        }

        #[staticmethod]
        fn field_names() -> Vec<String> {
            ohm_state_field_names()
        }

        fn field_value(&self, name: &str) -> PyResult<f64> {
            let idx = ohm_state_field_index(name).ok_or_else(|| {
                PyValueError::new_err(format!("unknown OHM_STATE field name: {name}"))
            })?;
            Ok(self.state.to_flat()[idx])
        }

        fn set_field_value(&mut self, name: &str, value: f64) -> PyResult<()> {
            let idx = ohm_state_field_index(name).ok_or_else(|| {
                PyValueError::new_err(format!("unknown OHM_STATE field name: {name}"))
            })?;

            let mut flat = self.state.to_flat();
            flat[idx] = value;
            self.state = OhmState::from_flat(&flat).map_err(map_bridge_error)?;
            Ok(())
        }

        #[getter]
        fn qn_av(&self) -> f64 {
            self.state.qn_av
        }

        #[setter]
        fn set_qn_av(&mut self, value: f64) {
            self.state.qn_av = value;
        }

        #[getter]
        fn dqndt(&self) -> f64 {
            self.state.dqndt
        }

        #[setter]
        fn set_dqndt(&mut self, value: f64) {
            self.state.dqndt = value;
        }

        #[getter]
        fn qn_s_av(&self) -> f64 {
            self.state.qn_s_av
        }

        #[setter]
        fn set_qn_s_av(&mut self, value: f64) {
            self.state.qn_s_av = value;
        }

        #[getter]
        fn dqnsdt(&self) -> f64 {
            self.state.dqnsdt
        }

        #[setter]
        fn set_dqnsdt(&mut self, value: f64) {
            self.state.dqnsdt = value;
        }

        #[getter]
        fn a1(&self) -> f64 {
            self.state.a1
        }

        #[setter]
        fn set_a1(&mut self, value: f64) {
            self.state.a1 = value;
        }

        #[getter]
        fn a2(&self) -> f64 {
            self.state.a2
        }

        #[setter]
        fn set_a2(&mut self, value: f64) {
            self.state.a2 = value;
        }

        #[getter]
        fn a3(&self) -> f64 {
            self.state.a3
        }

        #[setter]
        fn set_a3(&mut self, value: f64) {
            self.state.a3 = value;
        }

        #[getter]
        fn t2_prev(&self) -> f64 {
            self.state.t2_prev
        }

        #[setter]
        fn set_t2_prev(&mut self, value: f64) {
            self.state.t2_prev = value;
        }

        #[getter]
        fn ws_rav(&self) -> f64 {
            self.state.ws_rav
        }

        #[setter]
        fn set_ws_rav(&mut self, value: f64) {
            self.state.ws_rav = value;
        }

        #[getter]
        fn iter_safe(&self) -> bool {
            self.state.iter_safe
        }

        #[setter]
        fn set_iter_safe(&mut self, value: bool) {
            self.state.iter_safe = value;
        }

        fn qn_surfs(&self) -> Vec<f64> {
            self.state.qn_surfs.to_vec()
        }

        fn set_qn_surfs(&mut self, values: Vec<f64>) -> PyResult<()> {
            if values.len() != NSURF {
                return Err(PyValueError::new_err(format!(
                    "qn_surfs requires length {NSURF}, got {}",
                    values.len()
                )));
            }
            self.state.qn_surfs.copy_from_slice(&values);
            Ok(())
        }

        fn dqndt_surf(&self) -> Vec<f64> {
            self.state.dqndt_surf.to_vec()
        }

        fn set_dqndt_surf(&mut self, values: Vec<f64>) -> PyResult<()> {
            if values.len() != NSURF {
                return Err(PyValueError::new_err(format!(
                    "dqndt_surf requires length {NSURF}, got {}",
                    values.len()
                )));
            }
            self.state.dqndt_surf.copy_from_slice(&values);
            Ok(())
        }

        fn qn_rav(&self) -> Vec<f64> {
            self.state.qn_rav.to_vec()
        }

        fn set_qn_rav(&mut self, values: Vec<f64>) -> PyResult<()> {
            if values.len() != NSURF {
                return Err(PyValueError::new_err(format!(
                    "qn_rav requires length {NSURF}, got {}",
                    values.len()
                )));
            }
            self.state.qn_rav.copy_from_slice(&values);
            Ok(())
        }

        fn dyn_a1(&self) -> Vec<f64> {
            self.state.dyn_a1.to_vec()
        }

        fn set_dyn_a1(&mut self, values: Vec<f64>) -> PyResult<()> {
            if values.len() != NSURF {
                return Err(PyValueError::new_err(format!(
                    "dyn_a1 requires length {NSURF}, got {}",
                    values.len()
                )));
            }
            self.state.dyn_a1.copy_from_slice(&values);
            Ok(())
        }

        fn dyn_a2(&self) -> Vec<f64> {
            self.state.dyn_a2.to_vec()
        }

        fn set_dyn_a2(&mut self, values: Vec<f64>) -> PyResult<()> {
            if values.len() != NSURF {
                return Err(PyValueError::new_err(format!(
                    "dyn_a2 requires length {NSURF}, got {}",
                    values.len()
                )));
            }
            self.state.dyn_a2.copy_from_slice(&values);
            Ok(())
        }

        fn dyn_a3(&self) -> Vec<f64> {
            self.state.dyn_a3.to_vec()
        }

        fn set_dyn_a3(&mut self, values: Vec<f64>) -> PyResult<()> {
            if values.len() != NSURF {
                return Err(PyValueError::new_err(format!(
                    "dyn_a3 requires length {NSURF}, got {}",
                    values.len()
                )));
            }
            self.state.dyn_a3.copy_from_slice(&values);
            Ok(())
        }

        fn step(
            &mut self,
            dt: i32,
            dt_since_start: i32,
            qn1: f64,
            a1: f64,
            a2: f64,
            a3: f64,
        ) -> PyResult<f64> {
            ohm_state_step(&mut self.state, dt, dt_since_start, qn1, a1, a2, a3)
                .map_err(map_bridge_error)
        }
    }

    #[pyclass(name = "HydroState")]
    pub struct PyHydroState {
        state: crate::HydroState,
    }

    #[pymethods]
    impl PyHydroState {
        #[staticmethod]
        fn default() -> PyResult<Self> {
            let state = crate::hydro_state_default_from_fortran().map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_flat(flat: Vec<f64>) -> PyResult<Self> {
            let state = crate::hydro_state_from_ordered_values(&flat).map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_values(values: Vec<f64>) -> PyResult<Self> {
            let state =
                crate::hydro_state_from_ordered_values(&values).map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_values_payload(
            schema_version: u32,
            values: Vec<f64>,
            dims: HashMap<String, Vec<usize>>,
        ) -> PyResult<Self> {
            let payload = crate::HydroStateValuesPayload {
                schema_version,
                values,
                dims: dims.into_iter().collect(),
            };
            let state = crate::hydro_state_from_values_payload(&payload).map_err(|err| {
                PyValueError::new_err(format!("invalid HYDRO_STATE values payload: {err}"))
            })?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_dict(values: HashMap<String, f64>) -> PyResult<Self> {
            let mapped: BTreeMap<String, f64> = values.into_iter().collect();
            let state = crate::hydro_state_from_map(&mapped).map_err(|err| {
                PyValueError::new_err(format!("invalid HYDRO_STATE field mapping: {err}"))
            })?;
            Ok(Self { state })
        }

        fn to_flat(&self) -> Vec<f64> {
            self.state.to_flat()
        }

        fn to_values(&self) -> Vec<f64> {
            crate::hydro_state_to_ordered_values(&self.state)
        }

        fn to_values_payload(&self) -> (u32, Vec<f64>, HashMap<String, Vec<usize>>) {
            let payload = crate::hydro_state_to_values_payload(&self.state);
            (
                payload.schema_version,
                payload.values,
                payload.dims.into_iter().collect(),
            )
        }

        fn to_dict(&self) -> BTreeMap<String, f64> {
            crate::hydro_state_to_map(&self.state)
        }

        #[staticmethod]
        fn field_names() -> PyResult<Vec<String>> {
            crate::hydro_state_field_names().map_err(map_bridge_error)
        }

        fn field_value(&self, name: &str) -> PyResult<f64> {
            crate::hydro_state_to_map(&self.state)
                .get(name)
                .copied()
                .ok_or_else(|| {
                    PyValueError::new_err(format!("unknown HYDRO_STATE field name: {name}"))
                })
        }

        fn set_field_value(&mut self, name: &str, value: f64) -> PyResult<()> {
            let mut mapped = crate::hydro_state_to_map(&self.state);
            mapped.insert(name.to_string(), value);
            self.state = crate::hydro_state_from_map(&mapped).map_err(|err| {
                PyValueError::new_err(format!("invalid HYDRO_STATE field mapping: {err}"))
            })?;
            Ok(())
        }
    }

    #[pyclass(name = "PhenologyState")]
    pub struct PyPhenologyState {
        state: PhenologyState,
    }

    #[pymethods]
    impl PyPhenologyState {
        #[staticmethod]
        fn default() -> PyResult<Self> {
            let state = phenology_state_default_from_fortran().map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_flat(flat: Vec<f64>) -> PyResult<Self> {
            let state = PhenologyState::from_flat(&flat).map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_values(values: Vec<f64>) -> PyResult<Self> {
            let state = phenology_state_from_ordered_values(&values).map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_values_payload(schema_version: u32, values: Vec<f64>) -> PyResult<Self> {
            let payload = PhenologyStateValuesPayload {
                schema_version,
                values,
            };
            let state = phenology_state_from_values_payload(&payload).map_err(|err| {
                PyValueError::new_err(format!("invalid PHENOLOGY_STATE values payload: {err}"))
            })?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_dict(values: HashMap<String, f64>) -> PyResult<Self> {
            let mapped: BTreeMap<String, f64> = values.into_iter().collect();
            let state = phenology_state_from_map(&mapped).map_err(|err| {
                PyValueError::new_err(format!("invalid PHENOLOGY_STATE field mapping: {err}"))
            })?;
            Ok(Self { state })
        }

        fn to_flat(&self) -> Vec<f64> {
            self.state.to_flat()
        }

        fn to_values(&self) -> Vec<f64> {
            phenology_state_to_ordered_values(&self.state)
        }

        fn to_values_payload(&self) -> (u32, Vec<f64>) {
            let payload = phenology_state_to_values_payload(&self.state);
            (payload.schema_version, payload.values)
        }

        fn to_dict(&self) -> BTreeMap<String, f64> {
            phenology_state_to_map(&self.state)
        }

        #[staticmethod]
        fn field_names() -> Vec<String> {
            phenology_state_field_names()
        }

        fn field_value(&self, name: &str) -> PyResult<f64> {
            let idx = phenology_state_field_index(name).ok_or_else(|| {
                PyValueError::new_err(format!("unknown PHENOLOGY_STATE field name: {name}"))
            })?;
            Ok(self.state.to_flat()[idx])
        }

        fn set_field_value(&mut self, name: &str, value: f64) -> PyResult<()> {
            let idx = phenology_state_field_index(name).ok_or_else(|| {
                PyValueError::new_err(format!("unknown PHENOLOGY_STATE field name: {name}"))
            })?;

            let mut flat = self.state.to_flat();
            flat[idx] = value;
            self.state = PhenologyState::from_flat(&flat).map_err(map_bridge_error)?;
            Ok(())
        }
    }

    #[pyclass(name = "SnowState")]
    pub struct PySnowState {
        state: SnowState,
    }

    #[pymethods]
    impl PySnowState {
        #[staticmethod]
        fn default() -> PyResult<Self> {
            let state = snow_state_default_from_fortran().map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_flat(flat: Vec<f64>) -> PyResult<Self> {
            let state = SnowState::from_flat(&flat).map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_values(values: Vec<f64>) -> PyResult<Self> {
            let state = snow_state_from_ordered_values(&values).map_err(map_bridge_error)?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_values_payload(schema_version: u32, values: Vec<f64>) -> PyResult<Self> {
            let payload = SnowStateValuesPayload {
                schema_version,
                values,
            };
            let state = snow_state_from_values_payload(&payload).map_err(|err| {
                PyValueError::new_err(format!("invalid SNOW_STATE values payload: {err}"))
            })?;
            Ok(Self { state })
        }

        #[staticmethod]
        fn from_dict(values: HashMap<String, f64>) -> PyResult<Self> {
            let mapped: BTreeMap<String, f64> = values.into_iter().collect();
            let state = snow_state_from_map(&mapped).map_err(|err| {
                PyValueError::new_err(format!("invalid SNOW_STATE field mapping: {err}"))
            })?;
            Ok(Self { state })
        }

        fn to_flat(&self) -> Vec<f64> {
            self.state.to_flat()
        }

        fn to_values(&self) -> Vec<f64> {
            snow_state_to_ordered_values(&self.state)
        }

        fn to_values_payload(&self) -> (u32, Vec<f64>) {
            let payload = snow_state_to_values_payload(&self.state);
            (payload.schema_version, payload.values)
        }

        fn to_dict(&self) -> BTreeMap<String, f64> {
            snow_state_to_map(&self.state)
        }

        #[staticmethod]
        fn field_names() -> Vec<String> {
            snow_state_field_names()
        }

        fn field_value(&self, name: &str) -> PyResult<f64> {
            let idx = snow_state_field_index(name).ok_or_else(|| {
                PyValueError::new_err(format!("unknown SNOW_STATE field name: {name}"))
            })?;
            Ok(self.state.to_flat()[idx])
        }

        fn set_field_value(&mut self, name: &str, value: f64) -> PyResult<()> {
            let idx = snow_state_field_index(name).ok_or_else(|| {
                PyValueError::new_err(format!("unknown SNOW_STATE field name: {name}"))
            })?;

            let mut flat = self.state.to_flat();
            flat[idx] = value;
            self.state = SnowState::from_flat(&flat).map_err(map_bridge_error)?;
            Ok(())
        }
    }

    #[pyfunction(name = "ohm_step")]
    fn ohm_step_py(
        dt: i32,
        dt_since_start: i32,
        qn1_av_prev: f64,
        dqndt_prev: f64,
        qn1: f64,
        a1: f64,
        a2: f64,
        a3: f64,
    ) -> PyResult<(f64, f64, f64)> {
        let out = ohm_step(dt, dt_since_start, qn1_av_prev, dqndt_prev, qn1, a1, a2, a3)
            .map_err(map_bridge_error)?;

        Ok((out.qn1_av_next, out.dqndt_next, out.qs))
    }

    // -----------------------------------------------------------------------
    // Simulation entry points, solar helper and direct-output buffer lending
    // -----------------------------------------------------------------------

    /// Compute solar azimuth and zenith angles (degrees) via the Fortran
    /// `NARP_cal_SunPosition` routine.
    #[cfg(feature = "physics")]
    #[pyfunction(name = "sunposition_calc")]
    fn sunposition_calc_py(
        year: f64,
        idectime: f64,
        utc: f64,
        lat: f64,
        lon: f64,
        alt: f64,
    ) -> PyResult<(f64, f64)> {
        let (az, zen) =
            sunposition_calc(year, idectime, utc, lat, lon, alt).map_err(map_bridge_error)?;
        Ok((az, zen))
    }

    /// Python-facing shape of one grid's kernel warnings (GH#1737):
    /// `(total, [(iy, id, it, imin, location, message), ...])`.
    #[cfg(feature = "physics")]
    type PyKernelWarnings = (usize, Vec<(i32, i32, i32, i32, String, String)>);

    /// Convert a Rust [`KernelWarnings`] buffer into the Python tuple layout
    /// consumed by `supy._run_rust.KernelWarningLog`.
    #[cfg(feature = "physics")]
    fn kernel_warnings_to_py(warnings: &KernelWarnings) -> PyKernelWarnings {
        (
            warnings.total,
            warnings
                .entries
                .iter()
                .map(|w| {
                    (
                        w.iy,
                        w.id,
                        w.it,
                        w.imin,
                        w.location.clone(),
                        w.message.clone(),
                    )
                })
                .collect(),
        )
    }

    /// Run a single-grid cold-start simulation from resolved YAML/JSON config
    /// and a flat row-major forcing vector, returning
    /// `(output_bytes, checkpoint_json, actual_len, warnings)`.
    ///
    /// Prefer [`run_suews_into_py`] (`run_suews_into`) for large runs so the
    /// kernel writes straight into caller-owned NumPy output tables.
    #[cfg(feature = "physics")]
    #[pyfunction(name = "run_suews")]
    fn run_suews_py(
        py: Python<'_>,
        config_yaml: &str,
        forcing_block: Vec<f64>,
        len_sim: usize,
    ) -> PyResult<(Py<PyBytes>, String, usize, PyKernelWarnings)> {
        let (output_block, state, timer, actual_len, warnings) =
            run_from_config_str_and_forcing(config_yaml, forcing_block, len_sim)
                .map_err(map_bridge_error)?;
        let state_json = suews_checkpoint_to_json(&state, &timer).map_err(map_bridge_error)?;
        Ok((
            f64s_to_pybytes(py, &output_block),
            state_json,
            actual_len,
            kernel_warnings_to_py(&warnings),
        ))
    }

    /// Validate a checkpoint JSON envelope against a single-grid configuration
    /// without stepping the kernel (decoder, timestep, DyOHM, EHC, and STEBBS checks).
    #[cfg(feature = "physics")]
    #[pyfunction(name = "validate_checkpoint_preflight")]
    fn validate_checkpoint_preflight_py(config_yaml: &str, state_json: &str) -> PyResult<()> {
        validate_checkpoint_for_config(config_yaml, state_json).map_err(map_bridge_error)
    }

    /// Continue a single-grid simulation from a schema-version-4 checkpoint
    /// JSON envelope, returning `(output_bytes, checkpoint_json, actual_len, warnings)`.
    #[cfg(feature = "physics")]
    #[pyfunction(name = "run_suews_with_state")]
    fn run_suews_with_state_py(
        py: Python<'_>,
        config_yaml: &str,
        forcing_block: Vec<f64>,
        len_sim: usize,
        state_json: &str,
    ) -> PyResult<(Py<PyBytes>, String, usize, PyKernelWarnings)> {
        let (output_block, state, timer, actual_len, warnings) =
            run_from_config_str_and_forcing_with_state(
                config_yaml,
                forcing_block,
                len_sim,
                state_json,
            )
            .map_err(map_bridge_error)?;
        let state_json_out = suews_checkpoint_to_json(&state, &timer).map_err(map_bridge_error)?;
        Ok((
            f64s_to_pybytes(py, &output_block),
            state_json_out,
            actual_len,
            kernel_warnings_to_py(&warnings),
        ))
    }

    /// Run multiple grid cells in parallel using Rayon thread pool.
    ///
    /// Each element of `config_jsons` is a JSON config string for one grid.
    /// `forcing_block` and `len_sim` are shared across all grids.
    /// Returns a list of `(grid_index, output_block, state_json, len_sim, warnings)`.
    #[cfg(feature = "physics")]
    #[pyfunction(name = "run_suews_multi")]
    #[pyo3(signature = (config_jsons, forcing_block, len_sim, max_workers=None))]
    fn run_suews_multi_py(
        py: Python<'_>,
        config_jsons: Vec<String>,
        forcing_block: Vec<f64>,
        len_sim: usize,
        max_workers: Option<usize>,
    ) -> PyResult<Vec<(usize, Py<PyBytes>, String, usize, PyKernelWarnings)>> {
        use rayon::prelude::*;

        if max_workers == Some(0) {
            return Err(pyo3::exceptions::PyValueError::new_err(
                "max_workers must be a positive integer",
            ));
        }

        let run_parallel = || {
            config_jsons
                .par_iter()
                .enumerate()
                .map(|(idx, config_json)| {
                    // Clone into an owned Vec<f64> per grid for sim's by-value API
                    // (c_api/driver.f95 takes forcing_flat as intent(in) and copies
                    // into its own per-call metforcing_block).
                    let forcing_copy = forcing_block.clone();
                    let (output_block, state, timer, actual_len, warnings) =
                        run_from_config_str_and_forcing(config_json, forcing_copy, len_sim)
                            .map_err(|e| format!("grid {idx}: {e}"))?;
                    let state_json = suews_checkpoint_to_json(&state, &timer)
                        .map_err(|e| format!("grid {idx}: {e}"))?;
                    Ok((idx, output_block, state_json, actual_len, warnings))
                })
                .collect()
        };

        let results: Vec<Result<(usize, Vec<f64>, String, usize, KernelWarnings), _>> =
            run_in_fortran_pool(max_workers, run_parallel)
                .map_err(pyo3::exceptions::PyRuntimeError::new_err)?;

        // Convert errors to PyResult, then box each output block as bytes
        results
            .into_iter()
            .collect::<Result<Vec<_>, String>>()
            .map_err(pyo3::exceptions::PyRuntimeError::new_err)
            .map(|list| {
                list.into_iter()
                    .map(|(idx, output_block, state_json, actual_len, warnings)| {
                        (
                            idx,
                            f64s_to_pybytes(py, &output_block),
                            state_json,
                            actual_len,
                            kernel_warnings_to_py(&warnings),
                        )
                    })
                    .collect()
            })
    }

    /// Run multiple grid cells in parallel using injected previous states.
    ///
    /// Each element of `state_jsons` must match the config at the same index.
    /// Returns a list of `(grid_index, output_block, state_json, len_sim, warnings)`.
    #[cfg(feature = "physics")]
    #[pyfunction(name = "run_suews_multi_with_state")]
    #[pyo3(signature = (config_jsons, forcing_block, len_sim, state_jsons, max_workers=None))]
    fn run_suews_multi_with_state_py(
        py: Python<'_>,
        config_jsons: Vec<String>,
        forcing_block: Vec<f64>,
        len_sim: usize,
        state_jsons: Vec<String>,
        max_workers: Option<usize>,
    ) -> PyResult<Vec<(usize, Py<PyBytes>, String, usize, PyKernelWarnings)>> {
        use rayon::prelude::*;

        if max_workers == Some(0) {
            return Err(pyo3::exceptions::PyValueError::new_err(
                "max_workers must be a positive integer",
            ));
        }
        if config_jsons.len() != state_jsons.len() {
            return Err(pyo3::exceptions::PyValueError::new_err(
                "config_jsons and state_jsons must have the same length",
            ));
        }

        let run_parallel = || {
            config_jsons
                .par_iter()
                .zip(state_jsons.par_iter())
                .enumerate()
                .map(|(idx, (config_json, state_json_in))| {
                    // Clone into an owned Vec<f64> per grid for sim's by-value API
                    // (c_api/driver.f95 takes forcing_flat as intent(in) and copies
                    // into its own per-call metforcing_block).
                    let forcing_copy = forcing_block.clone();
                    let (output_block, state, timer, actual_len, warnings) =
                        run_from_config_str_and_forcing_with_state(
                            config_json,
                            forcing_copy,
                            len_sim,
                            state_json_in,
                        )
                        .map_err(|e| format!("grid {idx}: {e}"))?;
                    let state_json = suews_checkpoint_to_json(&state, &timer)
                        .map_err(|e| format!("grid {idx}: {e}"))?;
                    Ok((idx, output_block, state_json, actual_len, warnings))
                })
                .collect()
        };

        let results: Vec<Result<(usize, Vec<f64>, String, usize, KernelWarnings), _>> =
            run_in_fortran_pool(max_workers, run_parallel)
                .map_err(pyo3::exceptions::PyRuntimeError::new_err)?;

        results
            .into_iter()
            .collect::<Result<Vec<_>, String>>()
            .map_err(pyo3::exceptions::PyRuntimeError::new_err)
            .map(|list| {
                list.into_iter()
                    .map(|(idx, output_block, state_json, actual_len, warnings)| {
                        (
                            idx,
                            f64s_to_pybytes(py, &output_block),
                            state_json,
                            actual_len,
                            kernel_warnings_to_py(&warnings),
                        )
                    })
                    .collect()
            })
    }

    /// A NumPy array lent to the kernel as one output table (gh#1849): a
    /// float64 `(nrows, ncols)` table whose element `(r, c)` lies `c * ld + r`
    /// elements after the first.
    #[cfg(feature = "physics")]
    struct LentOutput {
        buffer: PyBuffer<f64>,
        nrows: usize,
        ncols: usize,
        ld: usize,
    }

    /// Check that `obj` is a writable float64 table of shape `(nrows, ncols)`
    /// laid out column-major, so the kernel can write into it directly
    /// (gh#1849): rows adjacent, and columns `ld >= nrows` elements apart.
    /// A Fortran-ordered array (`ld == nrows`) qualifies, and so does a block
    /// of its rows such as `ar[i * n:(i + 1) * n]`, which is how several grids
    /// share one output table. `PyBuffer::get` already refuses a buffer whose
    /// item type or alignment is not f64's.
    #[cfg(feature = "physics")]
    fn lend_output_buffer(
        obj: &Bound<'_, PyAny>,
        nrows: usize,
        ncols: usize,
        name: &str,
    ) -> PyResult<LentOutput> {
        let buffer = PyBuffer::<f64>::get(obj)?;
        if buffer.readonly() {
            return Err(PyValueError::new_err(format!("{name} must be writable")));
        }
        if buffer.shape() != [nrows, ncols] {
            return Err(PyValueError::new_err(format!(
                "{name} has shape {:?}, expected [{nrows}, {ncols}]",
                buffer.shape()
            )));
        }
        // An axis of length one carries no layout, so its stride is not checked.
        let item = std::mem::size_of::<f64>() as isize;
        let strides = buffer.strides();
        let rows_adjacent = nrows <= 1 || strides[0] == item;
        let ld = match strides[1] {
            _ if ncols <= 1 => Some(nrows),
            stride if stride > 0 && stride % item == 0 => usize::try_from(stride / item).ok(),
            _ => None,
        };
        match ld {
            Some(ld) if rows_adjacent && ld >= nrows && buffer.suboffsets().is_none() => {
                Ok(LentOutput {
                    buffer,
                    nrows,
                    ncols,
                    ld,
                })
            }
            _ => Err(PyValueError::new_err(format!(
                "{name} must be column-major: a Fortran-ordered array (order=\"F\") \
                 or a block of its rows"
            ))),
        }
    }

    /// Copy the caller's forcing array into an owned row-major Rust `Vec<f64>`
    /// (gh#1849). `obj` must be a C-contiguous float64 buffer (a NumPy array
    /// with `order="C"`) of shape `(len_sim, MET_FORCING_COLS)`; it may be
    /// read-only because `copy_forcing_buffer` copies it once at the Python
    /// boundary (and `c_api/driver.f95` reads `forcing_flat` as `intent(in)`).
    /// Taking the array instead of a list avoids boxing every forcing value as
    /// a Python float.
    #[cfg(feature = "physics")]
    fn copy_forcing_buffer(obj: &Bound<'_, PyAny>, len_sim: usize) -> PyResult<Vec<f64>> {
        let buffer = PyBuffer::<f64>::get(obj).map_err(|e| {
            PyTypeError::new_err(format!("forcing_block must be a float64 array: {e}"))
        })?;
        if !buffer.is_c_contiguous() {
            return Err(PyValueError::new_err(
                "forcing_block must be C-contiguous (order=\"C\")",
            ));
        }
        if buffer.shape() != [len_sim, crate::sim::MET_FORCING_COLS] {
            return Err(PyValueError::new_err(format!(
                "forcing_block has shape {:?}, expected [{len_sim}, {}]",
                buffer.shape(),
                crate::sim::MET_FORCING_COLS
            )));
        }
        buffer.to_vec(obj.py())
    }

    /// Lend one grid's data and datetime output tables, shaped
    /// `(len_sim, OUTPUT_DATA_COLS)` and `(len_sim, OUTPUT_DATETIME_COLS)`.
    #[cfg(feature = "physics")]
    fn lend_output_pair(
        out_data: &Bound<'_, PyAny>,
        out_datetime: &Bound<'_, PyAny>,
        len_sim: usize,
    ) -> PyResult<(LentOutput, LentOutput)> {
        Ok((
            lend_output_buffer(out_data, len_sim, OUTPUT_DATA_COLS, "out_data")?,
            lend_output_buffer(out_datetime, len_sim, OUTPUT_DATETIME_COLS, "out_datetime")?,
        ))
    }

    /// Reject output tables that share memory: each is handed to the kernel
    /// as its own exclusive table, so no two may overlap.
    ///
    /// A table occupies `ncols` runs of `nrows` elements, one per column, so
    /// tables are disjoint exactly when no two of these runs overlap. Row
    /// blocks of one array interleave column by column and pass as long as
    /// their row ranges do not overlap; an overlapping row range, or a second
    /// table over the same memory, is caught as two overlapping runs.
    #[cfg(feature = "physics")]
    fn check_disjoint(tables: &[LentOutput]) -> PyResult<()> {
        let item = std::mem::size_of::<f64>();
        let mut runs: Vec<(usize, usize)> = Vec::new();
        for table in tables.iter().filter(|t| t.nrows > 0) {
            let start = table.buffer.buf_ptr() as usize;
            let overflow =
                || PyValueError::new_err("output buffer address/stride arithmetic overflow");
            let run_bytes = table.nrows.checked_mul(item).ok_or_else(overflow)?;
            for col in 0..table.ncols {
                let run_start = col
                    .checked_mul(table.ld)
                    .and_then(|offset| offset.checked_mul(item))
                    .and_then(|offset| start.checked_add(offset))
                    .ok_or_else(overflow)?;
                let run_end = run_start.checked_add(run_bytes).ok_or_else(overflow)?;
                runs.push((run_start, run_end));
            }
        }
        runs.sort_unstable();
        if runs.windows(2).any(|w| w[1].0 < w[0].1) {
            return Err(PyValueError::new_err(
                "output buffers must not share memory",
            ));
        }
        Ok(())
    }

    /// View a lent table as the output matrix the kernel writes into.
    ///
    /// # Safety
    ///
    /// `table` must have passed [`lend_output_buffer`] and, together with
    /// every other table in use, [`check_disjoint`]. Keep the buffer guard alive
    /// and the GIL held while the matrix lives. The caller must also exclude
    /// concurrent native writers: holding the GIL alone cannot stop them.
    #[cfg(feature = "physics")]
    unsafe fn output_matrix(table: &LentOutput) -> PyResult<OutputMatrix<'_>> {
        let ptr = std::ptr::NonNull::new(table.buffer.buf_ptr().cast::<f64>())
            .ok_or_else(|| PyValueError::new_err("output buffer has no memory"))?;
        // SAFETY: lend_output_buffer checked the layout NumPy reports for the
        // lent array, so every element (r, c) lies at c * ld + r inside it;
        // check_disjoint and the caller's contract give exclusive access.
        Ok(OutputMatrix::from_raw_parts(
            ptr,
            table.nrows,
            table.ncols,
            table.ld,
        ))
    }

    /// The output destination of one grid, from its lent data and datetime
    /// tables.
    ///
    /// # Safety
    ///
    /// As for [`output_matrix`], for both tables.
    #[cfg(feature = "physics")]
    unsafe fn output_buffers<'a>(
        data: &'a LentOutput,
        datetime: &'a LentOutput,
    ) -> PyResult<OutputBuffers<'a>> {
        // SAFETY: forwarded to the caller.
        Ok(OutputBuffers {
            data: output_matrix(data)?,
            datetime: output_matrix(datetime)?,
        })
    }

    /// Run one grid, writing its output straight into caller-owned NumPy
    /// arrays instead of returning a copy (gh#1849).
    ///
    /// `forcing_block` is a float64 array with `order="C"`, shaped
    /// `(len_sim, MET_FORCING_COLS)`, and is copied once for the kernel.
    /// `out_data` and `out_datetime` are float64 arrays with `order="F"`,
    /// shaped `(len_sim, OUTPUT_DATA_COLS)` and `(len_sim, OUTPUT_DATETIME_COLS)`
    /// (see `output_buffer_ncolumns`), or blocks of `len_sim` rows of taller
    /// such arrays. With `state_json`, the run continues from that checkpoint.
    /// Returns `(state_json, len_sim, warnings)`.
    #[cfg(feature = "physics")]
    #[pyfunction(name = "run_suews_into")]
    #[pyo3(signature = (config_yaml, forcing_block, len_sim, out_data, out_datetime, state_json=None))]
    fn run_suews_into_py(
        config_yaml: &str,
        forcing_block: &Bound<'_, PyAny>,
        len_sim: usize,
        out_data: &Bound<'_, PyAny>,
        out_datetime: &Bound<'_, PyAny>,
        state_json: Option<&str>,
    ) -> PyResult<(String, usize, PyKernelWarnings)> {
        let forcing_block = copy_forcing_buffer(forcing_block, len_sim)?;
        let (data, datetime) = lend_output_pair(out_data, out_datetime, len_sim)?;
        let lent = [data, datetime];
        check_disjoint(&lent)?;
        // SAFETY: both tables passed lend_output_buffer and check_disjoint,
        // outlive the run, and the GIL is held until this function returns.
        let out = unsafe { output_buffers(&lent[0], &lent[1])? };
        let result = match state_json {
            Some(state) => run_from_config_str_and_forcing_with_state_into(
                config_yaml,
                forcing_block,
                len_sim,
                state,
                out,
            ),
            None => run_from_config_str_and_forcing_into(config_yaml, forcing_block, len_sim, out),
        }
        .map_err(map_bridge_error)?;
        let state_json_out =
            suews_checkpoint_to_json(&result.state, &result.timer).map_err(map_bridge_error)?;
        Ok((
            state_json_out,
            len_sim,
            kernel_warnings_to_py(&result.warnings),
        ))
    }

    /// Run several grids in parallel (Rayon), each writing into its own
    /// caller-owned NumPy arrays as in `run_suews_into` (gh#1849).
    ///
    /// `forcing_block` is copied once from Python into an owned Rust `Vec<f64>`
    /// and cloned per grid to satisfy `sim`'s by-value parameter
    /// (`c_api/driver.f95` reads `forcing_flat` as `intent(in)` and copies it
    /// into a per-call `metforcing_block`).
    /// `out_data[i]` / `out_datetime[i]` receive grid `i`'s output; they may
    /// be row blocks of one array shared by all grids, which then holds the
    /// whole multi-grid output with no per-grid copy to join afterwards. With
    /// `state_jsons`, grid `i` continues from `state_jsons[i]`.
    /// Returns a list of `(grid_index, state_json, len_sim, warnings)`.
    #[cfg(feature = "physics")]
    #[pyfunction(name = "run_suews_multi_into")]
    #[pyo3(signature = (config_jsons, forcing_block, len_sim, out_data, out_datetime, state_jsons=None, max_workers=None))]
    fn run_suews_multi_into_py(
        config_jsons: Vec<String>,
        forcing_block: &Bound<'_, PyAny>,
        len_sim: usize,
        out_data: Vec<Bound<'_, PyAny>>,
        out_datetime: Vec<Bound<'_, PyAny>>,
        state_jsons: Option<Vec<String>>,
        max_workers: Option<usize>,
    ) -> PyResult<Vec<(usize, String, usize, PyKernelWarnings)>> {
        use rayon::prelude::*;

        if max_workers == Some(0) {
            return Err(PyValueError::new_err(
                "max_workers must be a positive integer",
            ));
        }
        let n_grid = config_jsons.len();
        if out_data.len() != n_grid
            || out_datetime.len() != n_grid
            || state_jsons.as_ref().is_some_and(|s| s.len() != n_grid)
        {
            return Err(PyValueError::new_err(
                "config_jsons, out_data, out_datetime and state_jsons must have the same length",
            ));
        }

        let forcing_block = copy_forcing_buffer(forcing_block, len_sim)?;
        let mut lent = Vec::with_capacity(2 * n_grid);
        for (data, datetime) in out_data.iter().zip(&out_datetime) {
            let (data, datetime) = lend_output_pair(data, datetime, len_sim)?;
            lent.push(data);
            lent.push(datetime);
        }
        check_disjoint(&lent)?;
        // SAFETY: every table passed lend_output_buffer and, across all
        // grids, check_disjoint, so each grid's tables are its own even when
        // the grids are row blocks of one shared array; `lent` outlives the
        // run and the GIL is held until this function returns.
        let outs = lent
            .chunks(2)
            .map(|pair| unsafe { output_buffers(&pair[0], &pair[1]) })
            .collect::<PyResult<Vec<OutputBuffers<'_>>>>()?;

        let run_parallel = || {
            outs.into_par_iter()
                .enumerate()
                .map(|(idx, out)| {
                    // Clone into an owned Vec<f64> per grid for sim's by-value API
                    // (c_api/driver.f95 takes forcing_flat as intent(in) and copies
                    // into its own per-call metforcing_block).
                    let forcing_copy = forcing_block.clone();
                    let config_json = &config_jsons[idx];
                    let result = match &state_jsons {
                        Some(states) => run_from_config_str_and_forcing_with_state_into(
                            config_json,
                            forcing_copy,
                            len_sim,
                            &states[idx],
                            out,
                        ),
                        None => run_from_config_str_and_forcing_into(
                            config_json,
                            forcing_copy,
                            len_sim,
                            out,
                        ),
                    }
                    .map_err(|e| format!("grid {idx}: {e}"))?;
                    let state_json = suews_checkpoint_to_json(&result.state, &result.timer)
                        .map_err(|e| format!("grid {idx}: {e}"))?;
                    Ok((
                        idx,
                        state_json,
                        len_sim,
                        kernel_warnings_to_py(&result.warnings),
                    ))
                })
                .collect::<Vec<Result<_, String>>>()
        };

        let results =
            run_in_fortran_pool(max_workers, run_parallel).map_err(PyRuntimeError::new_err)?;
        results
            .into_iter()
            .collect::<Result<Vec<_>, String>>()
            .map_err(PyRuntimeError::new_err)
    }

    /// Return per-group data column counts from the compiled Fortran library.
    ///
    /// Calls the Fortran C API `suews_output_group_ncolumns` which reads from
    /// the compiled `ncolumnsDataOut*` constants in `suews_ctrl_const.f95`.
    /// Returns a list of (group_name, ncols) tuples where ncols excludes the
    /// 5-column datetime prefix (except for "datetime" which returns 5).
    #[cfg(feature = "physics")]
    #[pyfunction(name = "output_group_ncolumns")]
    fn output_group_ncolumns_py() -> PyResult<Vec<(String, i32)>> {
        const N_GROUPS: usize = 13;
        let group_names: [&str; N_GROUPS] = [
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

        let mut ncols_arr = [0i32; N_GROUPS];
        let mut n_groups = 0i32;
        let mut err = 0i32;
        unsafe {
            ffi::suews_output_group_ncolumns(ncols_arr.as_mut_ptr(), &mut n_groups, &mut err);
        }
        if err != 0 {
            return Err(pyo3::exceptions::PyRuntimeError::new_err(format!(
                "suews_output_group_ncolumns failed with error code {err}"
            )));
        }
        Ok(group_names
            .iter()
            .zip(ncols_arr.iter())
            .map(|(name, &ncols)| (name.to_string(), ncols))
            .collect())
    }

    // -----------------------------------------------------------------------
    // OHM_STATE schema version, used by tests to check checkpoint payloads
    // -----------------------------------------------------------------------

    #[pyfunction(name = "ohm_state_schema_version")]
    fn ohm_state_schema_version_py() -> u32 {
        ohm_state_schema_version()
    }

    // -----------------------------------------------------------------------
    // PyO3 module registration
    // -----------------------------------------------------------------------
    // The run_suews*_into functions write into caller-owned NumPy buffers, including
    // row blocks of one array shared by parallel grids, and rely on the GIL being held
    // for the whole run, so the module is not free-threaded (gh#1849).
    #[pymodule(gil_used = true)]
    fn suews_bridge(_py: Python<'_>, m: &Bound<'_, PyModule>) -> PyResult<()> {
        m.add_class::<PyOhmModel>()?;
        m.add_class::<PyOhmState>()?;
        m.add_class::<PyHydroState>()?;
        m.add_class::<PyPhenologyState>()?;
        m.add_class::<PySnowState>()?;
        #[cfg(feature = "physics")]
        m.add_function(wrap_pyfunction!(run_suews_py, m)?)?;
        #[cfg(feature = "physics")]
        m.add_function(wrap_pyfunction!(run_suews_with_state_py, m)?)?;
        #[cfg(feature = "physics")]
        m.add_function(wrap_pyfunction!(validate_checkpoint_preflight_py, m)?)?;
        #[cfg(feature = "physics")]
        m.add_function(wrap_pyfunction!(run_suews_multi_py, m)?)?;
        #[cfg(feature = "physics")]
        m.add_function(wrap_pyfunction!(run_suews_multi_with_state_py, m)?)?;
        #[cfg(feature = "physics")]
        m.add_function(wrap_pyfunction!(run_suews_into_py, m)?)?;
        #[cfg(feature = "physics")]
        m.add_function(wrap_pyfunction!(run_suews_multi_into_py, m)?)?;
        #[cfg(feature = "physics")]
        m.add_function(wrap_pyfunction!(output_group_ncolumns_py, m)?)?;
        m.add_function(wrap_pyfunction!(ohm_step_py, m)?)?;
        #[cfg(feature = "physics")]
        m.add_function(wrap_pyfunction!(sunposition_calc_py, m)?)?;
        m.add_function(wrap_pyfunction!(ohm_state_schema_version_py, m)?)?;
        Ok(())
    }
}
