use crate::ffi;
use thiserror::Error;

#[derive(Debug, Error, Clone, PartialEq, Eq)]
pub enum BridgeError {
    /// The configuration itself is refused, whatever the saved state holds.
    /// `field` is the YAML path of the value at fault, where one is known.
    #[error("{source}")]
    ConfigRefused {
        source: Box<BridgeError>,
        field: Option<String>,
    },
    #[error("invalid timestep: dt must be positive")]
    BadDt,
    #[error("invalid time: dt_since_start must be non-negative")]
    BadTime,
    #[error("invalid C buffer")]
    BadBuffer,
    #[error("invalid C buffer: {0}")]
    BadBufferDetail(String),
    #[error("invalid state payload")]
    BadState,
    #[error("checkpoint state contains {value_kind} at {path}")]
    NonFiniteCheckpointValue { path: String, value_kind: String },
    #[error("invalid checkpoint state value at {path}: expected a JSON number or null NaN marker, found {found}")]
    InvalidCheckpointValue { path: String, found: String },
    #[error("failed to serialise checkpoint state: {message}")]
    CheckpointSerialization { message: String },
    #[error(
        "legacy checkpoint schema version 1 has no elapsed timer metadata; rerun the preceding segment with checkpoint schema version 5"
    )]
    LegacyCheckpointMissingTimer,
    #[error("unsupported checkpoint schema version {found}; expected version {expected}")]
    UnsupportedCheckpointVersion { found: u64, expected: u32 },
    #[error(
        "checkpoint schema version 4 carries the AnOHM state buffers, which were removed when AnOHM (storage-heat method 3) was retired (gh#2907); rerun the preceding segment with checkpoint schema version 5 before continuing"
    )]
    LegacyAnohmCheckpoint,
    #[error(
        "unsupported stebbs_state schema version {found} (expected {expected}); \
         older checkpoints omit STEBBS buildings(:) state and cannot resume cleanly; \
         regenerate the checkpoint with the current version"
    )]
    UnsupportedStebbsStateVersion { found: u32, expected: u32 },
    #[error("invalid checkpoint envelope: {message}")]
    InvalidCheckpointEnvelope { message: String },
    #[error("simulation failed (code {code}): {message}")]
    SimulationError { code: i32, message: String },
    #[error("unknown Fortran bridge error code: {0}")]
    Unknown(i32),
}

impl BridgeError {
    pub fn from_code(code: i32) -> Self {
        match code {
            ffi::SUEWS_CAPI_BAD_DT => Self::BadDt,
            ffi::SUEWS_CAPI_BAD_TIME => Self::BadTime,
            ffi::SUEWS_CAPI_BAD_BUFFER => Self::BadBuffer,
            ffi::SUEWS_CAPI_BAD_STATE => Self::BadState,
            other => Self::Unknown(other),
        }
    }
}
