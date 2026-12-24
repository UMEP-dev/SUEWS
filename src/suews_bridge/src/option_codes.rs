//! Integer selector codes shared with module_ctrl_const_options and the Python schema.

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum NetRadiationMethod {
    Observed = 0,
    LdownObserved = 1,
    LdownCloud = 2,
    LdownAir = 3,
    LdownSurface = 11,
    LdownCloudSurface = 12,
    LdownAirSurface = 13,
    LdownZenith = 100,
    LdownCloudZenith = 200,
    LdownAirZenith = 300,
    LdownSsObserved = 1001,
    LdownSsCloud = 1002,
    LdownSsAir = 1003,
}

impl NetRadiationMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

impl TryFrom<i32> for NetRadiationMethod {
    type Error = i32;

    fn try_from(code: i32) -> Result<Self, Self::Error> {
        match code {
            0 => Ok(Self::Observed),
            1 => Ok(Self::LdownObserved),
            2 => Ok(Self::LdownCloud),
            3 => Ok(Self::LdownAir),
            11 => Ok(Self::LdownSurface),
            12 => Ok(Self::LdownCloudSurface),
            13 => Ok(Self::LdownAirSurface),
            100 => Ok(Self::LdownZenith),
            200 => Ok(Self::LdownCloudZenith),
            300 => Ok(Self::LdownAirZenith),
            1001 => Ok(Self::LdownSsObserved),
            1002 => Ok(Self::LdownSsCloud),
            1003 => Ok(Self::LdownSsAir),
            _ => Err(code),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum StorageHeatMethod {
    Observed = 0,
    Ohm = 1,
    Anohm = 3,
    Estm = 4,
    Ehc = 5,
    Dyohm = 6,
    Stebbs = 7,
    DyohmBuilding = 8,
}

impl StorageHeatMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

impl TryFrom<i32> for StorageHeatMethod {
    type Error = i32;

    fn try_from(code: i32) -> Result<Self, Self::Error> {
        match code {
            0 => Ok(Self::Observed),
            1 => Ok(Self::Ohm),
            3 => Ok(Self::Anohm),
            4 => Ok(Self::Estm),
            5 => Ok(Self::Ehc),
            6 => Ok(Self::Dyohm),
            7 => Ok(Self::Stebbs),
            8 => Ok(Self::DyohmBuilding),
            _ => Err(code),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum OhmIncQf {
    Exclude = 0,
    Include = 1,
}

impl OhmIncQf {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

impl TryFrom<i32> for OhmIncQf {
    type Error = i32;

    fn try_from(code: i32) -> Result<Self, Self::Error> {
        match code {
            0 => Ok(Self::Exclude),
            1 => Ok(Self::Include),
            _ => Err(code),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum DiagFlag {
    Off = 0,
    On = 1,
}

impl DiagFlag {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

impl TryFrom<i32> for DiagFlag {
    type Error = i32;

    fn try_from(code: i32) -> Result<Self, Self::Error> {
        match code {
            0 => Ok(Self::Off),
            1 => Ok(Self::On),
            _ => Err(code),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum StebbsMethod {
    None = 0,
    Default = 1,
    Provided = 2,
}

impl StebbsMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

impl TryFrom<i32> for StebbsMethod {
    type Error = i32;

    fn try_from(code: i32) -> Result<Self, Self::Error> {
        match code {
            0 => Ok(Self::None),
            1 => Ok(Self::Default),
            2 => Ok(Self::Provided),
            _ => Err(code),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum RcMethod {
    Default = 0,
    Provided = 1,
    Parameterise = 2,
}

impl RcMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

impl TryFrom<i32> for RcMethod {
    type Error = i32;

    fn try_from(code: i32) -> Result<Self, Self::Error> {
        match code {
            0 => Ok(Self::Default),
            1 => Ok(Self::Provided),
            2 => Ok(Self::Parameterise),
            _ => Err(code),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum SetpointMethod {
    Constant = 0,
    Dependent = 1,
    Scheduled = 2,
}

impl SetpointMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

impl TryFrom<i32> for SetpointMethod {
    type Error = i32;

    fn try_from(code: i32) -> Result<Self, Self::Error> {
        match code {
            0 => Ok(Self::Constant),
            1 => Ok(Self::Dependent),
            2 => Ok(Self::Scheduled),
            _ => Err(code),
        }
    }
}

/// `SnowUse`, mirroring `SNOW_*` in `module_ctrl_const_options`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum SnowUse {
    Disabled = 0,
    Enabled = 1,
}

impl SnowUse {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// `SMDMethod`, mirroring `SMD_*`. The kernel reads the deficit from forcing
/// for any code above `Modelled`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum SmdMethod {
    Modelled = 0,
    Observed = 1,
}

impl SmdMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// `WaterUseMethod`, mirroring `WATER_USE_*`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum WaterUseMethod {
    Modelled = 0,
    Observed = 1,
}

impl WaterUseMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// `EvapMethod`, mirroring `EVAP_*`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum EvapMethod {
    Rutter = 1,
    Shuttleworth = 2,
}

impl EvapMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// `LAImethod`, mirroring `LAI_*`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum LaiMethod {
    Observed = 0,
    Modelled = 1,
}

impl LaiMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// `EHCSurfaceCoupling`, mirroring `EHC_COUPLING_*`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum EhcSurfaceCoupling {
    Explicit = 0,
    Implicit = 1,
}

impl EhcSurfaceCoupling {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// `control_ehc_stability`, mirroring `EHC_STABILITY_*`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum EhcStabilityControl {
    Off = 0,
    Relax = 1,
    Secant = 2,
}

impl EhcStabilityControl {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

impl TryFrom<i32> for EhcStabilityControl {
    type Error = i32;

    fn try_from(code: i32) -> Result<Self, Self::Error> {
        match code {
            0 => Ok(Self::Off),
            1 => Ok(Self::Relax),
            2 => Ok(Self::Secant),
            _ => Err(code),
        }
    }
}

/// `RoughLenMomMethod`, mirroring `Z0M_*`. Code 5 is reserved and has no
/// kernel scheme.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum MomentumRoughnessMethod {
    Fixed = 1,
    Variable = 2,
    Macdonald = 3,
    LambdapDependent = 4,
}

impl MomentumRoughnessMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// `RoughLenHeatMethod`, mirroring `Z0H_*`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum HeatRoughnessMethod {
    Brutsaert = 1,
    Kawai = 2,
    VoogtGrimmond = 3,
    Kanda = 4,
    Adaptive = 5,
}

impl HeatRoughnessMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// `StabilityMethod`, mirroring `STABILITY_*`. Codes 0 and 1 are reserved
/// and have no kernel scheme.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum StabilityMethod {
    Hoegstrom = 2,
    CampbellNorman = 3,
    BusingerHoegstrom = 4,
    ChengBrutsaert = 5,
}

impl StabilityMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// `RSLMethod`, mirroring `RSL_METHOD_*`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum RslMethod {
    Most = 0,
    /// Harman and Finnigan (2007, 2008) roughness sublayer (gh#2921).
    HF08 = 1,
    Variable = 2,
}

impl RslMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// `RSLLevel`, mirroring `RSL_LEVEL_*`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum RslLevel {
    None = 0,
    Basic = 1,
    Detailed = 2,
}

impl RslLevel {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// `FAIMethod`, mirroring `FAI_*`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum FaiMethod {
    Observed = 0,
    Modelled = 1,
}

impl FaiMethod {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// Whether the storage scheme uses DyOHM on any surface.
pub fn is_dyohm(code: i32) -> bool {
    matches!(
        StorageHeatMethod::try_from(code),
        Ok(StorageHeatMethod::Dyohm | StorageHeatMethod::Stebbs | StorageHeatMethod::DyohmBuilding)
    )
}

// `EmissionsMethod`, mirroring the `EMISSIONS_*`, `QF_HEAT_*` and `BIOCO2_*`
// constants and the `emissions_*` functions in `module_ctrl_const_options`.
// Two codes stand alone; every other valid code is packed as
// `EMISSIONS_PACK_BASE * biogenic + heat`, where the units digit (`QfHeat`)
// picks the anthropogenic heat basis and whether anthropogenic CO2 is
// detailed (4 to 6) or QF-linked (1 to 3), and the tens digit (`BioCo2`)
// picks the biogenic CO2 scheme. Read packed codes through the functions
// below, never by digit arithmetic at the call site.

pub const EMISSIONS_OBSERVED: i32 = 0;
pub const EMISSIONS_STEBBS: i32 = 7;
pub const EMISSIONS_PACK_BASE: i32 = 10;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum QfHeat {
    L11 = 1,
    J11 = 2,
    L11Updated = 3,
    L11Detailed = 4,
    J11Detailed = 5,
    L11UpdatedDetailed = 6,
}

impl QfHeat {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(i32)]
pub enum BioCo2 {
    None = 0,
    Rectangular = 1,
    BelluccoLocal = 2,
    BelluccoGeneral = 3,
    Conductance = 4,
}

impl BioCo2 {
    pub const fn as_i32(self) -> i32 {
        self as i32
    }
}

/// Units digit of an `EmissionsMethod` code (heat basis and CO2 detail).
/// Rust `%` truncates like Fortran `MOD`, so negative codes match the kernel.
pub const fn emissions_heat(code: i32) -> i32 {
    code % EMISSIONS_PACK_BASE
}

/// Tens digit of an `EmissionsMethod` code (biogenic CO2 scheme), with the
/// same truncation as Fortran integer division.
pub const fn emissions_biogenic(code: i32) -> i32 {
    code / EMISSIONS_PACK_BASE
}

/// True for the thirty modelled codes 1 to 6, 11 to 16, ..., 41 to 46.
pub const fn emissions_is_packed(code: i32) -> bool {
    let heat = emissions_heat(code);
    let biogenic = emissions_biogenic(code);
    heat >= QfHeat::L11.as_i32()
        && heat <= QfHeat::L11UpdatedDetailed.as_i32()
        && biogenic >= BioCo2::None.as_i32()
        && biogenic <= BioCo2::Conductance.as_i32()
}

/// Heat basis named by the units digit (`L11`, `J11` or `L11Updated`; the
/// detailed digits share their basis), or `None` outside 1 to 6.
pub const fn emissions_qf_basis(code: i32) -> Option<QfHeat> {
    let heat = emissions_heat(code);
    if heat == QfHeat::L11.as_i32() || heat == QfHeat::L11Detailed.as_i32() {
        Some(QfHeat::L11)
    } else if heat == QfHeat::J11.as_i32() || heat == QfHeat::J11Detailed.as_i32() {
        Some(QfHeat::J11)
    } else if heat == QfHeat::L11Updated.as_i32() || heat == QfHeat::L11UpdatedDetailed.as_i32() {
        Some(QfHeat::L11Updated)
    } else {
        None
    }
}

/// True when the units digit asks for detailed anthropogenic CO2 (4 to 6).
pub const fn emissions_qf_detailed(code: i32) -> bool {
    let heat = emissions_heat(code);
    heat >= QfHeat::L11Detailed.as_i32() && heat <= QfHeat::L11UpdatedDetailed.as_i32()
}

/// True for every code above the plain QF range, i.e. 11 and over.
pub const fn emissions_has_co2(code: i32) -> bool {
    code > EMISSIONS_PACK_BASE
}

/// True when a packed code selects the biogenic CO2 scheme `scheme`.
pub const fn emissions_uses_bioco2(code: i32, scheme: BioCo2) -> bool {
    emissions_is_packed(code) && emissions_biogenic(code) == scheme.as_i32()
}

// contract: C-BIND, C-SCHEMA
#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn storage_heat_method_round_trip_and_reject_unknown() {
        let variants = [
            (StorageHeatMethod::Observed, 0),
            (StorageHeatMethod::Ohm, 1),
            (StorageHeatMethod::Anohm, 3),
            (StorageHeatMethod::Estm, 4),
            (StorageHeatMethod::Ehc, 5),
            (StorageHeatMethod::Dyohm, 6),
            (StorageHeatMethod::Stebbs, 7),
            (StorageHeatMethod::DyohmBuilding, 8),
        ];
        for (variant, code) in variants {
            assert_eq!(variant.as_i32(), code);
            assert_eq!(StorageHeatMethod::try_from(code), Ok(variant));
        }
        for code in [i32::MIN, -999, -1, 2, 3, 4, 5, 6, 7, 8, 9, i32::MAX] {
            if !variants.iter().any(|(_, known)| *known == code) {
                assert_eq!(StorageHeatMethod::try_from(code), Err(code));
            }
        }
    }

    #[test]
    fn ohm_inc_qf_round_trip_and_reject_unknown() {
        let variants = [(OhmIncQf::Exclude, 0), (OhmIncQf::Include, 1)];
        for (variant, code) in variants {
            assert_eq!(variant.as_i32(), code);
            assert_eq!(OhmIncQf::try_from(code), Ok(variant));
        }
        for code in [i32::MIN, -999, -1, 2, 3, 4, 5, 6, 7, 8, 9, i32::MAX] {
            if !variants.iter().any(|(_, known)| *known == code) {
                assert_eq!(OhmIncQf::try_from(code), Err(code));
            }
        }
    }

    #[test]
    fn diag_flag_round_trip_and_reject_unknown() {
        let variants = [(DiagFlag::Off, 0), (DiagFlag::On, 1)];
        for (variant, code) in variants {
            assert_eq!(variant.as_i32(), code);
            assert_eq!(DiagFlag::try_from(code), Ok(variant));
        }
        for code in [i32::MIN, -999, -1, 2, 3, 4, 5, 6, 7, 8, 9, i32::MAX] {
            if !variants.iter().any(|(_, known)| *known == code) {
                assert_eq!(DiagFlag::try_from(code), Err(code));
            }
        }
    }

    #[test]
    fn stebbs_method_round_trip_and_reject_unknown() {
        let variants = [
            (StebbsMethod::None, 0),
            (StebbsMethod::Default, 1),
            (StebbsMethod::Provided, 2),
        ];
        for (variant, code) in variants {
            assert_eq!(variant.as_i32(), code);
            assert_eq!(StebbsMethod::try_from(code), Ok(variant));
        }
        for code in [i32::MIN, -999, -1, 2, 3, 4, 5, 6, 7, 8, 9, i32::MAX] {
            if !variants.iter().any(|(_, known)| *known == code) {
                assert_eq!(StebbsMethod::try_from(code), Err(code));
            }
        }
    }

    #[test]
    fn ehc_stability_control_round_trip_and_reject_unknown() {
        let variants = [
            (EhcStabilityControl::Off, 0),
            (EhcStabilityControl::Relax, 1),
            (EhcStabilityControl::Secant, 2),
        ];
        for (variant, code) in variants {
            assert_eq!(variant.as_i32(), code);
            assert_eq!(EhcStabilityControl::try_from(code), Ok(variant));
        }
        for code in [i32::MIN, -999, -1, 3, 4, i32::MAX] {
            assert_eq!(EhcStabilityControl::try_from(code), Err(code));
        }
    }

    #[test]
    fn rc_method_round_trip_and_reject_unknown() {
        let variants = [
            (RcMethod::Default, 0),
            (RcMethod::Provided, 1),
            (RcMethod::Parameterise, 2),
        ];
        for (variant, code) in variants {
            assert_eq!(variant.as_i32(), code);
            assert_eq!(RcMethod::try_from(code), Ok(variant));
        }
        for code in [i32::MIN, -999, -1, 2, 3, 4, 5, 6, 7, 8, 9, i32::MAX] {
            if !variants.iter().any(|(_, known)| *known == code) {
                assert_eq!(RcMethod::try_from(code), Err(code));
            }
        }
    }

    #[test]
    fn setpoint_method_round_trip_and_reject_unknown() {
        let variants = [
            (SetpointMethod::Constant, 0),
            (SetpointMethod::Dependent, 1),
            (SetpointMethod::Scheduled, 2),
        ];
        for (variant, code) in variants {
            assert_eq!(variant.as_i32(), code);
            assert_eq!(SetpointMethod::try_from(code), Ok(variant));
        }
        for code in [i32::MIN, -999, -1, 2, 3, 4, 5, 6, 7, 8, 9, i32::MAX] {
            if !variants.iter().any(|(_, known)| *known == code) {
                assert_eq!(SetpointMethod::try_from(code), Err(code));
            }
        }
    }

    #[test]
    fn dyohm_membership() {
        for code in -1..=9 {
            assert_eq!(is_dyohm(code), [6, 7, 8].contains(&code));
        }
    }

    #[test]
    fn emissions_decoding_matches_the_literal_sets() {
        // The literal ranges and lists the kernel and bridge used before the
        // codes were named, checked over a range that covers negative and
        // out-of-range codes as well as the valid ones.
        let packed: Vec<i32> = (0..=4)
            .flat_map(|b| (1..=6).map(move |h| 10 * b + h))
            .collect();
        for code in -300..=300 {
            let sub = code % 10;
            assert_eq!(emissions_is_packed(code), packed.contains(&code), "{code}");
            assert_eq!(emissions_has_co2(code), code >= 11, "{code}");
            assert_eq!(
                emissions_qf_detailed(code),
                (4..=6).contains(&sub),
                "{code}"
            );
            assert_eq!(
                emissions_qf_basis(code) == Some(QfHeat::L11),
                matches!(sub, 1 | 4),
                "{code}"
            );
            assert_eq!(
                emissions_qf_basis(code) == Some(QfHeat::J11),
                matches!(sub, 2 | 5),
                "{code}"
            );
            assert_eq!(
                emissions_qf_basis(code) == Some(QfHeat::L11Updated),
                matches!(sub, 3 | 6),
                "{code}"
            );
            for (scheme, lo) in [
                (BioCo2::Rectangular, 11),
                (BioCo2::BelluccoLocal, 21),
                (BioCo2::BelluccoGeneral, 31),
                (BioCo2::Conductance, 41),
            ] {
                assert_eq!(
                    emissions_uses_bioco2(code, scheme),
                    (lo..=lo + 5).contains(&code),
                    "{code}"
                );
            }
        }
    }
}
