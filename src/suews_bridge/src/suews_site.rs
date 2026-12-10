//! Composite site parameter container mirroring Fortran `SUEWS_SITE`.
//!
//! Aggregates the 18 site parameter member structs (`SUEWS_SITE_MEMBER_ORDER`):
//! SPARTACUS, LUMPS, EHC, SPARTACUS layers, surface storage, irrigation,
//! anthropogenic emissions, snow, conductance, all seven land-cover types,
//! building archetype and STEBBS.
//!
//! During simulation (`sim.rs`), these 18 members are concatenated into one
//! flat `[f64]` buffer accompanied by a table of contents (TOC) of `(offset,
//! length)` pairs matching `SITE_MEMBER_*` in `sim.rs` and
//! `SUEWS_CAPI_SITE_MEMBER_*` in `c_api/driver.f95`. Site-level scalars
//! (`lat`, `z`, `z0m_in`, ...) travel separately in `sim::SiteScalars`.
//!
//! Encodes to dotted flat maps (`"<member>.<field>"`) for inspection and
//! testing.

use crate::anthro_emis_prm::{
    anthro_emis_prm_default_from_fortran, anthro_emis_prm_to_map, AnthroEmisPrm,
};
use crate::building_archetype_prm::{
    building_archetype_prm_default_from_fortran, building_archetype_prm_to_map,
    BuildingArchetypePrm,
};
use crate::conductance::{
    conductance_prm_default_from_fortran, conductance_prm_to_map, ConductancePrm,
};
use crate::ehc_prm::{ehc_prm_default_from_fortran, ehc_prm_to_map, EhcPrm};
use crate::error::BridgeError;
use crate::irrigation_prm::{
    irrigation_prm_default_from_fortran, irrigation_prm_to_map, IrrigationPrm,
};
use crate::lc_bldg_prm::{lc_bldg_prm_default_from_fortran, lc_bldg_prm_to_map, LcBldgPrm};
use crate::lc_bsoil_prm::{lc_bsoil_prm_default_from_fortran, lc_bsoil_prm_to_map, LcBsoilPrm};
use crate::lc_dectr_prm::{lc_dectr_prm_default_from_fortran, lc_dectr_prm_to_map, LcDectrPrm};
use crate::lc_evetr_prm::{lc_evetr_prm_default_from_fortran, lc_evetr_prm_to_map, LcEvetrPrm};
use crate::lc_grass_prm::{lc_grass_prm_default_from_fortran, lc_grass_prm_to_map, LcGrassPrm};
use crate::lc_paved_prm::{lc_paved_prm_default_from_fortran, lc_paved_prm_to_map, LcPavedPrm};
use crate::lc_water_prm::{lc_water_prm_default_from_fortran, lc_water_prm_to_map, LcWaterPrm};
use crate::lumps::{lumps_prm_default_from_fortran, lumps_prm_to_map, LumpsPrm};
use crate::snow_prm::{snow_prm_default_from_fortran, snow_prm_to_map, SnowPrm};
use crate::spartacus_layer_prm::{
    spartacus_layer_prm_default_from_fortran, spartacus_layer_prm_to_map, SpartacusLayerPrm,
};
use crate::spartacus_prm::{
    spartacus_prm_default_from_fortran, spartacus_prm_to_map, SpartacusPrm,
};
use crate::stebbs_prm::{stebbs_prm_default_from_fortran, stebbs_prm_to_map, StebbsPrm};
use crate::surf_store::{surf_store_prm_default_from_fortran, surf_store_prm_to_map, SurfStorePrm};
use std::collections::BTreeMap;

/// Schema version for the composite [`SuewsSite`] container payload.
pub const SUEWS_SITE_SCHEMA_VERSION: u32 = 1;

const MEMBER_SPARTACUS: &str = "spartacus";
const MEMBER_LUMPS: &str = "lumps";
const MEMBER_EHC: &str = "ehc";
const MEMBER_SPARTACUS_LAYER: &str = "spartacus_layer";
const MEMBER_SURF_STORE: &str = "surf_store";
const MEMBER_IRRIGATION: &str = "irrigation";
const MEMBER_ANTHROEMIS: &str = "anthroemis";
const MEMBER_SNOW: &str = "snow";
const MEMBER_CONDUCTANCE: &str = "conductance";
const MEMBER_LC_PAVED: &str = "lc_paved";
const MEMBER_LC_BLDG: &str = "lc_bldg";
const MEMBER_LC_DECTR: &str = "lc_dectr";
const MEMBER_LC_EVETR: &str = "lc_evetr";
const MEMBER_LC_GRASS: &str = "lc_grass";
const MEMBER_LC_BSOIL: &str = "lc_bsoil";
const MEMBER_LC_WATER: &str = "lc_water";
const MEMBER_BUILDING_ARCHTYPE: &str = "building_archtype";
const MEMBER_STEBBS: &str = "stebbs";

const SUEWS_SITE_MEMBER_ORDER: [&str; 18] = [
    MEMBER_SPARTACUS,
    MEMBER_LUMPS,
    MEMBER_EHC,
    MEMBER_SPARTACUS_LAYER,
    MEMBER_SURF_STORE,
    MEMBER_IRRIGATION,
    MEMBER_ANTHROEMIS,
    MEMBER_SNOW,
    MEMBER_CONDUCTANCE,
    MEMBER_LC_PAVED,
    MEMBER_LC_BLDG,
    MEMBER_LC_DECTR,
    MEMBER_LC_EVETR,
    MEMBER_LC_GRASS,
    MEMBER_LC_BSOIL,
    MEMBER_LC_WATER,
    MEMBER_BUILDING_ARCHTYPE,
    MEMBER_STEBBS,
];

/// Schema metadata describing the 18 members and dotted field list of [`SuewsSite`].
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SuewsSiteSchema {
    pub schema_version: u32,
    pub member_names: Vec<String>,
    pub field_names: Vec<String>,
    pub member_field_counts: BTreeMap<String, usize>,
}

/// Composite parameter container holding all 18 bridged members of Fortran `SUEWS_SITE`.
#[derive(Debug, Clone, PartialEq)]
pub struct SuewsSite {
    pub spartacus: SpartacusPrm,
    pub lumps: LumpsPrm,
    pub ehc: EhcPrm,
    pub spartacus_layer: SpartacusLayerPrm,
    pub surf_store: SurfStorePrm,
    pub irrigation: IrrigationPrm,
    pub anthroemis: AnthroEmisPrm,
    pub snow: SnowPrm,
    pub conductance: ConductancePrm,
    pub lc_paved: LcPavedPrm,
    pub lc_bldg: LcBldgPrm,
    pub lc_dectr: LcDectrPrm,
    pub lc_evetr: LcEvetrPrm,
    pub lc_grass: LcGrassPrm,
    pub lc_bsoil: LcBsoilPrm,
    pub lc_water: LcWaterPrm,
    pub building_archtype: BuildingArchetypePrm,
    pub stebbs: StebbsPrm,
}

impl SuewsSite {
    fn to_nested_maps(&self) -> BTreeMap<String, BTreeMap<String, f64>> {
        let mut members = BTreeMap::new();
        members.insert(
            MEMBER_SPARTACUS.to_string(),
            spartacus_prm_to_map(&self.spartacus),
        );
        members.insert(MEMBER_LUMPS.to_string(), lumps_prm_to_map(&self.lumps));
        members.insert(MEMBER_EHC.to_string(), ehc_prm_to_map(&self.ehc));
        members.insert(
            MEMBER_SPARTACUS_LAYER.to_string(),
            spartacus_layer_prm_to_map(&self.spartacus_layer),
        );
        members.insert(
            MEMBER_SURF_STORE.to_string(),
            surf_store_prm_to_map(&self.surf_store),
        );
        members.insert(
            MEMBER_IRRIGATION.to_string(),
            irrigation_prm_to_map(&self.irrigation),
        );
        members.insert(
            MEMBER_ANTHROEMIS.to_string(),
            anthro_emis_prm_to_map(&self.anthroemis),
        );
        members.insert(MEMBER_SNOW.to_string(), snow_prm_to_map(&self.snow));
        members.insert(
            MEMBER_CONDUCTANCE.to_string(),
            conductance_prm_to_map(&self.conductance),
        );
        members.insert(
            MEMBER_LC_PAVED.to_string(),
            lc_paved_prm_to_map(&self.lc_paved),
        );
        members.insert(
            MEMBER_LC_BLDG.to_string(),
            lc_bldg_prm_to_map(&self.lc_bldg),
        );
        members.insert(
            MEMBER_LC_DECTR.to_string(),
            lc_dectr_prm_to_map(&self.lc_dectr),
        );
        members.insert(
            MEMBER_LC_EVETR.to_string(),
            lc_evetr_prm_to_map(&self.lc_evetr),
        );
        members.insert(
            MEMBER_LC_GRASS.to_string(),
            lc_grass_prm_to_map(&self.lc_grass),
        );
        members.insert(
            MEMBER_LC_BSOIL.to_string(),
            lc_bsoil_prm_to_map(&self.lc_bsoil),
        );
        members.insert(
            MEMBER_LC_WATER.to_string(),
            lc_water_prm_to_map(&self.lc_water),
        );
        members.insert(
            MEMBER_BUILDING_ARCHTYPE.to_string(),
            building_archetype_prm_to_map(&self.building_archtype),
        );
        members.insert(MEMBER_STEBBS.to_string(), stebbs_prm_to_map(&self.stebbs));
        members
    }
}

pub fn suews_site_member_names() -> Vec<String> {
    SUEWS_SITE_MEMBER_ORDER
        .iter()
        .map(|member| (*member).to_string())
        .collect()
}

pub fn suews_site_default_from_fortran() -> Result<SuewsSite, BridgeError> {
    Ok(SuewsSite {
        spartacus: spartacus_prm_default_from_fortran()?,
        lumps: lumps_prm_default_from_fortran()?,
        ehc: ehc_prm_default_from_fortran()?,
        spartacus_layer: spartacus_layer_prm_default_from_fortran()?,
        surf_store: surf_store_prm_default_from_fortran()?,
        irrigation: irrigation_prm_default_from_fortran()?,
        anthroemis: anthro_emis_prm_default_from_fortran()?,
        snow: snow_prm_default_from_fortran()?,
        conductance: conductance_prm_default_from_fortran()?,
        lc_paved: lc_paved_prm_default_from_fortran()?,
        lc_bldg: lc_bldg_prm_default_from_fortran()?,
        lc_dectr: lc_dectr_prm_default_from_fortran()?,
        lc_evetr: lc_evetr_prm_default_from_fortran()?,
        lc_grass: lc_grass_prm_default_from_fortran()?,
        lc_bsoil: lc_bsoil_prm_default_from_fortran()?,
        lc_water: lc_water_prm_default_from_fortran()?,
        building_archtype: building_archetype_prm_default_from_fortran()?,
        stebbs: stebbs_prm_default_from_fortran()?,
    })
}

pub fn suews_site_to_map(state: &SuewsSite) -> BTreeMap<String, f64> {
    let nested = state.to_nested_maps();
    let mut flat = BTreeMap::new();

    for member in SUEWS_SITE_MEMBER_ORDER {
        if let Some(fields) = nested.get(member) {
            for (field, value) in fields {
                flat.insert(format!("{member}.{field}"), *value);
            }
        }
    }

    flat
}

pub fn suews_site_field_names() -> Result<Vec<String>, BridgeError> {
    let default = suews_site_default_from_fortran()?;
    let nested = default.to_nested_maps();
    let mut names = Vec::new();

    for member in SUEWS_SITE_MEMBER_ORDER {
        if let Some(fields) = nested.get(member) {
            for field in fields.keys() {
                names.push(format!("{member}.{field}"));
            }
        }
    }

    Ok(names)
}

pub fn suews_site_schema_info() -> Result<SuewsSiteSchema, BridgeError> {
    let default = suews_site_default_from_fortran()?;
    let nested = default.to_nested_maps();

    let mut member_field_counts = BTreeMap::new();
    for member in SUEWS_SITE_MEMBER_ORDER {
        let count = nested.get(member).map_or(0, BTreeMap::len);
        member_field_counts.insert(member.to_string(), count);
    }

    Ok(SuewsSiteSchema {
        schema_version: SUEWS_SITE_SCHEMA_VERSION,
        member_names: suews_site_member_names(),
        field_names: suews_site_field_names()?,
        member_field_counts,
    })
}

// contract: C-CODEC
#[cfg(test)]
mod tests {
    use super::*;

    // SUEWS_SITE has no Fortran schema version of its own; this keeps the
    // schema built from the Fortran default site in the default test run.
    #[test]
    fn schema_info_builds_from_fortran_default() {
        let schema = suews_site_schema_info().expect("schema info should build");
        assert_eq!(schema.member_names.len(), schema.member_field_counts.len());
    }

    #[test]
    fn to_map_keys_every_field_under_its_member() {
        let mut site = suews_site_default_from_fortran().expect("default site should be available");
        site.lumps.drainrt = 0.25;
        site.lumps.veg_type = 3;
        let map = suews_site_to_map(&site);
        let names = suews_site_field_names().expect("field names should be available");
        assert_eq!(map.keys().cloned().collect::<Vec<_>>(), {
            let mut sorted = names.clone();
            sorted.sort();
            sorted
        });
        assert_eq!(map.get("lumps.drainrt"), Some(&0.25));
        assert_eq!(map.get("lumps.veg_type"), Some(&3.0));
    }

    #[test]
    fn field_names_are_prefixed_and_deterministic() {
        let names = suews_site_field_names().expect("field names should be available");
        assert!(!names.is_empty());
        assert!(names.iter().all(|name| name.contains('.')));
        assert!(names
            .iter()
            .any(|name| name.starts_with("spartacus.") && name.ends_with("air_ext_lw")));
    }
}
