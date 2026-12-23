use clap::{Parser, Subcommand};
#[cfg(all(feature = "physics", feature = "arrow-output"))]
use std::fs;
#[cfg(all(feature = "physics", feature = "arrow-output"))]
use suews_bridge::option_codes::SmdMethod;
#[cfg(all(feature = "physics", feature = "arrow-output"))]
use suews_bridge::write_output_arrow;
#[cfg(all(feature = "physics", feature = "arrow-output"))]
use suews_bridge::{
    load_run_config, read_forcing_block, require_model_timestep, run_from_config_str_and_forcing,
    slice_forcing_to_period, validate_forcing_for_config,
};

/// What `suews-engine run` accepts, and where users should go instead.
///
/// The engine reads YAML that the SUEWS data model has already validated and
/// filled with defaults; it does not resolve user configs itself (gh#2004).
#[cfg(all(feature = "physics", feature = "arrow-output"))]
const RESOLVED_YAML_HINT: &str = "suews-engine is a developer and test binary: `suews-engine run` expects \
resolved YAML, as `suews run` hands it to the engine. To run a hand-written \
config, use `suews run <config>`, which validates and resolves it through the \
SUEWS data model first. The forcing file must already be at `model.control.tstep`: \
SuPy resamples forcing, the engine does not. Resolved site properties require finite lat, lng, alt, \
timezone, surfacearea and z. Use lng for site longitude.";

/// Text after the top-level help: the resolved-YAML pointer when this build can
/// run SUEWS, or what it lacks when it cannot.
#[cfg(all(feature = "physics", feature = "arrow-output"))]
const TOP_LEVEL_HELP: &str = RESOLVED_YAML_HINT;
#[cfg(not(all(feature = "physics", feature = "arrow-output")))]
const TOP_LEVEL_HELP: &str = "This build of suews-engine has no `run` command: `run` needs the \
`physics` and `arrow-output` features, and `physics` links the prebuilt SUEWS kernel. \
From the repository root, build the kernel with `make -C src/suews all`, then build \
the engine with `cargo build --manifest-path src/suews_bridge/Cargo.toml --features \
physics,arrow-output`. To run a config from an installed SuPy, use `suews run <config>`.";

#[derive(Debug, Parser)]
#[command(
    name = "suews-engine",
    version = env!("SUEWS_VERSION"),
    about = "SUEWS engine — Rust runtime for the SUEWS Fortran physics core",
    after_help = TOP_LEVEL_HELP
)]
struct Cli {
    #[command(subcommand)]
    command: Commands,
}

#[derive(Debug, Subcommand)]
enum Commands {
    #[cfg(all(feature = "physics", feature = "arrow-output"))]
    /// Run SUEWS from resolved YAML with `model.control.output.dir` set.
    ///
    /// The config must be resolved YAML, as `suews run` hands it to the
    /// engine. Hand-written configs go through `suews run <config>`. The
    /// forcing file must already be at `model.control.tstep`.
    ///
    /// For direct engine runs, put the destination in `model.control.output.dir`.
    /// Source YAML uses the legacy `model.control.output_file.path` only if the
    /// `output` block is absent. If the selected source directory is missing or
    /// null, the export records the working directory at export time. An explicit
    /// empty string writes beside the exported YAML, as does `.`. Buffer-only
    /// Python runs return arrays and can omit the directory.
    #[command(after_help = RESOLVED_YAML_HINT)]
    Run {
        /// Path to resolved YAML exported with `config_to_engine_yaml`.
        config: String,
    },
}

// Without `physics` and `arrow-output` the binary has no subcommands, so `Cli`
// cannot be constructed and clap exits during parsing; the code after it is
// unreachable in that build only.
#[cfg_attr(
    not(all(feature = "physics", feature = "arrow-output")),
    allow(unreachable_code, unused_variables)
)]
fn main() {
    // No subcommand: show prominent error + banner + help, then exit
    if std::env::args().len() == 1 {
        eprintln!("\x1b[1;31merror:\x1b[0m no subcommand provided. Run \x1b[1msuews-engine --help\x1b[0m; to run a config, use \x1b[1msuews run <config>\x1b[0m\n");
        print_banner();
        Cli::parse_from(["suews-engine", "--help"]);
    }

    let cli = Cli::parse();

    let code = match run(cli) {
        Ok(()) => 0,
        Err(err) => {
            eprintln!("error: {err}");
            1
        }
    };

    std::process::exit(code);
}

/// Append the resolved-YAML pointer to a config error from `run`.
#[cfg(all(feature = "physics", feature = "arrow-output"))]
fn with_resolved_yaml_hint(err: String) -> String {
    format!("{err}\nhint: {RESOLVED_YAML_HINT}")
}

#[cfg(all(feature = "physics", feature = "arrow-output"))]
fn run_physics_command(config_path: &str) -> Result<(), String> {
    let config_path = std::path::PathBuf::from(config_path);
    let config_yaml = fs::read_to_string(&config_path)
        .map_err(|e| format!("failed to read config {}: {e}", config_path.display()))?;
    let run_cfg = load_run_config(&config_path).map_err(with_resolved_yaml_hint)?;
    let output_dir = run_cfg.output_dir.as_deref().ok_or_else(|| {
        with_resolved_yaml_hint("`model.control.output.dir` is missing".to_string())
    })?;
    if run_cfg.config.smd_method != SmdMethod::Modelled.as_i32() {
        return Err("Observed soil moisture requires Python soil-content preparation; use SUEWSSimulation".into());
    }
    let forcing = read_forcing_block(&run_cfg.forcing_path)?;
    require_model_timestep(&forcing, run_cfg.timer.tstep)?;
    let forcing = slice_forcing_to_period(&forcing, &run_cfg.run_period, run_cfg.timer.tstep)?;
    validate_forcing_for_config(&forcing, &run_cfg.config)?;

    let (output_block, _state, _timer, len_sim, warnings) =
        run_from_config_str_and_forcing(&config_yaml, forcing.block, forcing.len_sim)
            .map_err(|e| with_resolved_yaml_hint(e.to_string()))?;

    for warning in &warnings.entries {
        eprintln!(
            "warning: [{:04}-{:03} {:02}:{:02}] {}: {}",
            warning.iy, warning.id, warning.it, warning.imin, warning.location, warning.message
        );
    }
    if warnings.total > warnings.entries.len() {
        eprintln!(
            "warning: {} kernel warnings raised, {} recorded (log cap)",
            warnings.total,
            warnings.entries.len()
        );
    }

    let output_path = write_output_arrow(output_dir, &output_block, len_sim)?;

    println!("simulation complete");
    println!("timesteps_processed={}", len_sim);
    println!("output_file={}", output_path.display());

    Ok(())
}

fn print_banner() {
    eprintln!("===========================================");
    eprintln!(
        "SUEWS version: {} ({})",
        env!("SUEWS_VERSION"),
        env!("SUEWS_COMMIT")
    );
    eprintln!();
    eprintln!("Website: https://suews.io/");
    eprintln!("===========================================");
    eprintln!();
}

#[cfg_attr(
    not(all(feature = "physics", feature = "arrow-output")),
    allow(unreachable_code)
)]
fn run(cli: Cli) -> Result<(), String> {
    match cli.command {
        #[cfg(all(feature = "physics", feature = "arrow-output"))]
        Commands::Run { config } => {
            print_banner();
            run_physics_command(&config)?;
        }
    }

    Ok(())
}
