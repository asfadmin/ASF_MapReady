use anyhow::{Result};
use clap::{Parser, ValueEnum};

use asf_geocode::{GeocodeOptions, Projection};
use asf_raster::ResampleMethod;

#[derive(Debug, Clone, Copy, ValueEnum)]
enum ProjectionArg {
    Auto,
    Latlon,
    Utm,
    PolarStereographic,
}

#[derive(Debug, Parser)]
#[command(name = "asf_geocode")]
#[command(about = "Geocode ASF internal rasters.")]
struct Cli {
    #[arg(short = 'p', long = "projection", value_enum)]
    projection: ProjectionArg,

    #[arg(long = "zone")]
    zone: Option<u8>,

    #[arg(long = "south")]
    south: bool,

    #[arg(long = "pixel-size")]
    pixel_size: Option<f64>,

    #[arg(long = "preserve-orientation")]
    preserve_orientation: bool,

    #[arg(value_name = "INPUT_BASE")]
    input_base: String,

    #[arg(value_name = "OUTPUT_BASE")]
    output_base: String,
}

fn main() -> Result<()> {
    let cli = Cli::parse();

    let projection = match cli.projection {
        ProjectionArg::Auto => Projection::Auto,
        ProjectionArg::Latlon => Projection::LatLon,
        ProjectionArg::Utm => Projection::Utm {
            zone: cli.zone,
            north: !cli.south,
        },
        ProjectionArg::PolarStereographic => Projection::PolarStereographic,
    };

    let options = GeocodeOptions {
        input_base: cli.input_base,
        output_base: cli.output_base,
        projection,
        pixel_size: cli.pixel_size,
        resample_method: ResampleMethod::Nearest,
        background: None,
        band: None,
        preserve_orientation: cli.preserve_orientation,
    };

    asf_geocode::geocode(&options)?;

    Ok(())
}
