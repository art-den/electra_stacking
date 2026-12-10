use std::{path::*, io::*, fs::*};
use byteorder::{ReadBytesExt, WriteBytesExt};
use serde::*;
use tiff::{*, decoder::*, encoder::*};
use itertools::*;
use bitstream_io::{BitWriter, BitReader};
use chrono::prelude::*;
use fitsio_pure::{
    hdu::{Hdu, HduInfo},
    header::Card as FitsCard,
    image::ImageData as FitsImageData,
    image_writer::ImageWriter,
    stream::FitsReader,
    value::Value as FitsValue,
};
use regex::Regex;
use gettextrs::*;
use crate::{
    image::*,
    image_raw::*,
    fs_utils::*,
    compression::*,
    progress::*,
    calc::*,
    cameras_database::*
};

pub const FIT_EXTS: &[&str] = &["fit", "fits", "fts"];
pub const TIF_EXTS: &[&str] = &["tif", "tiff"];
pub const RAW_EXTS: &[&str] = &[
    "dng",
    "cr2", // Canon
    "nef", // Nikon
    "arw", // Sony
    "pef", // Pentax
];

fn parse_naive_date_time_str(dt_str: &str) -> Option<NaiveDateTime> {
    if dt_str.is_empty() {
        return None;
    }

    let fmt_strings = [
        "%Y:%m:%d %H:%M:%S%.f",
        "%Y:%m:%dT%H:%M:%S%.f",
        "%Y-%m-%d %H:%M:%S%.f",
        "%Y-%m-%dT%H:%M:%S%.f",
        "%Y:%m:%d %H:%M:%S",
        "%Y:%m:%dT%H:%M:%S",
        "%Y-%m-%d %H:%M:%S",
        "%Y-%m-%dT%H:%M:%S",
    ];

    fmt_strings.into_iter()
        .filter_map(|fmt|
            NaiveDateTime::parse_from_str(dt_str, fmt).ok()
        )
        .next()
}

// Camera/observatory wall-clock time (EXIF DateTimeOriginal, FITS DATE-LOC)
fn try_to_decode_local_date_time_str(dt_str: &str) -> Option<DateTime<Local>> {
    let dt = parse_naive_date_time_str(dt_str)?;
    Local.from_local_datetime(&dt).earliest()
}

// FITS DATE-OBS is UTC; may carry a trailing 'Z' or a numeric offset
fn try_to_decode_utc_date_time_str(dt_str: &str) -> Option<DateTime<Local>> {
    if let Ok(dt) = DateTime::parse_from_rfc3339(dt_str) {
        return Some(dt.with_timezone(&Local));
    }
    let dt = parse_naive_date_time_str(dt_str)?;
    Some(Utc.from_utc_datetime(&dt).with_timezone(&Local))
}

pub fn load_image_from_file(
    file_name:    &Path,
    force_as_raw: bool
) -> anyhow::Result<ImageData> {
    let ext = extract_extension(file_name);
    if is_raw_ext(ext) {
        let (raw, info) = RawImage::load(file_name)?;
        Ok(ImageData {image: RawOrImage::Raw(raw), info})
    } else if is_tiff_ext(ext) {
        if force_as_raw {
            anyhow::bail!("Image is not RAW camera file!");
        }
        load_image_from_tiff_file(file_name)
    } else if is_fits_ext(ext) {
        load_image_from_fits_file(file_name, force_as_raw)
    } else {
        err_format_not_supported(ext)
    }
}

pub fn save_image_to_file(
    image:     &Image,
    info:      &ImageInfo,
    file_name: &Path
) -> anyhow::Result<()> {
    assert!(!image.is_empty());

    let ext = extract_extension(file_name);
    if is_tiff_ext(ext) {
        save_image_to_tiff_file(image, info, file_name)
    } else if is_fits_ext(ext) {
        save_image_to_fits_file(image, info, file_name)
    } else {
        err_format_not_supported(ext)
    }
}

pub fn is_raw_ext(ext: &str) -> bool {
    RAW_EXTS.iter().any(|e| ext.eq_ignore_ascii_case(e))
}

pub fn is_tiff_ext(ext: &str) -> bool {
    TIF_EXTS.iter().any(|e| ext.eq_ignore_ascii_case(e))
}

pub fn is_fits_ext(ext: &str) -> bool {
    FIT_EXTS.iter().any(|e| ext.eq_ignore_ascii_case(e))
}

pub fn is_source_file_name(file_name: &Path) -> bool {
    let ext = extract_extension(file_name);
    is_raw_ext(ext) ||
    is_tiff_ext(ext) ||
    is_fits_ext(ext)
}

pub enum RawOrImage {
    Image(Image),
    Raw(RawImage),
}

pub struct ImageData {
    pub image: RawOrImage,
    pub info: ImageInfo,
}

fn err_format_not_supported<R>(ext: &str) -> anyhow::Result<R> {
    Err(anyhow::anyhow!("Image format `{}` is not supported", ext))
}

#[derive(Default, Serialize, Deserialize, Clone, Debug)]
pub struct ImageInfo {
    /// Full file name
    pub file_name: PathBuf,

    /// Width in pixels
    pub width: usize,

    /// Height in pixels
    pub height: usize,

    /// Datetime from Exif/FITS keyword or from file mtime
    pub file_time: Option<DateTime<Local>>,

    /// Type of CFA pattern
    pub cfa_type: Option<CfaType>,

    /// ISO or gain
    pub iso: Option<u32>,

    /// Exposure time in seconds
    pub exp: Option<f64>,

    /// F-number (4.0 for f/4)
    pub fnumber: Option<f32>,

    /// Focal len in millimeters
    pub focal_len: Option<f32>,

    /// Camera name
    pub camera: Option<String>,

    /// Lens or telescope
    pub lens: Option<String>,
}


fn load_src_file_info(
    file_name:    &Path,
    fn_extractor: &FromFileNameInfoExtractor
) -> anyhow::Result<ImageInfo> {
    let ext = extract_extension(file_name);
    let mut result = if is_raw_ext(ext) {
        load_src_file_info_raw(file_name)
    } else if is_tiff_ext(ext) {
        load_src_file_info_tiff(file_name)
    } else if is_fits_ext(ext) {
        load_src_file_info_fits(file_name)
    } else {
        err_format_not_supported(ext)
    }?;

    if result.exp.is_none() {
        result.exp = fn_extractor.extract_exp(file_name)
    }

    if result.iso.is_none() {
        result.iso = fn_extractor.extract_gain(file_name)
    }

    Ok(result)
}

struct FromFileNameInfoExtractor {
    gain_re: Regex,
    exp_ms_re: Regex,
}

impl FromFileNameInfoExtractor {
    fn new() -> Self {
        Self {
            gain_re: Regex::new(r"(?i)gain=(\d+)").unwrap(),
            exp_ms_re: Regex::new(r"(?i)exposure=(\d+(?:\.\d+))ms").unwrap(),
        }
    }

    fn extract_gain(&self, file_name: &Path) -> Option<u32> {
        self.gain_re.captures(file_name.to_str().unwrap_or(""))
            .and_then(|cs| cs.get(1))
            .and_then(|c| c.as_str().parse::<u32>().ok())
    }

    fn extract_exp(&self, file_name: &Path) -> Option<f64> {
        self.exp_ms_re.captures(file_name.to_str().unwrap_or(""))
            .and_then(|cs| cs.get(1))
            .and_then(|c| c.as_str().parse::<f64>().ok())
            .map(|v| v / 1000.0)
    }
}

pub fn load_src_file_info_for_files(
    file_names:   &[PathBuf],
    is_cancelled: &IsCancelledFun,
    progress:     &ProgressTs,
) -> anyhow::Result<Vec<ImageInfo>> {
    let mut result = Vec::new();
    progress.lock().unwrap().stage("Loading short file information...");
    progress.lock().unwrap().set_total(file_names.len());
    let fn_extractor = FromFileNameInfoExtractor::new();
    for file_name in file_names {
        if is_cancelled() {
            anyhow::bail!(gettext("Cancelled"));
        }
        let item = load_src_file_info(file_name, &fn_extractor)?;
        progress.lock().unwrap().progress(true, file_name.to_str().unwrap_or(""));
        result.push(item);
    }
    Ok(result)
}

/*****************************************************************************/

// RAW format

pub fn load_src_file_info_raw(file_name: &Path) -> anyhow::Result<ImageInfo> {
    let mut file = std::fs::File::open(file_name)?;
    let raw_data = rawloader::decode_exif_only(&mut file)?;
    let mut iso = None;
    let mut exp = None;
    let mut file_time = None;
    let mut fnumber = None;
    let mut camera = None;
    let mut focal_len = None;
    let mut lens = None;
    if let Some(exif) = &raw_data.exif {
        iso = exif.get_uint(rawloader::Tag::ISOSpeed);
        exp = exif.get_rational(rawloader::Tag::ExposureTime).map(|v| v as f64);
        fnumber = exif.get_rational(rawloader::Tag::FNumber);
        camera = exif.get_str(rawloader::Tag::Model).map(|v| v.to_string());
        focal_len = exif.get_rational(rawloader::Tag::FocalLength);
        lens = exif.get_str(rawloader::Tag::LensModel).map(|v| v.to_string());
        if let Some(time_str) = exif.get_str(rawloader::Tag::DateTimeOriginal) {
            file_time = try_to_decode_local_date_time_str(time_str);
        }
    }

    // time from fs
    if file_time.is_none() {
        file_time = file.metadata()
            .ok()
            .and_then(|t| t.created().ok())
            .map(|st| st.into());
    }

    let cfa = Cfa::from_str(&raw_data.cropped_cfa().name);
    let cfa_type = match cfa {
        Cfa::Pattern(p) => Some(p.pattern_type),
        _ => None,
    };

    Ok(ImageInfo {
        file_name: file_name.to_path_buf(),
        file_time,
        width: raw_data.width,
        height: raw_data.height,
        iso,
        exp,
        cfa_type,
        fnumber,
        focal_len,
        camera,
        lens,
    })
}

pub fn load_raw_file(file_name: &Path) -> anyhow::Result<(RawImage, ImageInfo)> {
    let ext = extract_extension(file_name);
    if is_raw_ext(ext) {
        return RawImage::load(file_name);
    } else if is_fits_ext(ext) {
        let result = load_image_from_fits_file(file_name, true)?;
        if let ImageData { image: RawOrImage::Raw(raw), info } = result {
            return Ok((raw, info));
        }
    }

    anyhow::bail!("This file is not supported as RAW");
}

/*****************************************************************************/

// TIFF format

pub fn load_src_file_info_tiff(file_name: &Path) -> anyhow::Result<ImageInfo> {
    let mut reader = BufReader::new(File::open(file_name)?);
    let mut decoder = Decoder::new(&mut reader)?;

    let gray_or_rgb = matches!(decoder.colortype()?, ColorType::Gray(_)|ColorType::RGB(_));
    if !gray_or_rgb {
        anyhow::bail!("Color type is not supported")
    }

    let (width, height) = decoder.dimensions()?;

    let mut file_time = None;

    // 0x9003 = DateTimeOriginal
    let time_str = decoder.get_tag_ascii_string(tags::Tag::Unknown(0x9003));
    if let Ok(time_str) = time_str {
        file_time = try_to_decode_local_date_time_str(&time_str);
    }

    if file_time.is_none() {
        let file = reader.into_inner();
        file_time = file.metadata()
            .ok()
            .and_then(|t| t.created().ok())
            .map(|st| st.into());
    }

    Ok(ImageInfo {
        file_name: file_name.to_path_buf(),
        file_time,
        width: width as usize,
        height: height as usize,
        .. Default::default()
    })
}

pub fn load_image_from_tiff_file(file_name: &Path) -> anyhow::Result<ImageData> {
    fn assign_img_data<S: Copy>(
        src:    &[S],
        img:    &mut Image,
        is_rgb: bool,
        cvt:    fn (from: S) -> f32
    ) -> anyhow::Result<()> {
        if is_rgb {
            for (dr, dg, db, (sr, sg, sb))
            in izip!(img.r.iter_mut(), img.g.iter_mut(), img.b.iter_mut(), src.iter().tuples()) {
                *dr = cvt(*sr);
                *dg = cvt(*sg);
                *db = cvt(*sb);
            }
        } else {
            for (d, s) in img.l.iter_mut().zip(src.iter()) {
                *d = cvt(*s);
            }
        }
        Ok(())
    }

    let file = BufReader::new(File::open(file_name)?);
    let mut decoder = Decoder::new(file)?;

    let (width, height) = decoder.dimensions()?;

    let (mut image, is_rgb) = match decoder.colortype()? {
        ColorType::Gray(_) => {
            (Image::new_grey(width as Crd, height as Crd), false)
        }
        ColorType::RGB(_) => {
            (Image::new_color(width as Crd, height as Crd), true)
        }
        ct =>
            anyhow::bail!("Color type {:?} unsupported", ct)
    };

    let img_res = decoder.read_image()?;

    match img_res {
        DecodingResult::U8(data) =>
            assign_img_data(
                &data,
                &mut image,
                is_rgb,
                |v| v as f32 / u8::MAX as f32
            ),

        DecodingResult::U16(data) =>
            assign_img_data(
                &data,
                &mut image,
                is_rgb,
                |v| (v as f64 / u16::MAX as f64) as f32
            ),

        DecodingResult::U32(data) =>
            assign_img_data(
                &data,
                &mut image,
                is_rgb,
                |v| (v as f64 / u32::MAX as f64) as f32
            ),

        DecodingResult::F32(data) =>
            assign_img_data(
                &data,
                &mut image,
                is_rgb,
                |v| v
            ),

        DecodingResult::F64(data) =>
            assign_img_data(
                &data,
                &mut image,
                is_rgb,
                |v| v as f32
            ),

        _ =>
            Err(anyhow::anyhow!("Format unsupported"))
    }?;

    Ok(ImageData{
        image: RawOrImage::Image(image),
        info: Default::default()
    })
}

pub fn save_grayscale_image_to_tiff_file(
    image:     &ImageLayerF32,
    info:      &ImageInfo,
    file_name: &Path
) -> anyhow::Result<()> {
    assert!(!image.is_empty());
    let mut file = BufWriter::new(File::create(file_name)?);
    let mut encoder = TiffEncoder::new(&mut file)?;
    let mut tiff = encoder.new_image::<colortype::Gray32Float>(
        image.width() as u32,
        image.height() as u32
    )?;
    write_info_into_tiff(tiff.encoder(), info)?;
    tiff.write_data(image.iter().as_slice())?;
    Ok(())
}

pub fn save_image_to_tiff_file(
    image:     &Image,
    info:      &ImageInfo,
    file_name: &Path
) -> anyhow::Result<()> {
    assert!(!image.is_empty());

    let mut file = BufWriter::new(File::create(file_name)?);
    let mut encoder = TiffEncoder::new(&mut file)?;
    if image.is_greyscale() {
        let mut tiff = encoder.new_image::<colortype::Gray32Float>(
            image.width() as u32,
            image.height() as u32
        )?;
        write_info_into_tiff(tiff.encoder(), info)?;
        tiff.write_data(image.l.iter().as_slice())?;
    }
    else if image.is_rgb() {
        let data: Vec<_> = izip!(image.r.iter(), image.g.iter(), image.b.iter())
            .map(|(r, g, b)| [*r, *g, *b])
            .flatten()
            .collect();
        let mut tiff = encoder.new_image::<colortype::RGB32Float>(
            image.width() as u32,
            image.height() as u32
        )?;
        write_info_into_tiff(tiff.encoder(), info)?;
        tiff.write_data(&data)?;
    } else {
        panic!("Internal error");
    }
    Ok(())
}

pub fn save_image_to_tiff16_file(
    image:     &Image,
    info:      &ImageInfo,
    file_name: &Path
) -> anyhow::Result<()> {
    assert!(!image.is_empty());

    let mut file = BufWriter::new(File::create(file_name)?);
    let mut encoder = TiffEncoder::new(&mut file)?;
    if image.is_greyscale() {
        let mut tiff = encoder.new_image::<colortype::Gray32Float>(
            image.width() as u32,
            image.height() as u32
        )?;
        write_info_into_tiff(tiff.encoder(), info)?;
        tiff.write_data(image.l.iter().as_slice())?;
    }
    else if image.is_rgb() {
        let data: Vec<_> = izip!(image.r.iter(), image.g.iter(), image.b.iter())
            .map(|(r, g, b)| [(*r * 65535.0) as u16, (*g * 65535.0) as u16, (*b * 65535.0) as u16])
            .flatten()
            .collect();
        let mut tiff = encoder.new_image::<colortype::RGB16>(
            image.width() as u32,
            image.height() as u32
        )?;
        write_info_into_tiff(tiff.encoder(), info)?;
        tiff.write_data(&data)?;
    } else {
        panic!("Internal error");
    }
    Ok(())
}


fn write_info_into_tiff<W: Write + Seek, K: TiffKind>(
    enc:  &mut tiff::encoder::DirectoryEncoder<W, K>,
    info: &ImageInfo
) -> anyhow::Result<()> {
    use tiff::tags::*;

    enc.write_tag(
        Tag::Software,
        format!(
            "{} v{}",
            env!("CARGO_PKG_NAME"),
            env!("CARGO_PKG_VERSION")
        ).as_str()
    )?;

    if let Some(exp_time) = info.exp {
        enc.write_tag(Tag::Unknown(0x829a), &[exp_time as u32, 1_u32][..])?;
    }
    Ok(())
}

/*****************************************************************************/

// FITS format

/// Width, height and is_color_image of a 2D or 3-plane RGB image HDU
/// (plain or tile-compressed)
fn fits_image_shape(hdu: &Hdu) -> Option<(usize, usize, bool)> {
    let naxes = match &hdu.info {
        HduInfo::Primary { naxes, .. } | HduInfo::Image { naxes, .. } => naxes,
        HduInfo::CompressedImage { znaxes, .. } => znaxes,
        _ => return None,
    };
    match *naxes.as_slice() {
        [width, height] => Some((width, height, false)),
        [width, height, 3] => Some((width, height, true)),
        _ => None,
    }
}

/// Opens a FITS file and reads headers up to the first supported image HDU,
/// leaving the reader at its data: (reader, hdu, width, height, is_color_image)
fn open_fits_image(
    file_name: &Path
) -> anyhow::Result<(FitsReader<File>, Hdu, usize, usize, bool)> {
    let mut reader = FitsReader::open(file_name)?;
    while let Some(hdu) = reader.next_hdu()? {
        if let Some((width, height, is_color_image)) = fits_image_shape(hdu) {
            let hdu = hdu.clone();
            return Ok((reader, hdu, width, height, is_color_image));
        }
    }
    anyhow::bail!("Supported image HDU not found in FITS file")
}

/// Header keywords of a FITS HDU, read as cfitsio reads them
struct FitsKeys<'a>(&'a [FitsCard]);

impl FitsKeys<'_> {
    fn value(&self, key: &str) -> Option<&FitsValue> {
        self.0.iter().find(|c| c.keyword_str() == key)?.value.as_ref()
    }

    fn f64(&self, key: &str) -> Option<f64> {
        match self.value(key)? {
            FitsValue::Integer(v) => Some(*v as f64),
            FitsValue::Float(v) => Some(*v),
            FitsValue::String(v) => v.trim().parse().ok(),
            _ => None,
        }
    }

    fn f32(&self, key: &str) -> Option<f32> {
        self.f64(key).map(|v| v as f32)
    }

    fn string(&self, key: &str) -> Option<String> {
        match self.value(key)? {
            FitsValue::String(v) => Some(v.clone()),
            FitsValue::Integer(v) => Some(v.to_string()),
            FitsValue::Float(v) => Some(v.to_string()),
            FitsValue::Logical(v) => Some(if *v { "T" } else { "F" }.to_string()),
            _ => None,
        }
    }
}

/// Maximum sample value of the image's type as cfitsio reports it
/// (`fits_get_img_equivtype`: BITPIX, or the integer type that integral
/// BSCALE/BZERO map it to); 1.0 for floating-point data
fn fits_image_type_max(hdu: &Hdu) -> f64 {
    let bitpix = match &hdu.info {
        HduInfo::Primary { bitpix, .. } | HduInfo::Image { bitpix, .. } => *bitpix,
        HduInfo::CompressedImage { zbitpix, .. } => *zbitpix,
        _ => return 1.0,
    };
    let keys = FitsKeys(&hdu.cards);
    let bscale = keys.f64("BSCALE").unwrap_or(1.0);
    let bzero = keys.f64("BZERO").unwrap_or(0.0);
    let type_max = |bitpix| match bitpix {
        8 => u8::MAX as f64,
        10 => i8::MAX as f64,
        16 => i16::MAX as f64,
        20 => u16::MAX as f64,
        32 => i32::MAX as f64,
        40 => u32::MAX as f64,
        64 => i64::MAX as f64,
        _ => 1.0,
    };
    if bscale == 1.0 && bzero == 0.0 {
        return type_max(bitpix);
    }
    let (min_val, max_val) = match bitpix {
        8 => (0.0, 255.0),
        16 => (-32768.0, 32767.0),
        32 => (-2147483648.0, 2147483647.0),
        _ => return type_max(bitpix),
    };
    let (min_val, max_val) = if bscale >= 0.0 {
        (bzero + bscale * min_val, bzero + bscale * max_val)
    } else {
        (bzero + bscale * max_val, bzero + bscale * min_val)
    };
    let int_zero = if bzero < 2147483648.0 { bzero as i64 } else { 0 };
    let equiv_type =
        if bzero != 2147483648.0 && (int_zero as f64 != bzero || bscale as i64 as f64 != bscale) {
            -32 // scaled to floating point
        } else if min_val == -128.0 && max_val == 127.0 {
            10
        } else if min_val >= -32768.0 && max_val <= 32767.0 {
            16
        } else if min_val >= 0.0 && max_val <= 65535.0 {
            20
        } else if min_val >= -2147483648.0 && max_val <= 2147483647.0 {
            32
        } else if min_val >= 0.0 && max_val < 4294967296.0 {
            40
        } else {
            -64
        };
    type_max(equiv_type)
}

/// Image samples as f32 with BZERO/BSCALE applied, as cfitsio reads them
/// as TFLOAT (no BLANK checks; unscaled values are converted unchanged)
fn read_fits_image_f32(reader: &mut FitsReader<File>, hdu: &Hdu) -> anyhow::Result<Vec<f32>> {
    let keys = FitsKeys(&hdu.cards);
    let bscale = keys.f64("BSCALE").unwrap_or(1.0);
    let bzero = keys.f64("BZERO").unwrap_or(0.0);
    if let HduInfo::Primary { bitpix: 8 | 16 | -32, naxes }
         | HduInfo::Image { bitpix: 8 | 16 | -32, naxes } = &hdu.info {
        // Samples convert to f32 exactly: decode straight into the result
        let mut data = vec![0.0; naxes.iter().product()];
        reader.read_image_into_f32(&mut data)?;
        if bscale != 1.0 || bzero != 0.0 {
            data.iter_mut().for_each(|x| *x = (*x as f64 * bscale + bzero) as f32);
        }
        return Ok(data);
    }
    let raw = reader.read_image()?;
    if bscale == 1.0 && bzero == 0.0 {
        return Ok(match raw {
            FitsImageData::U8(v) => v.iter().map(|&x| x as f32).collect(),
            FitsImageData::I16(v) => v.iter().map(|&x| x as f32).collect(),
            FitsImageData::I32(v) => v.iter().map(|&x| x as f32).collect(),
            FitsImageData::I64(v) => v.iter().map(|&x| x as f32).collect(),
            FitsImageData::F32(v) => v,
            FitsImageData::F64(v) => v.iter().map(|&x| x as f32).collect(),
        });
    }
    let scale = |x: f64| (x * bscale + bzero) as f32;
    Ok(match raw {
        FitsImageData::U8(v) => v.iter().map(|&x| scale(x as f64)).collect(),
        FitsImageData::I16(v) => v.iter().map(|&x| scale(x as f64)).collect(),
        FitsImageData::I32(v) => v.iter().map(|&x| scale(x as f64)).collect(),
        FitsImageData::I64(v) => v.iter().map(|&x| scale(x as f64)).collect(),
        FitsImageData::F32(v) => v.into_iter().map(|x| scale(x as f64)).collect(),
        FitsImageData::F64(v) => v.iter().map(|&x| scale(x)).collect(),
    })
}

fn load_src_file_info_from_fits_hdu(
    hdu:       &Hdu,
    file_name: &Path,
    width:     usize,
    height:    usize
) -> ImageInfo {
    let keys = FitsKeys(&hdu.cards);
    let exp_time = keys.f64("EXPTIME");
    let gain = keys.f32("GAIN");
    let bayer = keys.string("BAYERPAT");
    let camera = keys.string("INSTRUME")
        .or_else(|| keys.string("CAMERA"));
    let focal_len = keys.f32("FOCALLEN");
    let focal_ratio = keys.f32("FOCRATIO");
    let lens = keys.string("TELESCOP");

    let file_time = keys.string("DATE-LOC")
        .and_then(|v| try_to_decode_local_date_time_str(&v))
        .or_else(|| keys.string("DATE-OBS")
            .and_then(|v| try_to_decode_utc_date_time_str(&v)))
        .or_else(|| get_file_time(file_name).ok() );

    ImageInfo {
        file_name: file_name.to_path_buf(),
        width,
        height,
        file_time,
        iso: gain.map(|v| v as u32),
        exp: exp_time,
        cfa_type: bayer.and_then(|v| CfaType::from_string(&v)),
        fnumber: focal_ratio,
        focal_len,
        camera,
        lens
    }
}



pub fn load_src_file_info_fits(file_name: &Path) -> anyhow::Result<ImageInfo> {
    let (_, image_hdu, width, height, ..) = open_fits_image(file_name)?;
    Ok(load_src_file_info_from_fits_hdu(
        &image_hdu,
        file_name,
        width,
        height
    ))
}

pub fn load_image_from_fits_file(
    file_name:    &Path,
    force_as_raw: bool
) -> anyhow::Result<ImageData> {
    let (mut reader, image_hdu, width, height, is_color_image) = open_fits_image(file_name)?;
    let info = load_src_file_info_from_fits_hdu(&image_hdu, file_name, width, height);
    let camera_params = find_camera_params(info.camera.as_deref());

    if !is_color_image && (info.cfa_type.is_some() || camera_params.is_some() || force_as_raw) {
        let max = fits_image_type_max(&image_hdu);

        let ct = info.cfa_type.or_else(|| camera_params.and_then(|(_, ct, _)| ct));
        let black = FitsKeys(&image_hdu.cards).f32("BLKLEVEL").unwrap_or(0.0);

        let raw_info = RawImageInfo {
            width: info.width as Crd,
            height: info.height as Crd,
            max_values: [max as f32, max as f32, max as f32, max as f32],
            black_values: [black, black, black, black],
            wb: camera_params.map(|(wb, _, _)| wb).unwrap_or([1.0, 1.0, 1.0, 1.0]),
            cam_to_rgb: camera_params.and_then(|(_, _, ccm)| ccm.copied()),
            cfa: Cfa::from_cfa_type(ct),
            camera: info.camera.clone(),
            exposure: info.exp.map(|v| v as f32),
            iso: info.iso,
        };

        let data = read_fits_image_f32(&mut reader, &image_hdu)?;
        let image = ImageLayerF32::new_from_vec(width as Crd, height as Crd, data);

        let raw = RawImage {
            info: raw_info,
            data: image,
        };
        return Ok(ImageData{
            image: RawOrImage::Raw(raw),
            info
        })
    }

    if force_as_raw {
        anyhow::bail!("Image is not RAW camera file!");
    }

    let mut image = Image::new();

    let mut data = read_fits_image_f32(&mut reader, &image_hdu)?;
    if is_color_image {
        let b_data = data.split_off(2 * width * height);
        let g_data = data.split_off(width * height);
        let r_data = data;

        image.r = ImageLayerF32::new_from_vec(width as Crd, height as Crd, r_data);
        image.g = ImageLayerF32::new_from_vec(width as Crd, height as Crd, g_data);
        image.b = ImageLayerF32::new_from_vec(width as Crd, height as Crd, b_data);
    } else {
        image.l = ImageLayerF32::new_from_vec(width as Crd, height as Crd, data);
    }

    let max = image.l.iter()
        .chain(image.r.iter())
        .chain(image.g.iter())
        .chain(image.b.iter())
        .copied()
        .max_by(cmp_f32)
        .unwrap_or(0.0);

    if max > 1.0 {
        image.mult_f32(1.0 / max);
    }

    Ok(ImageData{
        image: RawOrImage::Image(image),
        info
    })
}

pub fn save_image_to_fits_file(
    image:     &Image,
    info:      &ImageInfo,
    file_name: &Path
) -> anyhow::Result<()> {
    let width = image.width() as usize;
    let height = image.height() as usize;

    // NAXIS1 first
    let dimensions = if image.is_rgb() {
        vec![width, height, 3]
    } else {
        vec![width, height]
    };

    let mut keys = Vec::new();

    if let Some(exp) = info.exp {
        keys.push(FitsCard::new("EXPTIME", FitsValue::Float(exp))?);
    }

    if let Some(camera) = &info.camera {
        keys.push(FitsCard::new("INSTRUME", FitsValue::String(camera.clone()))?);
    }

    if let Some(lens) = &info.lens {
        keys.push(FitsCard::new("TELESCOP", FitsValue::String(lens.clone()))?);
    }

    keys.push(FitsCard::new("ROWORDER", FitsValue::String("TOP-DOWN".into()))?);

    let file = BufWriter::new(File::create(file_name)?);
    let mut writer = ImageWriter::primary(file, -32, &dimensions, &keys)?;

    if image.is_rgb() {
        writer.write_samples(image.r.as_slice())?;
        writer.write_samples(image.g.as_slice())?;
        writer.write_samples(image.b.as_slice())?;
    } else {
        writer.write_samples(image.l.as_slice())?;
    };

    writer.finish()?.flush()?;

    Ok(())
}

/*****************************************************************************/

/// Internal compressed format.
/// Returns compression coefficient
pub fn save_image_into_internal_format(
    image:     &Image,
    file_name: &Path
) -> anyhow::Result<f64> {
    assert!(!image.is_empty());

    let mut file = BufWriter::with_capacity(1024 * 256, File::create(file_name)?);
    let mut writer = BitWriter::endian(&mut file, bitstream_io::BigEndian);

    let bytes_put_in_stream = if image.is_rgb() {
        let mut r_writer = ValuesCompressor::new();
        let mut g_writer = ValuesCompressor::new();
        let mut b_writer = ValuesCompressor::new();

        for (_, _, r, g, b) in image.iter_rgb_crd() {
            r_writer.write_f32(r, &mut writer)?;
            g_writer.write_f32(g, &mut writer)?;
            b_writer.write_f32(b, &mut writer)?;
        }

        r_writer.flush(&mut writer)?;
        g_writer.flush(&mut writer)?;
        b_writer.flush(&mut writer)?;
        image.width() * image.height() * std::mem::size_of::<f32>() as Crd * 3
    } else {
        let mut l_writer = ValuesCompressor::new();
        for l in image.l.iter() {
            l_writer.write_f32(*l, &mut writer)?;
        }
        l_writer.flush(&mut writer)?;
        image.width() * image.height() * std::mem::size_of::<f32>() as Crd
    };
    write_end_marker(&mut writer)?;
    writer.flush()?;

    let bytes_saved = file.seek(SeekFrom::End(0))?;
    let compression_coeff = if bytes_saved != 0 {
        bytes_put_in_stream as f64 / bytes_saved as f64
    } else {
        0.0
    };

    Ok(compression_coeff)
}

pub fn save_calibr_format_file(raw: &RawImage, file_name: &Path) -> anyhow::Result<()> {
    let mut file = BufWriter::new(File::create(file_name)?);
    raw.info.write_to(&mut file)?;
    let mut writer = BitWriter::endian(&mut file, bitstream_io::BigEndian);
    let mut compr = ValuesCompressor::new();
    for v in raw.data.iter() {
        compr.write_f32(*v, &mut writer)?;
    }
    compr.flush(&mut writer)?;
    write_end_marker(&mut writer)?;
    writer.flush()?;
    Ok(())
}

pub fn save_master_format_file(
    raw: &RawImage,
    file_name: &Path,
    master_info: &MasterFileInfo
) -> anyhow::Result<()> {
    let mut file = BufWriter::new(File::create(file_name)?);
    master_info.write_to(&mut file)?;
    raw.info.write_to(&mut file)?;
    for v in raw.data.iter() { file.write_f32::<byteorder::BigEndian>(*v)?; }
    Ok(())
}

pub fn load_master_format_file(file_name: &Path) -> anyhow::Result<RawImage> {
    let mut file = std::io::BufReader::new(std::fs::File::open(file_name)?);

    // skip master file header
    let sig_len = leb128::read::unsigned(&mut file)?;
    file.seek_relative(sig_len as i64)?;
    let header_len = leb128::read::unsigned(&mut file)?;
    file.seek_relative(header_len as i64)?;

    let info = RawImageInfo::read_from(&mut file)?;
    let mut image = ImageLayerF32::new(info.width, info.height);
    for v in image.iter_mut() { *v = file.read_f32::<byteorder::BigEndian>()?; }
    Ok(RawImage{
        info,
        data: image
    })
}

pub struct InternalFormatReader {
    reader: BitReader<BufReader<File>, bitstream_io::BigEndian>,
    r: ValuesDecompressor,
    g: ValuesDecompressor,
    b: ValuesDecompressor,
    l: ValuesDecompressor
}

impl InternalFormatReader {
    pub fn new(file_name: &Path) -> anyhow::Result<InternalFormatReader> {
        let file = BufReader::with_capacity(1024*256, File::open(file_name)?);
        let reader = BitReader::endian(file, bitstream_io::BigEndian);
        Ok(InternalFormatReader {
            reader,
            r: ValuesDecompressor::new(),
            g: ValuesDecompressor::new(),
            b: ValuesDecompressor::new(),
            l: ValuesDecompressor::new(),
        })
    }

    pub fn get_rgb(&mut self) -> anyhow::Result<(f32, f32, f32)> {
        Ok((
            self.r.read_f32(&mut self.reader)?,
            self.g.read_f32(&mut self.reader)?,
            self.b.read_f32(&mut self.reader)?,
        ))
    }

    pub fn get_l(&mut self) -> anyhow::Result<f32> {
        Ok(self.l.read_f32(&mut self.reader)?)
    }
}

#[derive(Serialize, Deserialize, PartialEq)]
pub struct MasterFileInfo {
    pub files:     Vec<PathBuf>,
    pub calc_opts: CalcOpts,
}

impl MasterFileInfo {
    const MASTER_FILE_SIG: &[u8] = b"master-file-5";

    pub fn read_from(file_name: &Path) -> anyhow::Result<MasterFileInfo> {
        let mut file = std::io::BufReader::new(std::fs::File::open(file_name)?);
        let sig_len = leb128::read::unsigned(&mut file)? as usize;
        if sig_len > 42 { anyhow::bail!("Wrong signature length"); }
        let mut sig = vec![0; sig_len];
        file.read_exact(&mut sig)?;
        if sig != Self::MASTER_FILE_SIG { anyhow::bail!("Wrong file format"); }
        let header_len = leb128::read::unsigned(&mut file)? as usize;
        let mut buf = vec![0; header_len];
        file.read_exact(&mut buf)?;
        let header_str = std::str::from_utf8(buf.as_slice())?;
        Ok(serde_json::from_str(header_str)?)
    }

    pub fn write_to<W: Write>(&self, dst: &mut W) -> anyhow::Result<()> {
        leb128::write::unsigned(dst, Self::MASTER_FILE_SIG.len() as u64)?;
        dst.write_all(Self::MASTER_FILE_SIG)?;
        let header = serde_json::to_string(&self).unwrap();
        leb128::write::unsigned(dst, header.len() as u64)?;
        dst.write_all(header.as_bytes())?;
        Ok(())
    }
}

#[derive(Serialize, Deserialize, Clone, Debug, Default)]
pub struct RawImageInfo {
    pub width: Crd,
    pub height: Crd,
    pub max_values: [f32; 4],
    pub black_values: [f32; 4],
    pub wb: [f32; 4],
    pub cam_to_rgb: Option<[f32; 9]>,
    pub cfa: Cfa,
    pub camera: Option<String>,
    pub exposure: Option<f32>,
    pub iso: Option<u32>,
}

impl RawImageInfo {
    const CALIBR_FILE_SIG: &[u8] = b"calibr-file-5";

    pub fn read_from<R: Read>(src: &mut R) -> anyhow::Result<RawImageInfo> {
        let sig_len = leb128::read::unsigned(src)? as usize;
        if sig_len > 42 { anyhow::bail!("Wrong signature length"); }
        let mut sig = vec![0; sig_len];
        src.read_exact(&mut sig)?;
        if sig != Self::CALIBR_FILE_SIG { anyhow::bail!("Wrong file format"); }
        let header_len = leb128::read::unsigned(src)? as usize;
        let mut buf = vec![0; header_len];
        src.read_exact(&mut buf)?;
        let header_str = std::str::from_utf8(buf.as_slice())?;
        Ok(serde_json::from_str(header_str)?)
    }

    pub fn write_to<W: Write>(&self, dst: &mut W) -> anyhow::Result<()> {
        leb128::write::unsigned(dst, Self::CALIBR_FILE_SIG.len() as u64)?;
        dst.write_all(Self::CALIBR_FILE_SIG)?;
        let header = serde_json::to_string(&self).unwrap();
        leb128::write::unsigned(dst, header.len() as u64)?;
        dst.write_all(header.as_bytes())?;
        Ok(())
    }

    pub fn check_is_compatible(&self, other: &RawImageInfo) -> bool {
        self.width == other.width &&
        self.height == other.height &&
        self.cfa == other.cfa
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn write_mono_fits_u8(path: &Path) {
        // Empty primary HDU, then the image in an IMAGE extension
        let file = File::create(path).unwrap();
        let file = ImageWriter::primary(file, 8, &[], &[]).unwrap().finish().unwrap();
        let mut ext = ImageWriter::image_extension(file, 8, &[5, 3], &[]).unwrap();
        ext.write_samples(&[0u8, 64, 128, 192, 255, 10, 20, 30, 40, 50]).unwrap();
        ext.write_samples(&[0u8; 5]).unwrap();
        ext.finish().unwrap();
    }

    #[test]
    fn fits_bitpix8_raw_branch_uses_unsigned_byte_max() {
        let path = std::env::temp_dir().join(format!(
            "electra_bitpix8_test_{}_{}.fits",
            std::process::id(),
            std::time::SystemTime::now()
                .duration_since(std::time::UNIX_EPOCH)
                .unwrap()
                .as_nanos()
        ));
        write_mono_fits_u8(&path);
        let res = load_image_from_fits_file(&path, true);
        let _ = std::fs::remove_file(&path);

        let image_data = res.unwrap();
        let RawOrImage::Raw(raw) = image_data.image else {
            panic!("expected raw image on raw branch");
        };
        assert_eq!(raw.info.max_values[0], u8::MAX as f32);
    }

    #[test]
    fn local_datetime_str_keeps_wall_clock_time() {
        // Wall time must be displayed unchanged (regression only detectable on non-UTC machines)
        let parsed = try_to_decode_local_date_time_str("2024:01:01 20:00:00").unwrap();
        assert_eq!(parsed.format("%Y-%m-%d %H:%M:%S").to_string(), "2024-01-01 20:00:00");
        // colon date with 'T' separator must keep parsing
        assert!(try_to_decode_local_date_time_str("2024:01:01T12:00:00").is_some());
    }

    #[test]
    fn utc_datetime_str_accepts_trailing_z() {
        // 2024-01-01T12:00:00.123Z == epoch millis 1704110400123, timezone-independent check
        let parsed = try_to_decode_utc_date_time_str("2024-01-01T12:00:00.123Z").unwrap();
        assert_eq!(parsed.timestamp_millis(), 1_704_110_400_123);
        // no 'Z' -> still UTC, fractional seconds of any length
        let plain = try_to_decode_utc_date_time_str("2024-01-01T12:00:00").unwrap();
        assert_eq!(plain.timestamp_millis(), 1_704_110_400_000);
        let frac = try_to_decode_utc_date_time_str("2024-01-01T12:00:00.123456").unwrap();
        assert_eq!(frac.timestamp_millis(), 1_704_110_400_123);
    }
}
