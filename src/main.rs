#![windows_subsystem = "windows"]

use chrono::{DateTime, Duration as ChronoDuration, Local, NaiveDate, NaiveTime, TimeZone};
use eframe::egui::{self, Color32, RichText};
use egui_plot::{HLine, Line, Plot, PlotPoints, Points};
use serde::{Deserialize, Serialize};
use tray_icon::{Icon, TrayIconBuilder};
use std::collections::{BTreeMap, HashSet};
use std::sync::mpsc::{channel, Receiver, Sender};
use std::sync::{Arc, Mutex};
use std::time::{Duration, Instant};

const ORANGE: Color32 = Color32::from_rgb(255, 140, 0);
const LIGHT_ORANGE: Color32 = Color32::from_rgb(255, 232, 204);
const WHITE: Color32 = Color32::WHITE;
const DARK_BG: Color32 = Color32::from_rgb(24, 24, 27);

const LOW_COLOR: Color32 = Color32::from_rgb(211, 47, 47);
const NORMAL_COLOR: Color32 = Color32::from_rgb(76, 175, 80);
const HIGH_COLOR: Color32 = ORANGE;

const LOW_LIMIT: f64 = 3.9;
const HIGH_LIMIT: f64 = 10.0;

const ZERO_BELOW: f64 = 7.0;
const TARGET: f64 = 6.0;
const FORECAST_TARGET: f64 = 8.0;
const BASAL_COUNTS_IN_CALC: bool = false;
const INPUT_WINDOW_MIN: i64 = 120;
const ADD_DOSE_WINDOW_MIN: i64 = 12 * 60;
const MAX_UNITS: f64 = 100.0;
const INSULIN_KEEP_SEC: i64 = 7 * 24 * 3600;
const CAL_INPUT_WINDOW_MIN: i64 = 60;
const CAL_MATCH_MIN: i64 = 10;
const CAL_LAST_N: usize = 5;
const CAL_MAX_AGE_SEC: i64 = 24 * 3600;
const MAX_CAL: f64 = 3.0;
const REFRESH_SECS: u64 = 60;
const HISTORY_FULL: u32 = 2016;
const HISTORY_LIGHT: u32 = 36;
const HISTORY_KEEP_MS: i64 = 7 * 24 * 3600 * 1000;
const FULL_RELOAD_SECS: u64 = 1800;
const FONT_FILE: &str = "segoeui.ttf";

const VERSION: &str = "0.2";
const CARB_G_PER_XE: f64 = 12.0;
const CARB_ACTIVE_MIN: f64 = 240.0;
const MAX_CARBS: f64 = 500.0;
const CARB_ONSET_MIN: f64 = 15.0;
const CARB_PEAK_MIN: f64 = 60.0;
const DOUBLE_DOSE_MIN: i64 = 30;
const TREND_WINDOW_MIN: i64 = 15;
const TREND_HORIZON_MIN: f64 = 30.0;
const TREND_MAX_ADJ: f64 = 1.5;

#[derive(Serialize, Deserialize, Clone)]
struct CalPair {
    ts: i64,
    meter: f64,
    cgm: f64,
}

#[derive(Serialize, Deserialize, Clone, Copy, PartialEq, Eq, Default, Debug)]
enum InsulinKind {
    UltraRapid,
    #[default]
    Rapid,
    Short,
    Intermediate,
    Long,
    UltraLong,
}

impl InsulinKind {
    const ALL: [InsulinKind; 6] = [
        InsulinKind::UltraRapid,
        InsulinKind::Rapid,
        InsulinKind::Short,
        InsulinKind::Intermediate,
        InsulinKind::Long,
        InsulinKind::UltraLong,
    ];

    fn label(self) -> &'static str {
        match self {
            InsulinKind::UltraRapid => "UltraRapid",
            InsulinKind::Rapid => "Rapid",
            InsulinKind::Short => "Short",
            InsulinKind::Intermediate => "Intermediate",
            InsulinKind::Long => "Long",
            InsulinKind::UltraLong => "UltraLong",
        }
    }

    fn onset_min(self) -> f64 {
        match self {
            InsulinKind::UltraRapid => 5.0,
            InsulinKind::Rapid => 15.0,
            InsulinKind::Short => 30.0,
            InsulinKind::Intermediate => 120.0,
            InsulinKind::Long => 120.0,
            InsulinKind::UltraLong => 360.0,
        }
    }

    fn peak_min(self) -> Option<f64> {
        match self {
            InsulinKind::UltraRapid => Some(75.0),
            InsulinKind::Rapid => Some(90.0),
            InsulinKind::Short => Some(150.0),
            InsulinKind::Intermediate => Some(420.0),
            InsulinKind::Long | InsulinKind::UltraLong => None,
        }
    }

    fn duration_min(self) -> f64 {
        match self {
            InsulinKind::UltraRapid => 270.0,
            InsulinKind::Rapid => 240.0,
            InsulinKind::Short => 390.0,
            InsulinKind::Intermediate => 840.0,
            InsulinKind::Long => 1440.0,
            InsulinKind::UltraLong => 2160.0,
        }
    }

    fn counts(self) -> bool {
        BASAL_COUNTS_IN_CALC
            || matches!(
                self,
                InsulinKind::UltraRapid | InsulinKind::Rapid | InsulinKind::Short
            )
    }

    fn describe(self) -> String {
        let peak = match self.peak_min() {
            Some(p) => format!("peak ≈{}", fmt_span(p as i64)),
            None => "no pronounced peak".to_string(),
        };
        format!(
            "Starts working ≈{}, {}, lasts ≈{}",
            fmt_span(self.onset_min() as i64),
            peak,
            fmt_span(self.duration_min() as i64)
        )
    }

    fn effect_fraction(self, t: f64) -> f64 {
        effect_curve(t, self.onset_min(), self.peak_min(), self.duration_min())
    }
}

fn effect_curve(t: f64, o: f64, peak: Option<f64>, d: f64) -> f64 {
    if t <= o {
        return 0.0;
    }
    if t >= d {
        return 1.0;
    }
    match peak {
        None => (t - o) / (d - o),
        Some(p) => {
            let a = 2.0 / (d - o);
            if t <= p {
                a * (t - o).powi(2) / (2.0 * (p - o))
            } else {
                let fp = a * (p - o) / 2.0;
                fp + a * ((d - p).powi(2) - (d - t).powi(2)) / (2.0 * (d - p))
            }
        }
    }
}

fn carb_absorbed(t: f64) -> f64 {
    effect_curve(t, CARB_ONSET_MIN, Some(CARB_PEAK_MIN), CARB_ACTIVE_MIN)
}

fn fmt_span(min: i64) -> String {
    let h = min / 60;
    let m = min % 60;
    match (h, m) {
        (0, m) => format!("{} min", m),
        (h, 0) => format!("{} h", h),
        (h, m) => format!("{} h {} min", h, m),
    }
}

#[derive(Serialize, Deserialize, Clone)]
struct InsulinEntry {
    id: u64,
    ts: i64,
    units: f64,
    #[serde(default)]
    kind: InsulinKind,
}

#[derive(Serialize, Deserialize, Clone)]
struct CarbEntry {
    id: u64,
    ts: i64,
    grams: f64,
}

#[derive(Serialize, Deserialize, Clone)]
struct Settings {
    url: String,
    isf: f64,
    #[serde(default)]
    accepted: bool,
    #[serde(default = "default_true")]
    use_cal: bool,
    #[serde(default)]
    cal: Vec<CalPair>,
    #[serde(default)]
    insulin_log: Vec<InsulinEntry>,
    #[serde(default)]
    dark: bool,
    #[serde(default)]
    xe_ratio: f64,
    #[serde(default)]
    carb_log: Vec<CarbEntry>,
    #[serde(default = "default_true")]
    use_trend: bool,
}

fn default_true() -> bool {
    true
}

impl Default for Settings {
    fn default() -> Self {
        Settings {
            url: String::new(),
            isf: 0.0,
            accepted: false,
            use_cal: true,
            cal: Vec::new(),
            insulin_log: Vec::new(),
            dark: false,
            xe_ratio: 0.0,
            carb_log: Vec::new(),
            use_trend: true,
        }
    }
}

fn settings_path() -> std::path::PathBuf {
    let base = std::env::var("APPDATA").unwrap_or_else(|_| ".".into());
    let dir = std::path::PathBuf::from(base).join("juno");
    let _ = std::fs::create_dir_all(&dir);
    dir.join("settings.json")
}

fn load_settings() -> Settings {
    std::fs::read_to_string(settings_path())
        .ok()
        .and_then(|t| serde_json::from_str(&t).ok())
        .unwrap_or_default()
}

fn save_settings(s: &Settings) {
    if let Ok(text) = serde_json::to_string(s) {
        let _ = std::fs::write(settings_path(), text);
    }
}

fn bg_color(dark: bool) -> Color32 {
    if dark {
        DARK_BG
    } else {
        WHITE
    }
}

fn apply_theme(ctx: &egui::Context, dark: bool) {
    let mut v = if dark {
        egui::Visuals::dark()
    } else {
        egui::Visuals::light()
    };
    let bg = bg_color(dark);
    v.panel_fill = bg;
    v.window_fill = bg;
    v.selection.bg_fill = ORANGE;
    let hover = if dark {
        Color32::from_rgb(70, 45, 15)
    } else {
        LIGHT_ORANGE
    };
    v.widgets.hovered.bg_fill = hover;
    v.widgets.hovered.weak_bg_fill = hover;
    v.widgets.inactive.bg_stroke = egui::Stroke::new(1.0_f32, ORANGE);
    v.widgets.hovered.bg_stroke = egui::Stroke::new(1.5_f32, ORANGE);
    ctx.set_visuals(v);
}

fn setup_fonts(ctx: &egui::Context) {
    let mut fonts = egui::FontDefinitions::default();
    let dir = std::path::PathBuf::from(
        std::env::var("WINDIR").unwrap_or_else(|_| "C:\\Windows".into()),
    )
    .join("Fonts");
    let mut added: Vec<String> = Vec::new();
    for (key, file) in [("ui_main", FONT_FILE), ("ui_symbols", "seguisym.ttf")] {
        if let Ok(bytes) = std::fs::read(dir.join(file)) {
            fonts
                .font_data
                .insert(key.to_owned(), egui::FontData::from_owned(bytes).into());
            added.push(key.to_owned());
        }
    }
    if let Some(list) = fonts.families.get_mut(&egui::FontFamily::Proportional) {
        for (i, key) in added.into_iter().enumerate() {
            list.insert(i, key);
        }
    }
    ctx.set_fonts(fonts);
}

fn tray_glyph(c: char) -> (usize, [u8; 5]) {
    match c {
        '0' => (3, [0b111, 0b101, 0b101, 0b101, 0b111]),
        '1' => (3, [0b010, 0b110, 0b010, 0b010, 0b111]),
        '2' => (3, [0b111, 0b001, 0b111, 0b100, 0b111]),
        '3' => (3, [0b111, 0b001, 0b111, 0b001, 0b111]),
        '4' => (3, [0b101, 0b101, 0b111, 0b001, 0b001]),
        '5' => (3, [0b111, 0b100, 0b111, 0b001, 0b111]),
        '6' => (3, [0b111, 0b100, 0b111, 0b101, 0b111]),
        '7' => (3, [0b111, 0b001, 0b010, 0b010, 0b010]),
        '8' => (3, [0b111, 0b101, 0b111, 0b101, 0b111]),
        '9' => (3, [0b111, 0b101, 0b111, 0b001, 0b111]),
        '.' => (1, [0, 0, 0, 0, 1]),
        '-' => (3, [0, 0, 0b111, 0, 0]),
        _ => (3, [0; 5]),
    }
}

fn make_tray_icon(text: &str, bg: Color32) -> Option<Icon> {
    const S: usize = 32;
    let glyphs: Vec<(usize, [u8; 5])> = text.chars().map(tray_glyph).collect();
    let cols: usize =
        glyphs.iter().map(|g| g.0).sum::<usize>() + glyphs.len().saturating_sub(1);
    let sx = ((S - 2) / cols.max(1)).clamp(1, 4);
    let sy = 5;
    let x0 = S.saturating_sub(cols * sx) / 2;
    let y0 = S.saturating_sub(5 * sy) / 2;
    let mut rgba = vec![0u8; S * S * 4];

    let radius = 6.0_f32;
    for y in 0..S {
        for x in 0..S {
            let fx = x as f32 + 0.5;
            let fy = y as f32 + 0.5;
            let nx = fx.clamp(radius, S as f32 - radius);
            let ny = fy.clamp(radius, S as f32 - radius);
            if ((fx - nx).powi(2) + (fy - ny).powi(2)).sqrt() <= radius {
                let i = (y * S + x) * 4;
                rgba[i] = bg.r();
                rgba[i + 1] = bg.g();
                rgba[i + 2] = bg.b();
                rgba[i + 3] = 255;
            }
        }
    }

    let mut pen = x0;
    for (w, rows) in glyphs {
        for (ry, bits) in rows.iter().enumerate() {
            let bits = *bits;
            for col in 0..w {
                if bits & (1u8 << (w - 1 - col)) != 0 {
                    for dy in 0..sy {
                        for dx in 0..sx {
                            let px = pen + col * sx + dx;
                            let py = y0 + ry * sy + dy;
                            if px < S && py < S {
                                let i = (py * S + px) * 4;
                                rgba[i] = 255;
                                rgba[i + 1] = 255;
                                rgba[i + 2] = 255;
                                rgba[i + 3] = 255;
                            }
                        }
                    }
                }
            }
        }
        pen += (w + 1) * sx;
    }
    Icon::from_rgba(rgba, S as u32, S as u32).ok()
}

struct Shared {
    url: String,
    raw: Option<(f64, &'static str, i64)>,
    offset: f64,
    last_update: Instant,
    quit: bool,
}

type SharedRef = Arc<Mutex<Shared>>;

fn tray_state(shared: &SharedRef) -> (String, Color32, String) {
    let gray = Color32::from_gray(120);
    let g = match shared.lock() {
        Ok(g) => g,
        Err(_) => return ("--".to_string(), gray, "Juno: no data".to_string()),
    };
    match g.raw {
        Some((mmol, trend, ts_ms)) => {
            let bg = (mmol + g.offset).max(0.0);
            let age_min = ((Local::now().timestamp_millis() - ts_ms) / 60_000).max(0);
            let stale = age_min > 15;
            let color = if stale {
                gray
            } else if bg < LOW_LIMIT {
                LOW_COLOR
            } else if bg > HIGH_LIMIT {
                HIGH_COLOR
            } else {
                NORMAL_COLOR
            };
            let tip = format!(
                "Glucose {:.1} mmol/L {}{}",
                bg,
                trend,
                if stale { " (stale data)" } else { "" }
            );
            (format!("{:.1}", bg), color, tip)
        }
        None => ("--".to_string(), gray, "Juno: no data".to_string()),
    }
}

fn pump_messages() {
    use windows_sys::Win32::UI::WindowsAndMessaging::{
        DispatchMessageW, PeekMessageW, TranslateMessage, MSG, PM_REMOVE,
    };
    unsafe {
        let mut msg: MSG = std::mem::zeroed();
        while PeekMessageW(&mut msg, std::mem::zeroed(), 0, 0, PM_REMOVE) != 0 {
            TranslateMessage(&msg);
            DispatchMessageW(&msg);
        }
    }
}

fn spawn_tray_thread(shared: SharedRef) -> Option<std::thread::JoinHandle<()>> {
    std::thread::Builder::new()
        .name("tray".into())
        .spawn(move || {
            let gray = Color32::from_gray(120);
            let Some(icon) = make_tray_icon("--", gray) else {
                return;
            };
            let Ok(tray) = TrayIconBuilder::new()
                .with_icon(icon)
                .with_tooltip("Juno")
                .build()
            else {
                return;
            };
            let mut last: Option<(String, Color32, String)> = None;
            loop {
                pump_messages();
                if shared.lock().map(|g| g.quit).unwrap_or(false) {
                    break;
                }
                let state = tray_state(&shared);
                if last.as_ref() != Some(&state) {
                    if let Some(icon) = make_tray_icon(&state.0, state.1) {
                        let _ = tray.set_icon(Some(icon));
                    }
                    let _ = tray.set_tooltip(Some(state.2.as_str()));
                    last = Some(state);
                }
                std::thread::sleep(Duration::from_millis(200));
            }
            drop(tray);
        })
        .ok()
}

fn spawn_poller(shared: SharedRef) {
    std::thread::spawn(move || loop {
        std::thread::sleep(Duration::from_secs(5));
        let (url, due, quit) = match shared.lock() {
            Ok(g) => (
                g.url.clone(),
                g.last_update.elapsed() >= Duration::from_secs(REFRESH_SECS),
                g.quit,
            ),
            Err(_) => return,
        };
        if quit {
            return;
        }
        if url.trim().is_empty() || !due {
            continue;
        }
        let result = fetch(&url, 1);
        if let Ok(mut g) = shared.lock() {
            if let Ok(f) = result {
                let newer = g.raw.map_or(true, |(_, _, ts)| f.latest.ts_ms >= ts);
                if newer {
                    g.raw = Some((f.latest.mmol, f.latest.trend, f.latest.ts_ms));
                }
            }
            g.last_update = Instant::now();
        }
    });
}

fn theme_switch(ui: &mut egui::Ui, dark: &mut bool) -> egui::Response {
    let (rect, mut resp) =
        ui.allocate_exact_size(egui::vec2(46.0, 24.0), egui::Sense::click());
    if resp.clicked() {
        *dark = !*dark;
        resp.mark_changed();
    }
    let t = ui.ctx().animate_bool(resp.id, *dark);
    let r = rect.height() / 2.0;
    let track = if *dark {
        ORANGE
    } else {
        Color32::from_gray(200)
    };
    ui.painter().rect_filled(rect, r, track);
    let x = egui::lerp((rect.left() + r)..=(rect.right() - r), t);
    ui.painter()
        .circle_filled(egui::pos2(x, rect.center().y), r - 3.0, WHITE);
    resp.on_hover_cursor(egui::CursorIcon::PointingHand)
}

#[derive(Clone)]
struct Reading {
    mmol: f64,
    trend: &'static str,
    ts_ms: i64,
}

struct Fetched {
    latest: Reading,
    history: Vec<(i64, f64)>,
}

fn fetch(url: &str, count: u32) -> Result<Fetched, String> {
    let base = url.trim().trim_end_matches('/');
    let base = if base.starts_with("http") {
        base.to_string()
    } else {
        format!("https://{}", base)
    };
    let resp = ureq::get(&format!("{}/api/v1/entries.json?count={}", base, count))
        .timeout(Duration::from_secs(30))
        .call()
        .map_err(|e| format!("Request error: {}", e))?;
    let v: serde_json::Value = resp
        .into_json()
        .map_err(|e| format!("Invalid response: {}", e))?;
    let arr = v.as_array().ok_or("Invalid response format")?;

    let mut history = Vec::new();
    for e in arr {
        let sgv = e.get("sgv").and_then(|x| x.as_f64());
        let date = e.get("date").and_then(|x| x.as_i64());
        if let (Some(sgv), Some(date)) = (sgv, date) {
            history.push((date, sgv / 18.0));
        }
    }
    let first = arr.first().ok_or("No data from Nightscout")?;
    let (ts_ms, mmol) = *history.first().ok_or("No glucose values in response")?;
    let trend = match first.get("direction").and_then(|d| d.as_str()).unwrap_or("") {
        "DoubleUp" => "↑↑",
        "SingleUp" => "↑",
        "FortyFiveUp" => "↗",
        "Flat" => "→",
        "FortyFiveDown" => "↘",
        "SingleDown" => "↓",
        "DoubleDown" => "↓↓",
        _ => "",
    };
    Ok(Fetched {
        latest: Reading {
            mmol,
            trend,
            ts_ms,
        },
        history,
    })
}

#[derive(Clone)]
struct Dose {
    time: DateTime<Local>,
    units: f64,
    log_id: Option<u64>,
    kind: InsulinKind,
}

fn active_iob(doses: &[Dose]) -> f64 {
    let now = Local::now();
    doses
        .iter()
        .filter(|d| d.kind.counts())
        .map(|d| {
            let mins = (now - d.time).num_seconds() as f64 / 60.0;
            let remaining = (1.0 - d.kind.effect_fraction(mins)).clamp(0.0, 1.0);
            d.units * remaining
        })
        .sum()
}

enum Forecast {
    Already,
    NoInsulin,
    In(i64),
    Never,
}

fn forecast_below(
    bg: f64,
    isf: f64,
    xe_ratio: f64,
    doses: &[Dose],
    carbs: &[Carb],
) -> Option<Forecast> {
    if isf <= 0.0 {
        return None;
    }
    if bg < FORECAST_TARGET {
        return Some(Forecast::Already);
    }
    let now = Local::now();
    let active: Vec<(f64, InsulinKind, f64)> = doses
        .iter()
        .filter(|d| d.kind.counts())
        .map(|d| {
            let age = ((now - d.time).num_seconds() as f64 / 60.0).max(0.0);
            (d.units, d.kind, age)
        })
        .filter(|(_, k, age)| *age < k.duration_min())
        .collect();
    if active.is_empty() {
        return Some(Forecast::NoInsulin);
    }
    let food: Vec<(f64, f64)> = carbs
        .iter()
        .map(|c| {
            let age = ((now - c.time).num_seconds() as f64 / 60.0).max(0.0);
            (c.grams / CARB_G_PER_XE * xe_ratio * isf, age)
        })
        .filter(|(_, age)| *age < CARB_ACTIVE_MIN)
        .collect();

    let insulin_end = active
        .iter()
        .map(|(_, k, age)| k.duration_min() - age)
        .fold(0.0, f64::max);
    let food_end = food
        .iter()
        .map(|(_, age)| CARB_ACTIVE_MIN - age)
        .fold(0.0, f64::max);
    let horizon = insulin_end.max(food_end).ceil() as i64;

    for m in 1..=horizon {
        let t = m as f64;
        let drop: f64 = active
            .iter()
            .map(|(u, k, age)| u * isf * (k.effect_fraction(age + t) - k.effect_fraction(*age)))
            .sum();
        let rise: f64 = food
            .iter()
            .map(|(r, age)| r * (carb_absorbed(age + t) - carb_absorbed(*age)))
            .sum();
        if bg - drop + rise < FORECAST_TARGET {
            return Some(Forecast::In(m));
        }
    }
    Some(Forecast::Never)
}

struct CalcResult {
    correction: f64,
    iob: f64,
    carb_dose: f64,
    dose: f64,
    low: bool,
}

#[derive(Clone)]
struct Carb {
    time: DateTime<Local>,
    grams: f64,
    log_id: Option<u64>,
}

fn carb_insulin(carbs: &[Carb], xe_ratio: f64) -> f64 {
    let now = Local::now();
    carbs
        .iter()
        .map(|c| {
            let mins = (now - c.time).num_seconds() as f64 / 60.0;
            let remaining = (1.0 - carb_absorbed(mins)).clamp(0.0, 1.0);
            c.grams / CARB_G_PER_XE * xe_ratio * remaining
        })
        .sum()
}

fn calculate(bg: f64, calc_bg: f64, isf: f64, iob: f64, carb_dose: f64) -> CalcResult {
    let low = bg < LOW_LIMIT || calc_bg < LOW_LIMIT;
    if isf <= 0.0 {
        return CalcResult {
            correction: 0.0,
            iob,
            carb_dose,
            dose: 0.0,
            low,
        };
    }
    let correction = if calc_bg >= ZERO_BELOW {
        (calc_bg - TARGET) / isf
    } else {
        0.0
    };
    let need = (carb_dose + correction - iob).max(0.0);
    CalcResult {
        correction,
        iob,
        carb_dose,
        dose: if low { 0.0 } else { (need * 2.0).round() / 2.0 },
        low,
    }
}

fn parse_units(text: &str) -> Result<f64, String> {
    let units: f64 = text.trim().replace(',', ".").parse().unwrap_or(0.0);
    if !(units > 0.0 && units <= MAX_UNITS) {
        return Err(format!(
            "Enter units: a number greater than 0, at most {:.0}",
            MAX_UNITS
        ));
    }
    Ok(units)
}

fn parse_grams(text: &str) -> Result<f64, String> {
    let grams: f64 = text.trim().replace(',', ".").parse().unwrap_or(0.0);
    if !(grams > 0.0 && grams <= MAX_CARBS) {
        return Err(format!(
            "Enter carbs in grams: a number greater than 0, at most {:.0}",
            MAX_CARBS
        ));
    }
    Ok(grams)
}

enum Pending {
    InsulinLog {
        units: f64,
        kind: InsulinKind,
        time: DateTime<Local>,
        to_calc: bool,
    },
    InsulinManual {
        units: f64,
        kind: InsulinKind,
        time: DateTime<Local>,
    },
    CarbLog {
        grams: f64,
        time: DateTime<Local>,
        to_calc: bool,
    },
    CarbManual {
        grams: f64,
        time: DateTime<Local>,
    },
}

fn parse_time_within(text: &str, max_min: i64) -> Result<DateTime<Local>, String> {
    let t = NaiveTime::parse_from_str(&text.trim().replace('.', ":"), "%H:%M")
        .map_err(|_| "Enter time as HH:MM, e.g. 14:30".to_string())?;
    let now = Local::now();
    let naive = now.date_naive().and_time(t);
    let mut dt = Local
        .from_local_datetime(&naive)
        .single()
        .ok_or("Could not parse time")?;
    if dt > now {
        dt = dt - ChronoDuration::days(1);
    }
    if (now - dt).num_minutes() > max_min {
        let span = if max_min % 60 == 0 {
            format!("{} h", max_min / 60)
        } else {
            format!("{} min", max_min)
        };
        return Err(format!("Time must be within the last {}", span));
    }
    Ok(dt)
}

fn fmt_ts(ts: i64) -> String {
    Local
        .timestamp_opt(ts, 0)
        .single()
        .map(|t| t.format("%H:%M").to_string())
        .unwrap_or_default()
}

fn fmt_dt(ts: i64) -> String {
    Local
        .timestamp_opt(ts, 0)
        .single()
        .map(|t| t.format("%m.%d %H:%M").to_string())
        .unwrap_or_default()
}

fn fmt_ts_ms(ts_ms: i64) -> String {
    fmt_ts(ts_ms.div_euclid(1000))
}

fn day_of(ts: i64) -> Option<NaiveDate> {
    Local.timestamp_opt(ts, 0).single().map(|t| t.date_naive())
}

struct Stats {
    low: usize,
    normal: usize,
    high: usize,
    avg: f64,
    min: f64,
    max: f64,
}

impl Stats {
    fn total(&self) -> usize {
        self.low + self.normal + self.high
    }
}

fn tab_row<T: PartialEq + Copy>(
    ui: &mut egui::Ui,
    current: &mut T,
    items: &[(T, &str)],
    width: f32,
) {
    let bg = ui.visuals().panel_fill;
    ui.horizontal(|ui| {
        for &(value, label) in items {
            let selected = *current == value;
            let btn = if selected {
                egui::Button::new(RichText::new(label).color(WHITE).strong().size(15.0))
                    .fill(ORANGE)
            } else {
                egui::Button::new(RichText::new(label).color(ORANGE).size(15.0)).fill(bg)
            }
            .min_size(egui::vec2(width, 34.0));
            if ui.add(btn).clicked() {
                *current = value;
            }
        }
    });
}

fn draw_pie(ui: &mut egui::Ui, slices: &[(f64, Color32)], radius: f32, avg_text: &str) {
    let size = egui::vec2(radius * 2.0 + 8.0, radius * 2.0 + 8.0);
    let (rect, _) = ui.allocate_exact_size(size, egui::Sense::hover());
    let bg = ui.visuals().panel_fill;
    let text_col = ui.visuals().strong_text_color();
    let empty = if ui.visuals().dark_mode {
        Color32::from_gray(60)
    } else {
        Color32::from_gray(225)
    };
    let painter = ui.painter_at(rect);
    let center = rect.center();
    let total: f64 = slices.iter().map(|s| s.0).sum();

    if total > 0.0 {
        let nonzero = slices.iter().filter(|s| s.0 > 0.0).count();
        let mut start = -std::f32::consts::FRAC_PI_2;
        for &(val, color) in slices {
            if val <= 0.0 {
                continue;
            }
            let sweep = (val / total) as f32 * std::f32::consts::TAU;
            let steps = ((sweep / std::f32::consts::TAU) * 120.0).ceil().max(2.0) as usize;
            let mut mesh = egui::Mesh::default();
            mesh.colored_vertex(center, color);
            for i in 0..=steps {
                let a = start + sweep * (i as f32) / (steps as f32);
                mesh.colored_vertex(center + egui::vec2(a.cos(), a.sin()) * radius, color);
            }
            for i in 0..steps {
                mesh.add_triangle(0, (i + 1) as u32, (i + 2) as u32);
            }
            painter.add(egui::Shape::mesh(mesh));
            if nonzero > 1 {
                let d = egui::vec2(start.cos(), start.sin()) * radius;
                painter.line_segment([center, center + d], egui::Stroke::new(2.0_f32, bg));
            }
            start += sweep;
        }
    } else {
        painter.circle_filled(center, radius, empty);
    }

    painter.circle_filled(center, radius * 0.55, bg);
    painter.text(
        center - egui::vec2(0.0, 9.0),
        egui::Align2::CENTER_CENTER,
        avg_text,
        egui::FontId::proportional(28.0),
        text_col,
    );
    painter.text(
        center + egui::vec2(0.0, 15.0),
        egui::Align2::CENTER_CENTER,
        "average, mmol/L",
        egui::FontId::proportional(12.0),
        Color32::GRAY,
    );
}

#[derive(PartialEq, Clone, Copy)]
enum Screen {
    Disclaimer,
    Setup,
    Main,
    AddDose,
    Report,
    Address,
}

#[derive(PartialEq, Clone, Copy)]
enum CalcTab {
    Raw,
    Ready,
}

#[derive(PartialEq, Clone, Copy)]
enum ReportTab {
    Sugar,
    Insulin,
    Carbs,
}

#[derive(PartialEq, Clone, Copy)]
enum AddTab {
    Insulin,
    Food,
}

struct App {
    screen: Screen,
    settings: Settings,
    agree_checked: bool,
    url_input: String,
    isf_input: String,
    setup_error: String,

    reading: Option<Reading>,
    history: Vec<(i64, f64)>,
    chart_hours: u32,
    report_hours: u32,
    report_tab: ReportTab,
    fetch_error: String,
    loading: bool,
    pending_full: bool,
    full_loaded: bool,
    last_full: Instant,
    last_fetch: Instant,
    tx: Sender<Result<Fetched, String>>,
    rx: Receiver<Result<Fetched, String>>,

    show_calc: bool,
    calc_tab: CalcTab,
    doses: Vec<Dose>,
    time_input: String,
    units_input: String,
    dose_error: String,
    show_picker: bool,
    picker_sel: HashSet<u64>,

    add_time_input: String,
    add_units_input: String,
    add_to_calc: bool,
    add_kind: InsulinKind,
    calc_kind: InsulinKind,
    carbs: Vec<Carb>,
    add_tab: AddTab,
    food_time_input: String,
    food_grams_input: String,
    food_to_calc: bool,
    food_error: String,
    food_msg: String,
    carb_time_input: String,
    carb_grams_input: String,
    carb_error: String,
    show_carb_picker: bool,
    carb_picker_sel: HashSet<u64>,
    pending: Option<Pending>,
    xe_input: String,
    add_error: String,
    add_msg: String,

    show_cal: bool,
    cal_value_input: String,
    cal_time_input: String,
    cal_error: String,

    shared: SharedRef,
    tray_thread: Option<std::thread::JoinHandle<()>>,
}

impl App {
    fn new(cc: &eframe::CreationContext<'_>) -> Self {
        let (tx, rx) = channel();
        let settings = load_settings();
        apply_theme(&cc.egui_ctx, settings.dark);
        setup_fonts(&cc.egui_ctx);
        let screen = if settings.accepted {
            Screen::Setup
        } else {
            Screen::Disclaimer
        };

        let now_ts = Local::now().timestamp();
        let doses: Vec<Dose> = settings
            .insulin_log
            .iter()
            .filter(|e| ((now_ts - e.ts) as f64) / 60.0 < e.kind.duration_min())
            .filter_map(|e| {
                Local.timestamp_opt(e.ts, 0).single().map(|t| Dose {
                    time: t,
                    units: e.units,
                    log_id: Some(e.id),
                    kind: e.kind,
                })
            })
            .collect();

        let carbs: Vec<Carb> = settings
            .carb_log
            .iter()
            .filter(|e| ((now_ts - e.ts) as f64) / 60.0 < CARB_ACTIVE_MIN)
            .filter_map(|e| {
                Local.timestamp_opt(e.ts, 0).single().map(|t| Carb {
                    time: t,
                    grams: e.grams,
                    log_id: Some(e.id),
                })
            })
            .collect();

        let shared: SharedRef = Arc::new(Mutex::new(Shared {
            url: settings.url.clone(),
            raw: None,
            offset: 0.0,
            last_update: Instant::now()
                .checked_sub(Duration::from_secs(3600))
                .unwrap_or_else(Instant::now),
            quit: false,
        }));
        let tray_thread = spawn_tray_thread(shared.clone());
        spawn_poller(shared.clone());

        App {
            screen,
            url_input: settings.url.clone(),
            isf_input: if settings.isf > 0.0 {
                settings.isf.to_string()
            } else {
                String::new()
            },
            xe_input: if settings.xe_ratio > 0.0 {
                settings.xe_ratio.to_string()
            } else {
                String::new()
            },
            settings,
            agree_checked: false,
            setup_error: String::new(),
            reading: None,
            history: Vec::new(),
            chart_hours: 6,
            report_hours: 24,
            report_tab: ReportTab::Sugar,
            fetch_error: String::new(),
            loading: false,
            pending_full: false,
            full_loaded: false,
            last_full: Instant::now(),
            last_fetch: Instant::now(),
            tx,
            rx,
            show_calc: false,
            calc_tab: CalcTab::Ready,
            doses,
            time_input: String::new(),
            units_input: String::new(),
            dose_error: String::new(),
            show_picker: false,
            picker_sel: HashSet::new(),
            add_time_input: String::new(),
            add_units_input: String::new(),
            add_to_calc: true,
            add_kind: InsulinKind::Rapid,
            calc_kind: InsulinKind::Rapid,
            carbs,
            add_tab: AddTab::Insulin,
            food_time_input: String::new(),
            food_grams_input: String::new(),
            food_to_calc: true,
            food_error: String::new(),
            food_msg: String::new(),
            carb_time_input: String::new(),
            carb_grams_input: String::new(),
            carb_error: String::new(),
            show_carb_picker: false,
            carb_picker_sel: HashSet::new(),
            pending: None,
            add_error: String::new(),
            add_msg: String::new(),
            show_cal: false,
            cal_value_input: String::new(),
            cal_time_input: String::new(),
            cal_error: String::new(),
            shared,
            tray_thread,
        }
    }

    fn start_fetch(&mut self, ctx: &egui::Context, force_full: bool) {
        if self.loading {
            return;
        }
        let full = force_full
            || !self.full_loaded
            || self.last_full.elapsed() > Duration::from_secs(FULL_RELOAD_SECS);
        self.pending_full = full;
        self.loading = true;
        self.last_fetch = Instant::now();
        let count = if full { HISTORY_FULL } else { HISTORY_LIGHT };
        let url = self.settings.url.clone();
        let tx = self.tx.clone();
        let ctx = ctx.clone();
        std::thread::spawn(move || {
            let _ = tx.send(fetch(&url, count));
            ctx.request_repaint();
        });
    }

    fn merge_history(&mut self, new: Vec<(i64, f64)>) {
        let mut map: BTreeMap<i64, f64> = self.history.iter().cloned().collect();
        for (t, v) in new {
            map.insert(t, v);
        }
        let cutoff = Local::now().timestamp_millis() - HISTORY_KEEP_MS;
        self.history = map.into_iter().rev().filter(|(t, _)| *t >= cutoff).collect();
    }

    fn orange_button(text: &str) -> egui::Button<'static> {
        egui::Button::new(RichText::new(text.to_string()).color(WHITE).size(16.0))
            .fill(ORANGE)
            .min_size(egui::vec2(160.0, 36.0))
    }

    fn cal_offset(&self) -> Option<f64> {
        if self.settings.cal.is_empty() {
            return None;
        }
        let mut v: Vec<&CalPair> = self.settings.cal.iter().collect();
        v.sort_by_key(|p| std::cmp::Reverse(p.ts));
        v.truncate(CAL_LAST_N);
        let sum: f64 = v.iter().map(|p| p.meter - p.cgm).sum();
        Some(sum / v.len() as f64)
    }

    fn applied_offset(&self) -> f64 {
        if !self.settings.use_cal {
            return 0.0;
        }
        self.cal_offset().unwrap_or(0.0).clamp(-MAX_CAL, MAX_CAL)
    }

    fn corrected(&self, raw: f64) -> f64 {
        (raw + self.applied_offset()).max(0.0)
    }

    fn nearest_cgm(&self, dt: DateTime<Local>) -> Option<f64> {
        let target = dt.timestamp_millis();
        self.history
            .iter()
            .min_by_key(|(ts, _)| (ts - target).abs())
            .filter(|(ts, _)| (ts - target).abs() <= CAL_MATCH_MIN * 60_000)
            .map(|&(_, v)| v)
    }

    fn current_bg(&self) -> Option<f64> {
        self.reading.as_ref().map(|r| self.corrected(r.mmol))
    }

    fn trend_rate(&self) -> Option<(f64, &'static str)> {
        let r = self.reading.as_ref()?;
        let age_min = (Local::now().timestamp_millis() - r.ts_ms) / 60_000;
        if age_min > 15 {
            return None;
        }
        let pts: Vec<(f64, f64)> = self
            .history
            .iter()
            .filter(|(ts, _)| *ts <= r.ts_ms && r.ts_ms - *ts <= TREND_WINDOW_MIN * 60_000)
            .map(|&(ts, v)| ((ts - r.ts_ms) as f64 / 60_000.0, v))
            .collect();
        if pts.len() >= 3 {
            let oldest = pts.iter().map(|p| p.0).fold(0.0, f64::min);
            if -oldest >= 8.0 {
                let n = pts.len() as f64;
                let sx: f64 = pts.iter().map(|p| p.0).sum();
                let sy: f64 = pts.iter().map(|p| p.1).sum();
                let sxx: f64 = pts.iter().map(|p| p.0 * p.0).sum();
                let sxy: f64 = pts.iter().map(|p| p.0 * p.1).sum();
                let den = n * sxx - sx * sx;
                if den.abs() > 1e-9 {
                    return Some(((n * sxy - sx * sy) / den, "history"));
                }
            }
        }
        let per5 = match r.trend {
            "↑↑" => 0.2,
            "↑" => 0.15,
            "↗" => 0.1,
            "→" => 0.0,
            "↘" => -0.1,
            "↓" => -0.15,
            "↓↓" => -0.2,
            _ => return None,
        };
        Some((per5 / 5.0, "arrow"))
    }

    fn trend_delta(&self) -> Option<(f64, &'static str)> {
        if !self.settings.use_trend {
            return None;
        }
        let (rate, src) = self.trend_rate()?;
        let mut d = (rate * TREND_HORIZON_MIN).clamp(-TREND_MAX_ADJ, TREND_MAX_ADJ);
        if d > 0.0 && !self.carbs.is_empty() {
            d = 0.0;
        }
        Some((d, src))
    }

    fn calc_bg(&self) -> Option<f64> {
        let bg = self.current_bg()?;
        let d = self.trend_delta().map_or(0.0, |t| t.0);
        Some((bg + d).max(0.0))
    }

    fn current_calc(&self) -> Option<CalcResult> {
        let bg = self.current_bg()?;
        let adj = self.calc_bg()?;
        Some(calculate(
            bg,
            adj,
            self.settings.isf,
            active_iob(&self.doses),
            carb_insulin(&self.carbs, self.settings.xe_ratio),
        ))
    }

    fn report_stats(&self, hours: u32) -> Option<Stats> {
        let cutoff = Local::now().timestamp_millis() - hours as i64 * 3_600_000;
        let vals: Vec<f64> = self
            .history
            .iter()
            .filter(|(ts, _)| *ts >= cutoff)
            .map(|&(_, raw)| self.corrected(raw))
            .collect();
        if vals.is_empty() {
            return None;
        }
        let low = vals.iter().filter(|&&v| v < LOW_LIMIT).count();
        let high = vals.iter().filter(|&&v| v > HIGH_LIMIT).count();
        let normal = vals.len() - low - high;
        let avg = vals.iter().sum::<f64>() / vals.len() as f64;
        let min = vals.iter().cloned().fold(f64::INFINITY, f64::min);
        let max = vals.iter().cloned().fold(f64::NEG_INFINITY, f64::max);
        Some(Stats {
            low,
            normal,
            high,
            avg,
            min,
            max,
        })
    }

    fn apply_picker(&mut self) {
        self.doses.retain(|d| d.log_id.is_none());
        for e in &self.settings.insulin_log {
            if self.picker_sel.contains(&e.id) {
                if let Some(t) = Local.timestamp_opt(e.ts, 0).single() {
                    self.doses.push(Dose {
                        time: t,
                        units: e.units,
                        log_id: Some(e.id),
                        kind: e.kind,
                    });
                }
            }
        }
        self.doses.sort_by_key(|d| d.time);
        self.show_picker = false;
    }

    fn recent_bolus(
        &self,
        around: DateTime<Local>,
    ) -> Option<(f64, InsulinKind, DateTime<Local>)> {
        let mut best: Option<(f64, InsulinKind, DateTime<Local>)> = None;
        let mut consider = |units: f64, kind: InsulinKind, time: DateTime<Local>| {
            if units > 1.0
                && kind.counts()
                && (around - time).num_minutes().abs() <= DOUBLE_DOSE_MIN
                && best.map_or(true, |b| units > b.0)
            {
                best = Some((units, kind, time));
            }
        };
        for e in &self.settings.insulin_log {
            if let Some(t) = Local.timestamp_opt(e.ts, 0).single() {
                consider(e.units, e.kind, t);
            }
        }
        for d in &self.doses {
            consider(d.units, d.kind, d.time);
        }
        best
    }

    fn apply_carb_picker(&mut self) {
        self.carbs.retain(|c| c.log_id.is_none());
        for e in &self.settings.carb_log {
            if self.carb_picker_sel.contains(&e.id) {
                if let Some(t) = Local.timestamp_opt(e.ts, 0).single() {
                    self.carbs.push(Carb {
                        time: t,
                        grams: e.grams,
                        log_id: Some(e.id),
                    });
                }
            }
        }
        self.carbs.sort_by_key(|c| c.time);
        self.show_carb_picker = false;
    }

    fn open_add(&mut self, tab: AddTab) {
        self.screen = Screen::AddDose;
        self.add_tab = tab;
        self.show_calc = false;
        self.show_picker = false;
        self.show_cal = false;
        self.show_carb_picker = false;
        let now = Local::now().format("%H:%M").to_string();
        self.add_time_input = now.clone();
        self.food_time_input = now;
        self.add_error.clear();
        self.add_msg.clear();
        self.food_error.clear();
        self.food_msg.clear();
    }

    fn prepare_insulin_log(&self) -> Result<Pending, String> {
        let units = parse_units(&self.add_units_input)?;
        let time = parse_time_within(&self.add_time_input, ADD_DOSE_WINDOW_MIN)?;
        Ok(Pending::InsulinLog {
            units,
            kind: self.add_kind,
            time,
            to_calc: self.add_to_calc,
        })
    }

    fn prepare_carb_log(&self) -> Result<Pending, String> {
        let grams = parse_grams(&self.food_grams_input)?;
        let time = parse_time_within(&self.food_time_input, ADD_DOSE_WINDOW_MIN)?;
        Ok(Pending::CarbLog {
            grams,
            time,
            to_calc: self.food_to_calc,
        })
    }

    fn commit_insulin_log(
        &mut self,
        units: f64,
        kind: InsulinKind,
        dt: DateTime<Local>,
        to_calc: bool,
    ) -> String {
        let id = self
            .settings
            .insulin_log
            .iter()
            .map(|e| e.id)
            .max()
            .unwrap_or(0)
            + 1;
        self.settings.insulin_log.push(InsulinEntry {
            id,
            ts: dt.timestamp(),
            units,
            kind,
        });
        self.settings.insulin_log.sort_by_key(|e| e.ts);
        save_settings(&self.settings);

        let age_min = (Local::now() - dt).num_seconds() as f64 / 60.0;
        if to_calc && age_min < kind.duration_min() {
            self.doses.push(Dose {
                time: dt,
                units,
                log_id: Some(id),
                kind,
            });
            self.doses.sort_by_key(|d| d.time);
        }
        self.add_units_input.clear();
        format!(
            "Added: {} — {:.1} U ({})",
            dt.format("%m.%d %H:%M"),
            units,
            kind.label()
        )
    }

    fn commit_carb_log(&mut self, grams: f64, dt: DateTime<Local>, to_calc: bool) -> String {
        let id = self
            .settings
            .carb_log
            .iter()
            .map(|e| e.id)
            .max()
            .unwrap_or(0)
            + 1;
        self.settings.carb_log.push(CarbEntry {
            id,
            ts: dt.timestamp(),
            grams,
        });
        self.settings.carb_log.sort_by_key(|e| e.ts);
        save_settings(&self.settings);

        let age_min = (Local::now() - dt).num_seconds() as f64 / 60.0;
        if to_calc && age_min < CARB_ACTIVE_MIN {
            self.carbs.push(Carb {
                time: dt,
                grams,
                log_id: Some(id),
            });
            self.carbs.sort_by_key(|c| c.time);
        }
        format!(
            "Added: {} — {:.0} g carbs (≈{:.1} XE)",
            dt.format("%m.%d %H:%M"),
            grams,
            grams / CARB_G_PER_XE
        )
    }

    fn commit_pending(&mut self, p: Pending) {
        match p {
            Pending::InsulinLog {
                units,
                kind,
                time,
                to_calc,
            } => {
                let m = self.commit_insulin_log(units, kind, time, to_calc);
                self.add_msg = m;
                self.add_error.clear();
            }
            Pending::InsulinManual { units, kind, time } => {
                self.doses.push(Dose {
                    time,
                    units,
                    log_id: None,
                    kind,
                });
                self.doses.sort_by_key(|d| d.time);
                self.units_input.clear();
                self.dose_error.clear();
            }
            Pending::CarbLog {
                grams,
                time,
                to_calc,
            } => {
                let m = self.commit_carb_log(grams, time, to_calc);
                self.food_grams_input.clear();
                self.food_msg = m;
                self.food_error.clear();
            }
            Pending::CarbManual { grams, time } => {
                self.commit_carb_log(grams, time, true);
                self.carb_grams_input.clear();
                self.carb_error.clear();
            }
        }
    }

    fn confirm_ui(&mut self, ctx: &egui::Context) {
        let Some(p) = &self.pending else {
            return;
        };
        let text = match p {
            Pending::InsulinLog {
                units, kind, time, ..
            }
            | Pending::InsulinManual { units, kind, time } => format!(
                "Add insulin: {:.1} U {} at {}?",
                units,
                kind.label(),
                time.format("%m.%d %H:%M")
            ),
            Pending::CarbLog { grams, time, .. } | Pending::CarbManual { grams, time } => {
                format!(
                    "Add carbs: {:.0} g (≈{:.1} XE) at {}?",
                    grams,
                    grams / CARB_G_PER_XE,
                    time.format("%m.%d %H:%M")
                )
            }
        };

        let warn: Option<String> = match p {
            Pending::InsulinLog { kind, time, .. } | Pending::InsulinManual { kind, time, .. } => {
                if kind.counts() {
                    self.recent_bolus(*time).map(|(u, k, t)| {
                        format!(
                            "⚠ {:.1} U {} was already logged at {} ({} min {}). Possible double dose.",
                            u,
                            k.label(),
                            t.format("%H:%M"),
                            (*time - t).num_minutes().abs(),
                            if t <= *time { "earlier" } else { "later" }
                        )
                    })
                } else {
                    None
                }
            }
            Pending::CarbLog { time, .. } | Pending::CarbManual { time, .. } => {
                self.recent_bolus(*time).map(|(u, k, t)| {
                    format!(
                        "⚠ {:.1} U {} was logged at {}. It may already cover these carbs — make sure that dose is included in the calculation.",
                        u,
                        k.label(),
                        t.format("%H:%M")
                    )
                })
            }
        };

        let mut confirmed = false;
        let mut cancelled = false;
        egui::Window::new(RichText::new("Confirm").color(ORANGE))
            .collapsible(false)
            .resizable(false)
            .order(egui::Order::Foreground)
            .anchor(egui::Align2::CENTER_CENTER, egui::vec2(0.0, 0.0))
            .show(ctx, |ui| {
                ui.label(RichText::new(text.clone()).size(17.0));
                if let Some(w) = &warn {
                    ui.add_space(6.0);
                    ui.colored_label(Color32::RED, w.as_str());
                }
                let ok_label = if warn.is_some() { "Add anyway" } else { "Confirm" };
                ui.add_space(10.0);
                ui.horizontal(|ui| {
                    if ui.add(Self::orange_button(ok_label)).clicked() {
                        confirmed = true;
                    }
                    if ui.button("Cancel").clicked() {
                        cancelled = true;
                    }
                });
                ui.add_space(4.0);
                ui.label(
                    RichText::new(if warn.is_some() {
                        "Esc — cancel"
                    } else {
                        "Enter — confirm, Esc — cancel"
                    })
                        .small()
                        .color(Color32::GRAY),
                );
            });

        let (enter, esc) = ctx.input(|i| {
            (
                i.key_pressed(egui::Key::Enter),
                i.key_pressed(egui::Key::Escape),
            )
        });
        if confirmed || (enter && warn.is_none()) {
            if let Some(p) = self.pending.take() {
                self.commit_pending(p);
            }
        } else if cancelled || esc {
            self.pending = None;
        }
    }

    fn disclaimer_ui(&mut self, ui: &mut egui::Ui) {
        ui.add_space(20.0);
        ui.label(
            RichText::new("Important information")
                .size(28.0)
                .color(ORANGE)
                .strong(),
        );
        ui.add_space(16.0);
        ui.label(
            RichText::new(
                "This app makes a rough, approximate calculation of an insulin dose. \
                 The result may be inaccurate: it does not account for food, physical activity, \
                 illness, or other factors.\n\n\
                 This app is not a substitute for a doctor. The user bears full responsibility \
                 for any decision about an insulin dose and for any consequences.",
            )
            .size(16.0),
        );
        ui.add_space(20.0);
        ui.checkbox(
            &mut self.agree_checked,
            "I understand this and accept responsibility",
        );
        ui.add_space(16.0);
        if ui
            .add_enabled(self.agree_checked, Self::orange_button("Continue"))
            .clicked()
        {
            self.settings.accepted = true;
            save_settings(&self.settings);
            self.screen = Screen::Setup;
        }
    }

    fn address_form(&mut self, ui: &mut egui::Ui, ctx: &egui::Context, title: &str, button: &str) {
        ui.add_space(20.0);
        ui.label(RichText::new(title).size(32.0).color(ORANGE).strong());
        ui.add_space(20.0);

        ui.label("Nightscout URL:");
        ui.add(
            egui::TextEdit::singleline(&mut self.url_input)
                .hint_text("https://my-site.herokuapp.com")
                .desired_width(f32::INFINITY),
        );
        ui.add_space(12.0);

        ui.label("Insulin sensitivity (mmol/L per 1 U):");
        ui.add(
            egui::TextEdit::singleline(&mut self.isf_input)
                .hint_text("e.g. 2.5")
                .desired_width(f32::INFINITY),
        );
        ui.add_space(12.0);

        ui.label("Insulin per 1 XE (12 g of carbs), U:");
        ui.add(
            egui::TextEdit::singleline(&mut self.xe_input)
                .hint_text("e.g. 1.5")
                .desired_width(f32::INFINITY),
        );
        ui.add_space(16.0);

        if ui.add(Self::orange_button(button)).clicked() {
            let isf: f64 = self.isf_input.trim().replace(',', ".").parse().unwrap_or(0.0);
            let xe: f64 = self.xe_input.trim().replace(',', ".").parse().unwrap_or(0.0);
            let new_url = self.url_input.trim().to_string();
            if new_url.is_empty() {
                self.setup_error = "Enter the Nightscout URL".into();
            } else if isf <= 0.0 {
                self.setup_error = "Enter insulin sensitivity — a number greater than 0".into();
            } else if xe <= 0.0 {
                self.setup_error = "Enter insulin per 1 XE — a number greater than 0".into();
            } else {
                if new_url != self.settings.url {
                    self.reading = None;
                    self.history.clear();
                    self.settings.cal.clear();
                    self.full_loaded = false;
                }
                self.settings.url = new_url;
                self.settings.isf = isf;
                self.settings.xe_ratio = xe;
                save_settings(&self.settings);
                self.setup_error.clear();
                self.fetch_error.clear();
                self.screen = Screen::Main;
                self.start_fetch(ctx, true);
            }
        }
        if !self.setup_error.is_empty() {
            ui.add_space(8.0);
            ui.colored_label(Color32::RED, &self.setup_error);
        }
    }

    fn nav_ui(&mut self, ui: &mut egui::Ui) {
        let bg = ui.visuals().panel_fill;
        ui.horizontal(|ui| {
            let w = (ui.available_width() - 3.0 * ui.spacing().item_spacing.x) / 4.0;
            for (screen, label) in [
                (Screen::Main, "Home"),
                (Screen::AddDose, "+ Dose"),
                (Screen::Report, "Report"),
                (Screen::Address, "Address"),
            ] {
                let selected = self.screen == screen;
                let btn = if selected {
                    egui::Button::new(RichText::new(label).color(WHITE).strong().size(15.0))
                        .fill(ORANGE)
                } else {
                    egui::Button::new(RichText::new(label).color(ORANGE).size(15.0)).fill(bg)
                }
                .min_size(egui::vec2(w, 38.0));
                if ui.add(btn).clicked() && !selected {
                    self.screen = screen;
                    self.show_calc = false;
                    self.show_picker = false;
                    self.show_cal = false;
                    match screen {
                        Screen::Address => {
                            self.url_input = self.settings.url.clone();
                            self.isf_input = self.settings.isf.to_string();
                            self.xe_input = self.settings.xe_ratio.to_string();
                            self.setup_error.clear();
                        }
                        Screen::AddDose => {
                            let now = Local::now().format("%H:%M").to_string();
                            self.add_time_input = now.clone();
                            self.food_time_input = now;
                            self.add_error.clear();
                            self.add_msg.clear();
                            self.food_error.clear();
                            self.food_msg.clear();
                        }
                        _ => {}
                    }
                }
            }
        });
    }

    fn main_ui(&mut self, ui: &mut egui::Ui, ctx: &egui::Context) {
        let offset = self.applied_offset();
        let reading = self.reading.clone();
        ui.horizontal(|ui| match &reading {
            Some(r) => {
                let bg = self.corrected(r.mmol);
                let color = if bg >= ZERO_BELOW {
                    Color32::from_rgb(220, 90, 0)
                } else {
                    ui.visuals().strong_text_color()
                };
                ui.label(
                    RichText::new(format!("{:.1}", bg))
                        .size(64.0)
                        .strong()
                        .color(color),
                );
                ui.vertical(|ui| {
                    ui.add_space(14.0);
                    ui.label(RichText::new(r.trend).size(28.0).color(ORANGE));
                    ui.label(RichText::new("mmol/L").color(Color32::GRAY));
                });
            }
            None => {
                if self.loading {
                    ui.label(RichText::new("Loading…").size(28.0).color(ORANGE));
                } else {
                    ui.label(RichText::new("—").size(64.0).color(Color32::GRAY));
                }
            }
        });

        if let Some(r) = &reading {
            let age_min = ((Local::now().timestamp_millis() - r.ts_ms) / 60_000).max(0);
            let age_text = if age_min >= 60 {
                format!("{} h {} min ago", age_min / 60, age_min % 60)
            } else {
                format!("{} min ago", age_min)
            };
            let (txt, col) = if age_min > 15 {
                (
                    format!(
                        "Latest reading: {} ({}) — data is stale",
                        fmt_ts_ms(r.ts_ms),
                        age_text
                    ),
                    Color32::RED,
                )
            } else {
                (
                    format!("Latest reading: {} ({})", fmt_ts_ms(r.ts_ms), age_text),
                    ui.visuals().weak_text_color(),
                )
            };
            ui.label(RichText::new(txt).size(14.0).color(col));
            if offset.abs() > 0.0 {
                ui.label(
                    RichText::new(format!(
                        "Sensor {:.1}, meter correction {:+.1}",
                        r.mmol, offset
                    ))
                    .small()
                    .color(Color32::GRAY),
                );
            }
        }

        if let Some((d, src)) = self.trend_delta() {
            if d.abs() >= 0.05 {
                ui.label(
                    RichText::new(format!(
                        "Trend: {:+.1} mmol/L in {} min ({}) — used in the calculation",
                        d,
                        TREND_HORIZON_MIN as i64,
                        src
                    ))
                    .small()
                    .color(Color32::GRAY),
                );
            }
        }

        if !self.fetch_error.is_empty() {
            ui.colored_label(Color32::RED, &self.fetch_error);
        }

        ui.add_space(10.0);
        ui.separator();
        ui.add_space(8.0);

        if let Some(c) = self.current_calc() {
            ui.label(RichText::new("How much to inject:").size(18.0));
            ui.label(
                RichText::new(format!("{:.1} U", c.dose))
                    .size(40.0)
                    .strong()
                    .color(ORANGE),
            );
            ui.label(
                RichText::new(format!(
                    "Active insulin on board: ≈{:.2} U  (doses counted: {})",
                    c.iob,
                    self.doses.len()
                ))
                .color(Color32::GRAY),
            );
            if !self.carbs.is_empty() {
                let g: f64 = self.carbs.iter().map(|c| c.grams).sum();
                ui.label(
                    RichText::new(format!(
                        "Carbs counted: {:.0} g (≈{:.1} XE) → {:.1} U",
                        g,
                        g / CARB_G_PER_XE,
                        c.carb_dose
                    ))
                    .color(Color32::GRAY),
                );
            }
            if c.low {
                ui.colored_label(
                    Color32::RED,
                    "Glucose is low or falling toward low — do not inject; treat the low first.",
                );
            }
            ui.add_space(10.0);
        }

        ui.horizontal(|ui| {
            if ui.add(Self::orange_button("How much to inject")).clicked() {
                self.show_calc = true;
                self.show_picker = false;
                self.dose_error.clear();
                self.time_input = Local::now().format("%H:%M").to_string();
                self.carb_time_input = Local::now().format("%H:%M").to_string();
                self.carb_error.clear();
                self.show_carb_picker = false;
            }
            if ui.add(Self::orange_button("Calibration")).clicked() {
                self.show_cal = true;
                self.cal_error.clear();
                self.cal_time_input = Local::now().format("%H:%M").to_string();
            }
        });

        ui.add_space(10.0);
        if ui.button("Refresh  (Ctrl+R)").clicked() {
            self.start_fetch(ctx, true);
        }

        if let Some(bg) = self.current_bg() {
            if let Some(f) = forecast_below(
                bg,
                self.settings.isf,
                self.settings.xe_ratio,
                &self.doses,
                &self.carbs,
            ) {
                ui.add_space(12.0);
                let headline = match f {
                    Forecast::Already => {
                        format!("Glucose is already below {:.0} mmol/L", FORECAST_TARGET)
                    }
                    Forecast::NoInsulin => {
                        "No active insulin counted — nothing is lowering glucose".to_string()
                    }
                    Forecast::Never => format!(
                        "Counted insulin and carbs will not bring glucose below {:.0} mmol/L",
                        FORECAST_TARGET
                    ),
                    Forecast::In(m) => format!(
                        "Below {:.0} mmol/L in ≈ {}  (≈ {})",
                        FORECAST_TARGET,
                        fmt_span(m),
                        (Local::now() + ChronoDuration::minutes(m)).format("%H:%M")
                    ),
                };
                ui.label(RichText::new("Forecast").strong().color(ORANGE));
                ui.label(RichText::new(headline).size(16.0));
                ui.label(
                    RichText::new(
                        "Rough estimate from the insulin and carbs counted above; physical activity and other factors are not taken into account.",
                    )
                    .small()
                    .color(Color32::GRAY),
                );
            }
        }

        if self.show_calc {
            self.calc_window(ctx);
        }
        if self.show_cal {
            self.cal_window(ctx);
        }
    }

    fn add_dose_ui(&mut self, ui: &mut egui::Ui) {
        ui.add_space(8.0);
        ui.label(
            RichText::new("Add dose")
                .size(28.0)
                .color(ORANGE)
                .strong(),
        );
        ui.add_space(8.0);

        let w = (ui.available_width() - ui.spacing().item_spacing.x) / 2.0;
        let before = self.add_tab;
        tab_row(
            ui,
            &mut self.add_tab,
            &[(AddTab::Insulin, "Insulin"), (AddTab::Food, "Food")],
            w,
        );
        if self.add_tab != before {
            let now = Local::now().format("%H:%M").to_string();
            self.add_time_input = now.clone();
            self.food_time_input = now;
            self.add_error.clear();
            self.add_msg.clear();
            self.food_error.clear();
            self.food_msg.clear();
        }
        ui.add_space(10.0);

        egui::ScrollArea::vertical()
            .auto_shrink([false, false])
            .show(ui, |ui| {
                match self.add_tab {
                    AddTab::Insulin => self.add_insulin_ui(ui),
                    AddTab::Food => self.add_food_ui(ui),
                }
                ui.add_space(10.0);
                ui.label(
                    RichText::new("Hotkeys: Ctrl+N — insulin, Ctrl+M — food, Ctrl+R — refresh")
                        .small()
                        .color(Color32::GRAY),
                );
            });
    }

    fn add_food_ui(&mut self, ui: &mut egui::Ui) {
        ui.label("Meal time:");
        ui.horizontal(|ui| {
            ui.add(
                egui::TextEdit::singleline(&mut self.food_time_input)
                    .hint_text("HH:MM")
                    .desired_width(70.0),
            );
            if ui.small_button("Now").clicked() {
                self.food_time_input = Local::now().format("%H:%M").to_string();
            }
        });
        ui.label(
            RichText::new(format!(
                "You can log carbs from the last {} h",
                ADD_DOSE_WINDOW_MIN / 60
            ))
            .small()
            .color(Color32::GRAY),
        );

        ui.add_space(8.0);
        ui.label("Carbs, g:");
        ui.add(
            egui::TextEdit::singleline(&mut self.food_grams_input)
                .hint_text("0")
                .desired_width(70.0),
        );
        if let Ok(g) = parse_grams(&self.food_grams_input) {
            let xe = g / CARB_G_PER_XE;
            ui.label(
                RichText::new(format!(
                    "≈ {:.1} XE, insulin for it: {:.1} U",
                    xe,
                    xe * self.settings.xe_ratio
                ))
                .small()
                .color(Color32::GRAY),
            );
        }

        ui.add_space(8.0);
        ui.checkbox(
            &mut self.food_to_calc,
            "Include in the “How much to inject” calculation",
        );
        ui.add_space(10.0);

        if ui.add(Self::orange_button("Add")).clicked() {
            match self.prepare_carb_log() {
                Ok(p) => {
                    self.pending = Some(p);
                    self.food_error.clear();
                    self.food_msg.clear();
                }
                Err(e) => {
                    self.food_error = e;
                    self.food_msg.clear();
                }
            }
        }
        if !self.food_error.is_empty() {
            ui.add_space(6.0);
            ui.colored_label(Color32::RED, &self.food_error);
        }
        if !self.food_msg.is_empty() {
            ui.add_space(6.0);
            ui.colored_label(NORMAL_COLOR, &self.food_msg);
        }

        ui.add_space(14.0);
        ui.separator();
        ui.add_space(6.0);
        ui.label(RichText::new("Recent entries:").strong());
        if self.settings.carb_log.is_empty() {
            ui.label(RichText::new("none yet").color(Color32::GRAY));
        }
        let mut remove_id: Option<u64> = None;
        for e in self.settings.carb_log.iter().rev().take(5) {
            ui.horizontal(|ui| {
                ui.label(format!(
                    "{}   —   {:.0} g  (≈{:.1} XE)",
                    fmt_dt(e.ts),
                    e.grams,
                    e.grams / CARB_G_PER_XE
                ));
                if ui.small_button("Delete").clicked() {
                    remove_id = Some(e.id);
                }
            });
        }
        if let Some(id) = remove_id {
            self.settings.carb_log.retain(|e| e.id != id);
            self.carbs.retain(|c| c.log_id != Some(id));
            self.carb_picker_sel.remove(&id);
            save_settings(&self.settings);
        }
    }

    fn add_insulin_ui(&mut self, ui: &mut egui::Ui) {
        ui.label("Dose time:");
        ui.horizontal(|ui| {
            ui.add(
                egui::TextEdit::singleline(&mut self.add_time_input)
                    .hint_text("HH:MM")
                    .desired_width(70.0),
            );
            if ui.small_button("Now").clicked() {
                self.add_time_input = Local::now().format("%H:%M").to_string();
            }
        });
        ui.label(
            RichText::new(format!(
                "You can log a dose from the last {} h",
                ADD_DOSE_WINDOW_MIN / 60
            ))
            .small()
            .color(Color32::GRAY),
        );

        ui.add_space(8.0);
        ui.label("Insulin amount, U:");
        ui.add(
            egui::TextEdit::singleline(&mut self.add_units_input)
                .hint_text("0")
                .desired_width(70.0),
        );

        ui.add_space(8.0);
        ui.label("Insulin type:");
        ui.horizontal_wrapped(|ui| {
            for k in InsulinKind::ALL {
                ui.selectable_value(&mut self.add_kind, k, k.label());
            }
        });
        ui.label(
            RichText::new(self.add_kind.describe())
                .small()
                .color(Color32::GRAY),
        );
        if !self.add_kind.counts() {
            ui.label(
                RichText::new(
                    "Basal insulin: logged, but not subtracted from the correction dose or used in the forecast.",
                )
                .small()
                .color(Color32::GRAY),
            );
        }

        ui.add_space(8.0);
        ui.checkbox(
            &mut self.add_to_calc,
            "Include in the “How much to inject” calculation",
        );
        ui.add_space(10.0);

        if ui.add(Self::orange_button("Add")).clicked() {
            match self.prepare_insulin_log() {
                Ok(p) => {
                    self.pending = Some(p);
                    self.add_error.clear();
                    self.add_msg.clear();
                }
                Err(e) => {
                    self.add_error = e;
                    self.add_msg.clear();
                }
            }
        }
        if !self.add_error.is_empty() {
            ui.add_space(6.0);
            ui.colored_label(Color32::RED, &self.add_error);
        }
        if !self.add_msg.is_empty() {
            ui.add_space(6.0);
            ui.colored_label(NORMAL_COLOR, &self.add_msg);
        }

        ui.add_space(14.0);
        ui.separator();
        ui.add_space(6.0);
        ui.label(RichText::new("Recent entries:").strong());
        if self.settings.insulin_log.is_empty() {
            ui.label(RichText::new("none yet").color(Color32::GRAY));
        }
        for e in self.settings.insulin_log.iter().rev().take(5) {
            ui.label(format!(
                "{}   —   {:.1} U   {}",
                fmt_dt(e.ts),
                e.units,
                e.kind.label()
            ));
        }
    }

    fn report_ui(&mut self, ui: &mut egui::Ui) {
        ui.add_space(8.0);
        ui.label(RichText::new("Report").size(28.0).color(ORANGE).strong());
        ui.add_space(6.0);

        let w = (ui.available_width() - 2.0 * ui.spacing().item_spacing.x) / 3.0;
        tab_row(
            ui,
            &mut self.report_tab,
            &[
                (ReportTab::Sugar, "Glucose"),
                (ReportTab::Insulin, "Insulin"),
                (ReportTab::Carbs, "Carbs"),
            ],
            w,
        );
        ui.add_space(6.0);
        ui.horizontal(|ui| {
            for (h, label) in [(24u32, "24 hours"), (72, "3 days"), (168, "7 days")] {
                ui.selectable_value(&mut self.report_hours, h, label);
            }
        });
        ui.add_space(10.0);

        match self.report_tab {
            ReportTab::Sugar => self.report_sugar_ui(ui),
            ReportTab::Insulin => self.report_insulin_ui(ui),
            ReportTab::Carbs => self.report_carbs_ui(ui),
        }
    }

    fn report_sugar_ui(&mut self, ui: &mut egui::Ui) {
        match self.report_stats(self.report_hours) {
            None => {
                ui.label(RichText::new("No data for the selected period").color(Color32::GRAY));
            }
            Some(s) => {
                let total = s.total() as f64;
                ui.vertical_centered(|ui| {
                    draw_pie(
                        ui,
                        &[
                            (s.high as f64, HIGH_COLOR),
                            (s.normal as f64, NORMAL_COLOR),
                            (s.low as f64, LOW_COLOR),
                        ],
                        95.0,
                        &format!("{:.1}", s.avg),
                    );
                });
                ui.add_space(14.0);

                let rows = [
                    (format!("High (above {:.0})", HIGH_LIMIT), s.high, HIGH_COLOR),
                    (
                        format!("In range ({:.1}–{:.0})", LOW_LIMIT, HIGH_LIMIT),
                        s.normal,
                        NORMAL_COLOR,
                    ),
                    (format!("Low (below {:.1})", LOW_LIMIT), s.low, LOW_COLOR),
                ];
                for (label, count, color) in rows {
                    ui.horizontal(|ui| {
                        let (r, _) =
                            ui.allocate_exact_size(egui::vec2(16.0, 16.0), egui::Sense::hover());
                        ui.painter().rect_filled(r, 4.0, color);
                        ui.label(
                            RichText::new(format!(
                                "{}: {:.0}%  ({} readings)",
                                label,
                                count as f64 / total * 100.0,
                                count
                            ))
                            .size(15.0),
                        );
                    });
                }

                ui.add_space(12.0);
                ui.separator();
                ui.add_space(6.0);
                ui.label(format!(
                    "Average glucose: {:.1} mmol/L   Min: {:.1}   Max: {:.1}",
                    s.avg, s.min, s.max
                ));
                ui.label(
                    RichText::new(format!(
                        "Readings in period: {}{}",
                        s.total(),
                        if self.applied_offset().abs() > 0.0 {
                            ", calibration applied"
                        } else {
                            ""
                        }
                    ))
                    .small()
                    .color(Color32::GRAY),
                );
            }
        }
    }

    fn report_insulin_ui(&mut self, ui: &mut egui::Ui) {
        let cutoff = Local::now().timestamp() - self.report_hours as i64 * 3600;
        let mut entries: Vec<InsulinEntry> = self
            .settings
            .insulin_log
            .iter()
            .filter(|e| e.ts >= cutoff)
            .cloned()
            .collect();
        entries.sort_by_key(|e| std::cmp::Reverse(e.ts));

        if entries.is_empty() {
            ui.label(
                RichText::new("No doses for the selected period. Add them in the “+ Dose” tab.")
                    .color(Color32::GRAY),
            );
            return;
        }

        let total: f64 = entries.iter().map(|e| e.units).sum();
        ui.label(
            RichText::new(format!("Total: {:.1} U   Doses: {}", total, entries.len()))
                .size(16.0)
                .strong(),
        );
        ui.add_space(6.0);

        let mut remove_id: Option<u64> = None;
        egui::ScrollArea::vertical()
            .auto_shrink([false, true])
            .max_height(ui.available_height())
            .show(ui, |ui| {
                let mut last_day: Option<NaiveDate> = None;
                for e in &entries {
                    let day = day_of(e.ts);
                    if day != last_day {
                        last_day = day;
                        let day_total: f64 = entries
                            .iter()
                            .filter(|x| day_of(x.ts) == day)
                            .map(|x| x.units)
                            .sum();
                        let label = day
                            .map(|d| d.format("%m.%d.%Y").to_string())
                            .unwrap_or_default();
                        ui.add_space(6.0);
                        ui.label(
                            RichText::new(format!("{} — total {:.1} U", label, day_total))
                                .color(ORANGE)
                                .strong(),
                        );
                    }
                    ui.horizontal(|ui| {
                        ui.label(format!(
                            "{}   —   {:.1} U   {}",
                            fmt_ts(e.ts),
                            e.units,
                            e.kind.label()
                        ));
                        if ui.small_button("Delete").clicked() {
                            remove_id = Some(e.id);
                        }
                    });
                }
            });

        if let Some(id) = remove_id {
            self.settings.insulin_log.retain(|e| e.id != id);
            self.doses.retain(|d| d.log_id != Some(id));
            self.picker_sel.remove(&id);
            save_settings(&self.settings);
        }
    }

    fn report_carbs_ui(&mut self, ui: &mut egui::Ui) {
        let cutoff = Local::now().timestamp() - self.report_hours as i64 * 3600;
        let entries: Vec<&CarbEntry> = self
            .settings
            .carb_log
            .iter()
            .filter(|e| e.ts >= cutoff)
            .collect();

        if entries.is_empty() {
            ui.label(
                RichText::new("No carbs for the selected period. Add them in the “+ Dose → Food” tab.")
                    .color(Color32::GRAY),
            );
            return;
        }

        let mut by_day: BTreeMap<NaiveDate, (f64, usize)> = BTreeMap::new();
        for e in &entries {
            if let Some(d) = day_of(e.ts) {
                let v = by_day.entry(d).or_insert((0.0, 0));
                v.0 += e.grams;
                v.1 += 1;
            }
        }
        let total: f64 = entries.iter().map(|e| e.grams).sum();
        let meals = entries.len();
        let days = by_day.len().max(1) as f64;

        ui.label(
            RichText::new(format!(
                "Total: {:.0} g ({:.1} XE)   Meals: {}",
                total,
                total / CARB_G_PER_XE,
                meals
            ))
            .size(16.0)
            .strong(),
        );
        ui.label(format!(
            "Average per day: {:.0} g ({:.1} XE)   per meal: {:.0} g",
            total / days,
            total / days / CARB_G_PER_XE,
            total / meals as f64
        ));
        ui.label(
            RichText::new(format!(
                "Averages are over {} day(s) with entries",
                by_day.len()
            ))
            .small()
            .color(Color32::GRAY),
        );

        if by_day.len() >= 2 {
            let mut ranked: Vec<(NaiveDate, f64)> =
                by_day.iter().map(|(d, v)| (*d, v.0)).collect();
            ranked.sort_by(|a, b| b.1.partial_cmp(&a.1).unwrap_or(std::cmp::Ordering::Equal));
            ui.add_space(6.0);
            ui.label(RichText::new("Top days:").strong());
            for (d, g) in ranked.iter().take(3) {
                ui.label(format!("{} — {:.0} g ({:.1} XE)", d.format("%m.%d"), g, g / CARB_G_PER_XE));
            }
        }

        ui.add_space(8.0);
        ui.separator();
        ui.add_space(6.0);

        let max_day = by_day
            .values()
            .map(|v| v.0)
            .fold(0.0, f64::max)
            .max(1.0);
        egui::ScrollArea::vertical()
            .auto_shrink([false, true])
            .max_height(ui.available_height())
            .show(ui, |ui| {
                for (d, (g, n)) in by_day.iter().rev() {
                    ui.label(format!(
                        "{} — {:.0} g ({:.1} XE), meals: {}",
                        d.format("%m.%d.%Y"),
                        g,
                        g / CARB_G_PER_XE,
                        n
                    ));
                    let (rect, _) = ui.allocate_exact_size(
                        egui::vec2(ui.available_width(), 8.0),
                        egui::Sense::hover(),
                    );
                    let frac = (g / max_day).clamp(0.0, 1.0) as f32;
                    ui.painter().rect_filled(
                        egui::Rect::from_min_size(
                            rect.min,
                            egui::vec2(rect.width() * frac, rect.height()),
                        ),
                        3.0,
                        ORANGE,
                    );
                    ui.add_space(4.0);
                }
            });
    }

    fn chart_ui(&mut self, ui: &mut egui::Ui) {
        ui.horizontal(|ui| {
            ui.label(RichText::new("Glucose chart").strong().color(ORANGE));
            for h in [3u32, 6, 12, 24] {
                ui.selectable_value(&mut self.chart_hours, h, format!("{} h", h));
            }
        });

        let now_ms = Local::now().timestamp_millis();
        let hours = self.chart_hours as f64;

        let pts: Vec<[f64; 2]> = self
            .history
            .iter()
            .rev()
            .filter_map(|&(ts, raw)| {
                let x = -((now_ms - ts) as f64) / 3_600_000.0;
                if x < -hours {
                    None
                } else {
                    Some([x, self.corrected(raw)])
                }
            })
            .collect();

        let marks: Vec<[f64; 2]> = self
            .settings
            .cal
            .iter()
            .filter_map(|p| {
                let x = -((now_ms - p.ts * 1000) as f64) / 3_600_000.0;
                if x < -hours {
                    None
                } else {
                    Some([x, p.meter])
                }
            })
            .collect();

        let mark_color = if ui.visuals().dark_mode {
            Color32::WHITE
        } else {
            Color32::BLACK
        };

        Plot::new("bg_plot")
            .height(190.0)
            .allow_drag(false)
            .allow_zoom(false)
            .allow_scroll(false)
            .allow_boxed_zoom(false)
            .include_y(2.0)
            .include_y(14.0)
            .include_x(-hours)
            .include_x(0.0)
            .x_axis_label("hours ago")
            .y_axis_label("mmol/L")
            .show(ui, |plot_ui| {
                plot_ui.hline(HLine::new(LOW_LIMIT).color(LOW_COLOR));
                plot_ui.hline(HLine::new(HIGH_LIMIT).color(Color32::from_rgb(255, 190, 110)));
                plot_ui.line(Line::new(PlotPoints::from(pts)).color(ORANGE).width(2.5_f32));
                if !marks.is_empty() {
                    plot_ui.points(
                        Points::new(PlotPoints::from(marks))
                            .radius(5.0_f32)
                            .color(mark_color)
                            .name("Meter"),
                    );
                }
            });
        ui.label(
            RichText::new("Dots — meter readings. Lines: 3.9 and 10 mmol/L.")
                .small()
                .color(Color32::GRAY),
        );
    }

    fn calc_window(&mut self, ctx: &egui::Context) {
        let mut open = true;
        let mut remove: Option<usize> = None;
        let mut do_apply = false;
        let mut do_cancel = false;

        let bg = self.current_bg();
        let adj = self.calc_bg();
        let trend_info = self.trend_delta();
        let isf = self.settings.isf;
        let ready = self.current_calc();
        let raw = bg
            .zip(adj)
            .map(|(b, a)| calculate(b, a, isf, 0.0, 0.0));

        let recent: Vec<InsulinEntry> = {
            let now = Local::now().timestamp();
            let mut v: Vec<InsulinEntry> = self
                .settings
                .insulin_log
                .iter()
                .filter(|e| ((now - e.ts) as f64) / 60.0 < e.kind.duration_min())
                .cloned()
                .collect();
            v.sort_by_key(|e| std::cmp::Reverse(e.ts));
            v
        };

        let recent_carbs: Vec<CarbEntry> = {
            let now = Local::now().timestamp();
            let mut v: Vec<CarbEntry> = self
                .settings
                .carb_log
                .iter()
                .filter(|e| ((now - e.ts) as f64) / 60.0 < CARB_ACTIVE_MIN)
                .cloned()
                .collect();
            v.sort_by_key(|e| std::cmp::Reverse(e.ts));
            v
        };
        let mut remove_carb: Option<usize> = None;
        let mut do_apply_carbs = false;
        let mut do_cancel_carbs = false;
        let carb_grams_total: f64 = self.carbs.iter().map(|c| c.grams).sum();

        egui::Window::new(RichText::new("How much to inject").color(ORANGE))
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .vscroll(true)
            .show(ctx, |ui| {
                ui.set_min_width(340.0);
                tab_row(
                    ui,
                    &mut self.calc_tab,
                    &[
                        (CalcTab::Raw, "Raw value"),
                        (CalcTab::Ready, "Ready value"),
                    ],
                    165.0,
                );
                ui.add_space(8.0);
                if ui
                    .checkbox(
                        &mut self.settings.use_trend,
                        "Account for glucose trend (30 min)",
                    )
                    .changed()
                {
                    save_settings(&self.settings);
                }
                ui.add_space(4.0);

                match self.calc_tab {
                    CalcTab::Raw => {
                        ui.label(
                            RichText::new(
                                "Calculation without insulin you have already taken.",
                            )
                            .small()
                            .color(Color32::GRAY),
                        );
                        ui.add_space(6.0);
                        match (&raw, bg) {
                            (Some(c), Some(b)) => {
                                ui.label(format!(
                                    "Glucose: {:.1} mmol/L, target: {:.1}\n\
                                     Correction needed: {:.2} U",
                                    b, TARGET, c.correction
                                ));
                                if let Some((d, src)) = trend_info {
                                    if d.abs() >= 0.05 {
                                        ui.label(
                                            RichText::new(format!(
                                                "Trend-adjusted glucose: {:.1} mmol/L ({:+.1} in {} min, {})",
                                                b + d,
                                                d,
                                                TREND_HORIZON_MIN as i64,
                                                src
                                            ))
                                            .small()
                                            .color(Color32::GRAY),
                                        );
                                    }
                                }
                                ui.add_space(4.0);
                                ui.label(
                                    RichText::new(format!("Raw value: {:.1} U", c.dose))
                                        .size(22.0)
                                        .strong()
                                        .color(ORANGE),
                                );
                            }
                            _ => {
                                ui.label("No glucose data");
                            }
                        }
                    }
                    CalcTab::Ready => {
                        ui.label("Doses counted in the calculation:");
                        ui.add_space(4.0);
                        if self.doses.is_empty() {
                            ui.label(RichText::new("none yet").color(Color32::GRAY));
                        }
                        for (i, d) in self.doses.iter().enumerate() {
                            ui.horizontal(|ui| {
                                let mut tag = String::new();
                                if d.log_id.is_some() {
                                    tag.push_str("  (from log)");
                                }
                                if !d.kind.counts() {
                                    tag.push_str("  (basal, not counted)");
                                }
                                ui.label(format!(
                                    "{}  —  {:.1} U  {}{}",
                                    d.time.format("%H:%M"),
                                    d.units,
                                    d.kind.label(),
                                    tag
                                ));
                                if ui.small_button("Remove").clicked() {
                                    remove = Some(i);
                                }
                            });
                        }

                        ui.add_space(8.0);
                        if ui.add(Self::orange_button("Add from log")).clicked() {
                            self.show_picker = !self.show_picker;
                            if self.show_picker {
                                self.picker_sel =
                                    self.doses.iter().filter_map(|d| d.log_id).collect();
                            }
                        }

                        if self.show_picker {
                            ui.add_space(6.0);
                            egui::Frame::group(ui.style()).show(ui, |ui| {
                                ui.label("Doses from the log (still active):");
                                if recent.is_empty() {
                                    ui.label(
                                        RichText::new(
                                            "No recent doses. Add them in the “+ Dose” tab.",
                                        )
                                        .color(Color32::GRAY),
                                    );
                                }
                                for e in &recent {
                                    let mut checked = self.picker_sel.contains(&e.id);
                                    if ui
                                        .checkbox(
                                            &mut checked,
                                            format!(
                                                "{}  —  {:.1} U  {}",
                                                fmt_ts(e.ts),
                                                e.units,
                                                e.kind.label()
                                            ),
                                        )
                                        .changed()
                                    {
                                        if checked {
                                            self.picker_sel.insert(e.id);
                                        } else {
                                            self.picker_sel.remove(&e.id);
                                        }
                                    }
                                }
                                ui.add_space(4.0);
                                ui.horizontal(|ui| {
                                    if ui.add(Self::orange_button("Apply")).clicked() {
                                        do_apply = true;
                                    }
                                    if ui.button("Cancel").clicked() {
                                        do_cancel = true;
                                    }
                                });
                            });
                        }

                        ui.add_space(8.0);
                        ui.separator();
                        ui.label("Add a dose manually:");
                        ui.horizontal(|ui| {
                            ui.label("Time");
                            ui.add(
                                egui::TextEdit::singleline(&mut self.time_input)
                                    .hint_text("HH:MM")
                                    .desired_width(60.0),
                            );
                            if ui.small_button("Now").clicked() {
                                self.time_input = Local::now().format("%H:%M").to_string();
                            }
                        });
                        ui.horizontal(|ui| {
                            ui.label("Units ");
                            ui.add(
                                egui::TextEdit::singleline(&mut self.units_input)
                                    .hint_text("0")
                                    .desired_width(60.0),
                            );
                        });
                        ui.label("Insulin type:");
                        ui.horizontal_wrapped(|ui| {
                            for k in InsulinKind::ALL {
                                ui.selectable_value(&mut self.calc_kind, k, k.label());
                            }
                        });
                        ui.label(
                            RichText::new(self.calc_kind.describe())
                                .small()
                                .color(Color32::GRAY),
                        );
                        if ui.add(Self::orange_button("Add")).clicked() {
                            match parse_units(&self.units_input).and_then(|u| {
                                parse_time_within(&self.time_input, INPUT_WINDOW_MIN)
                                    .map(|t| (u, t))
                            }) {
                                Ok((units, time)) => {
                                    self.pending = Some(Pending::InsulinManual {
                                        units,
                                        kind: self.calc_kind,
                                        time,
                                    });
                                    self.dose_error.clear();
                                }
                                Err(e) => self.dose_error = e,
                            }
                        }
                        if !self.dose_error.is_empty() {
                            ui.colored_label(Color32::RED, &self.dose_error);
                        }

                        ui.add_space(8.0);
                        ui.separator();
                        ui.label("Carbs counted in the calculation:");
                        ui.add_space(4.0);
                        if self.carbs.is_empty() {
                            ui.label(RichText::new("none yet").color(Color32::GRAY));
                        }
                        let now_c = Local::now();
                        for (i, c) in self.carbs.iter().enumerate() {
                            ui.horizontal(|ui| {
                                let active = ((1.0
                                    - carb_absorbed(
                                        (now_c - c.time).num_seconds() as f64 / 60.0,
                                    ))
                                .clamp(0.0, 1.0)
                                    * 100.0)
                                    .round();
                                ui.label(format!(
                                    "{}  —  {:.0} g (≈{:.1} XE)  {:.0}% active",
                                    c.time.format("%H:%M"),
                                    c.grams,
                                    c.grams / CARB_G_PER_XE,
                                    active
                                ));
                                if ui.small_button("Remove").clicked() {
                                    remove_carb = Some(i);
                                }
                            });
                        }

                        ui.add_space(8.0);
                        if ui.add(Self::orange_button("Add from food log")).clicked() {
                            self.show_carb_picker = !self.show_carb_picker;
                            if self.show_carb_picker {
                                self.carb_picker_sel =
                                    self.carbs.iter().filter_map(|c| c.log_id).collect();
                            }
                        }

                        if self.show_carb_picker {
                            ui.add_space(6.0);
                            egui::Frame::group(ui.style()).show(ui, |ui| {
                                ui.label("Meals from the food log (still active):");
                                if recent_carbs.is_empty() {
                                    ui.label(
                                        RichText::new(
                                            "No recent meals. Add them in the “+ Dose → Food” tab.",
                                        )
                                        .color(Color32::GRAY),
                                    );
                                }
                                for e in &recent_carbs {
                                    let mut checked = self.carb_picker_sel.contains(&e.id);
                                    if ui
                                        .checkbox(
                                            &mut checked,
                                            format!(
                                                "{}  —  {:.0} g (≈{:.1} XE)",
                                                fmt_ts(e.ts),
                                                e.grams,
                                                e.grams / CARB_G_PER_XE
                                            ),
                                        )
                                        .changed()
                                    {
                                        if checked {
                                            self.carb_picker_sel.insert(e.id);
                                        } else {
                                            self.carb_picker_sel.remove(&e.id);
                                        }
                                    }
                                }
                                ui.add_space(4.0);
                                ui.horizontal(|ui| {
                                    if ui.add(Self::orange_button("Apply")).clicked() {
                                        do_apply_carbs = true;
                                    }
                                    if ui.button("Cancel").clicked() {
                                        do_cancel_carbs = true;
                                    }
                                });
                            });
                        }

                        ui.add_space(6.0);
                        ui.label("Add carbs manually:");
                        ui.horizontal(|ui| {
                            ui.label("Time");
                            ui.add(
                                egui::TextEdit::singleline(&mut self.carb_time_input)
                                    .hint_text("HH:MM")
                                    .desired_width(60.0),
                            );
                            if ui.small_button("Now").clicked() {
                                self.carb_time_input = Local::now().format("%H:%M").to_string();
                            }
                        });
                        ui.horizontal(|ui| {
                            ui.label("Carbs, g");
                            ui.add(
                                egui::TextEdit::singleline(&mut self.carb_grams_input)
                                    .hint_text("0")
                                    .desired_width(60.0),
                            );
                        });
                        if ui.add(Self::orange_button("Add")).clicked() {
                            match parse_grams(&self.carb_grams_input).and_then(|g| {
                                parse_time_within(&self.carb_time_input, CARB_ACTIVE_MIN as i64)
                                    .map(|t| (g, t))
                            }) {
                                Ok((grams, time)) => {
                                    self.pending = Some(Pending::CarbManual { grams, time });
                                    self.carb_error.clear();
                                }
                                Err(e) => self.carb_error = e,
                            }
                        }
                        if !self.carb_error.is_empty() {
                            ui.colored_label(Color32::RED, &self.carb_error);
                        }

                        ui.add_space(8.0);
                        ui.separator();
                        if let Some(c) = &ready {
                            if let Some((d, src)) = trend_info {
                                if d.abs() >= 0.05 {
                                    ui.label(
                                        RichText::new(format!(
                                            "Glucose for the calculation includes a trend of {:+.1} mmol/L in {} min ({})",
                                            d,
                                            TREND_HORIZON_MIN as i64,
                                            src
                                        ))
                                        .small()
                                        .color(Color32::GRAY),
                                    );
                                }
                            }
                            ui.label(format!(
                                "Correction for glucose: {:.2} U\nCarbs ({:.0} g ≈ {:.1} XE): {:.2} U\nActive insulin: ≈{:.2} U",
                                c.correction,
                                carb_grams_total,
                                carb_grams_total / CARB_G_PER_XE,
                                c.carb_dose,
                                c.iob
                            ));
                            if c.low {
                                ui.colored_label(
                                    Color32::RED,
                                    "Glucose is low or falling toward low — do not inject; treat the low first.",
                                );
                            }
                            ui.add_space(4.0);
                            ui.label(
                                RichText::new(format!("Ready value: {:.1} U", c.dose))
                                    .size(22.0)
                                    .strong()
                                    .color(ORANGE),
                            );
                        } else {
                            ui.label("No glucose data");
                        }
                    }
                }

                ui.add_space(8.0);
                ui.label(
                    RichText::new("Rough calculation. You are responsible for the dose.")
                        .small()
                        .color(Color32::GRAY),
                );
            });

        if let Some(i) = remove {
            self.doses.remove(i);
        }
        if do_apply {
            self.apply_picker();
        }
        if do_cancel {
            self.show_picker = false;
        }
        if let Some(i) = remove_carb {
            self.carbs.remove(i);
        }
        if do_apply_carbs {
            self.apply_carb_picker();
        }
        if do_cancel_carbs {
            self.show_carb_picker = false;
        }
        if !open {
            self.show_calc = false;
            self.show_picker = false;
            self.show_carb_picker = false;
        }
    }

    fn cal_window(&mut self, ctx: &egui::Context) {
        let mut open = true;
        let mut remove: Option<usize> = None;
        let offset = self.cal_offset();

        egui::Window::new(RichText::new("Meter calibration").color(ORANGE))
            .open(&mut open)
            .collapsible(false)
            .resizable(false)
            .show(ctx, |ui| {
                ui.set_max_width(340.0);
                ui.label(
                    RichText::new(
                        "Measure your glucose with a meter and enter the reading. \
                         It is best to calibrate when glucose is stable (arrow →): \
                         during a rapid rise or fall the sensor lags behind blood.",
                    )
                    .small()
                    .color(Color32::GRAY),
                );
                ui.add_space(6.0);

                ui.label("Readings entered (last 24 hours):");
                if self.settings.cal.is_empty() {
                    ui.label(RichText::new("none yet").color(Color32::GRAY));
                }
                for (i, p) in self.settings.cal.iter().enumerate() {
                    ui.horizontal(|ui| {
                        ui.label(format!(
                            "{}  meter {:.1} / sensor {:.1}",
                            fmt_ts(p.ts),
                            p.meter,
                            p.cgm
                        ));
                        if ui.small_button("Delete").clicked() {
                            remove = Some(i);
                        }
                    });
                }

                ui.add_space(8.0);
                ui.separator();
                ui.label("Add a reading:");
                ui.horizontal(|ui| {
                    ui.label("Meter, mmol/L");
                    ui.add(
                        egui::TextEdit::singleline(&mut self.cal_value_input)
                            .hint_text("6.4")
                            .desired_width(60.0),
                    );
                });
                ui.horizontal(|ui| {
                    ui.label("Time");
                    ui.add(
                        egui::TextEdit::singleline(&mut self.cal_time_input)
                            .hint_text("HH:MM")
                            .desired_width(60.0),
                    );
                    if ui.small_button("Now").clicked() {
                        self.cal_time_input = Local::now().format("%H:%M").to_string();
                    }
                });
                if ui.add(Self::orange_button("Add")).clicked() {
                    let meter: f64 = self
                        .cal_value_input
                        .trim()
                        .replace(',', ".")
                        .parse()
                        .unwrap_or(0.0);
                    if !(1.0..=33.0).contains(&meter) {
                        self.cal_error =
                            "Enter a meter reading from 1 to 33 mmol/L".into();
                    } else {
                        match parse_time_within(&self.cal_time_input, CAL_INPUT_WINDOW_MIN) {
                            Ok(dt) => match self.nearest_cgm(dt) {
                                Some(cgm) => {
                                    self.settings.cal.push(CalPair {
                                        ts: dt.timestamp(),
                                        meter,
                                        cgm,
                                    });
                                    self.settings.cal.sort_by_key(|p| p.ts);
                                    save_settings(&self.settings);
                                    self.cal_value_input.clear();
                                    self.cal_error.clear();
                                }
                                None => {
                                    self.cal_error = format!(
                                        "No sensor data near this time (±{} min). \
                                         Tap “Refresh” and try again.",
                                        CAL_MATCH_MIN
                                    );
                                }
                            },
                            Err(e) => self.cal_error = e,
                        }
                    }
                }
                if !self.cal_error.is_empty() {
                    ui.colored_label(Color32::RED, &self.cal_error);
                }

                ui.add_space(8.0);
                ui.separator();
                if ui
                    .checkbox(&mut self.settings.use_cal, "Apply calibration")
                    .changed()
                {
                    save_settings(&self.settings);
                }
                match offset {
                    Some(o) => {
                        ui.label(format!(
                            "Average difference (meter − sensor): {:+.2} mmol/L",
                            o
                        ));
                        if o.abs() > MAX_CAL {
                            ui.colored_label(
                                Color32::RED,
                                format!(
                                    "Difference exceeds {:.0} mmol/L; at most ±{:.0} is applied. \
                                     Check the sensor and the meter.",
                                    MAX_CAL, MAX_CAL
                                ),
                            );
                        }
                    }
                    None => {
                        ui.label(RichText::new("Correction is not applied").color(Color32::GRAY));
                    }
                }
                ui.add_space(4.0);
                ui.label(
                    RichText::new(format!(
                        "Correction is the average of the last {} readings; readings and dose \
                         calculation use the corrected value.",
                        CAL_LAST_N
                    ))
                    .small()
                    .color(Color32::GRAY),
                );
            });

        if let Some(i) = remove {
            self.settings.cal.remove(i);
            save_settings(&self.settings);
        }
        if !open {
            self.show_cal = false;
        }
    }
}

impl Drop for App {
    fn drop(&mut self) {
        if let Ok(mut g) = self.shared.lock() {
            g.quit = true;
        }
        if let Some(h) = self.tray_thread.take() {
            let _ = h.join();
        }
    }
}

impl eframe::App for App {
    fn update(&mut self, ctx: &egui::Context, _frame: &mut eframe::Frame) {
        while let Ok(res) = self.rx.try_recv() {
            self.loading = false;
            match res {
                Ok(f) => {
                    if self.pending_full {
                        self.full_loaded = true;
                        self.last_full = Instant::now();
                    }
                    if let Ok(mut g) = self.shared.lock() {
                        g.raw = Some((f.latest.mmol, f.latest.trend, f.latest.ts_ms));
                        g.last_update = Instant::now();
                    }
                    self.reading = Some(f.latest);
                    self.merge_history(f.history);
                    self.fetch_error.clear();
                }
                Err(e) => self.fetch_error = e,
            }
        }

        let now = Local::now();
        let bg = bg_color(self.settings.dark);

        self.doses.retain(|d| {
            ((now - d.time).num_seconds() as f64 / 60.0) < d.kind.duration_min()
        });
        self.carbs
            .retain(|c| ((now - c.time).num_seconds() as f64 / 60.0) < CARB_ACTIVE_MIN);

        let cutoff = now.timestamp() - CAL_MAX_AGE_SEC;
        let before = self.settings.cal.len();
        self.settings.cal.retain(|p| p.ts >= cutoff);
        if self.settings.cal.len() != before {
            save_settings(&self.settings);
        }

        let log_cutoff = now.timestamp() - INSULIN_KEEP_SEC;
        let before = self.settings.insulin_log.len();
        self.settings.insulin_log.retain(|e| e.ts >= log_cutoff);
        if self.settings.insulin_log.len() != before {
            save_settings(&self.settings);
        }
        let before_carbs = self.settings.carb_log.len();
        self.settings.carb_log.retain(|e| e.ts >= log_cutoff);
        if self.settings.carb_log.len() != before_carbs {
            save_settings(&self.settings);
        }

        let logged_in = matches!(
            self.screen,
            Screen::Main | Screen::AddDose | Screen::Report | Screen::Address
        );

        if logged_in && self.pending.is_none() {
            let (hk_r, hk_n, hk_m) = ctx.input_mut(|i| {
                (
                    i.consume_key(egui::Modifiers::CTRL, egui::Key::R),
                    i.consume_key(egui::Modifiers::CTRL, egui::Key::N),
                    i.consume_key(egui::Modifiers::CTRL, egui::Key::M),
                )
            });
            if hk_r {
                self.start_fetch(ctx, true);
            }
            if hk_n {
                self.open_add(AddTab::Insulin);
            }
            if hk_m {
                self.open_add(AddTab::Food);
            }
        }
        if logged_in
            && !self.loading
            && self.last_fetch.elapsed() >= Duration::from_secs(REFRESH_SECS)
        {
            self.start_fetch(ctx, false);
        }
        ctx.request_repaint_after(Duration::from_secs(1));

        egui::TopBottomPanel::top("bar")
            .exact_height(8.0)
            .frame(egui::Frame::none().fill(ORANGE))
            .show(ctx, |_| {});

        egui::TopBottomPanel::bottom("version")
            .exact_height(20.0)
            .frame(egui::Frame::none().fill(bg))
            .show(ctx, |ui| {
                ui.with_layout(egui::Layout::right_to_left(egui::Align::Center), |ui| {
                    ui.add_space(8.0);
                    ui.label(
                        RichText::new(format!("version {}", VERSION))
                            .small()
                            .color(Color32::GRAY),
                    );
                });
            });

        if logged_in {
            egui::TopBottomPanel::bottom("nav")
                .frame(egui::Frame::none().fill(bg).inner_margin(8.0))
                .show(ctx, |ui| self.nav_ui(ui));
        }

        if self.screen == Screen::Main {
            egui::TopBottomPanel::bottom("chart")
                .frame(egui::Frame::none().fill(bg).inner_margin(12.0))
                .show(ctx, |ui| self.chart_ui(ui));
        }

        egui::CentralPanel::default()
            .frame(egui::Frame::none().fill(bg).inner_margin(20.0))
            .show(ctx, |ui| match self.screen {
                Screen::Disclaimer => self.disclaimer_ui(ui),
                Screen::Setup => self.address_form(ui, ctx, "Nightscout", "Sign in"),
                Screen::Main => self.main_ui(ui, ctx),
                Screen::AddDose => self.add_dose_ui(ui),
                Screen::Report => self.report_ui(ui),
                Screen::Address => self.address_form(ui, ctx, "Nightscout address", "Save"),
            });

        let offset = self.applied_offset();
        if let Ok(mut g) = self.shared.lock() {
            if g.url != self.settings.url {
                g.url = self.settings.url.clone();
                g.raw = None;
            }
            g.offset = offset;
        }

        let mut dark = self.settings.dark;
        egui::Area::new(egui::Id::new("theme_toggle"))
            .anchor(egui::Align2::RIGHT_TOP, egui::vec2(-14.0, 18.0))
            .order(egui::Order::Foreground)
            .show(ctx, |ui| {
                ui.horizontal(|ui| {
                    ui.label(RichText::new("Dark").size(13.0).color(Color32::GRAY));
                    theme_switch(ui, &mut dark);
                });
            });
        if dark != self.settings.dark {
            self.settings.dark = dark;
            apply_theme(ctx, dark);
            save_settings(&self.settings);
            ctx.request_repaint();
        }

        self.confirm_ui(ctx);
    }
}

fn main() -> eframe::Result<()> {
    let options = eframe::NativeOptions {
        viewport: egui::ViewportBuilder::default()
            .with_inner_size([460.0, 860.0])
            .with_min_inner_size([400.0, 740.0]),
        ..Default::default()
    };
    eframe::run_native(
        "Juno",
        options,
        Box::new(|cc| Ok(Box::new(App::new(cc)))),
    )
}
