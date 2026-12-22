use serde_json::{json, Map, Value};
use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::{Arc, Mutex};
use std::time::{SystemTime, UNIX_EPOCH};
use tauri::{AppHandle, Manager, State};

mod overlay;
mod audio;

const MAX_SONGS: usize = 20_000;
const MAX_SONG_TEXT_BYTES: u64 = 2 * 1024 * 1024;
const AUDIO_EXTENSIONS: &[&str] = &["aac", "aif", "aiff", "flac", "m4a", "mp3", "oga", "ogg", "opus", "wav"];
const IMAGE_EXTENSIONS: &[&str] = &["jpg", "jpeg", "png", "webp"];
const VIDEO_EXTENSIONS: &[&str] = &["avi", "divx", "m2v", "mkv", "mov", "mp4", "mpeg", "mpg", "ts", "webm", "wmv"];

#[derive(Default)]
struct RuntimeState {
    process_status: Arc<Mutex<Option<Value>>>,
    launching: Arc<Mutex<bool>>,
    audio: audio::AudioState,
}

#[derive(Clone)]
struct InputChannel {
    index: u32,
    player: u32,
}

#[derive(Clone)]
struct InputDevice {
    index: u32,
    name: String,
    latency: Option<i64>,
    latency_present: bool,
    channels: Vec<InputChannel>,
}

fn project_root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .parent()
        .and_then(Path::parent)
        .unwrap_or_else(|| Path::new("."))
        .to_path_buf()
}

fn home_dir() -> PathBuf {
    let variable = if cfg!(windows) { "USERPROFILE" } else { "HOME" };
    std::env::var_os(variable)
        .map(PathBuf::from)
        .unwrap_or_else(|| PathBuf::from("."))
}

fn launcher_data_dir() -> PathBuf {
    if let Some(path) = std::env::var_os("USDX_LAUNCHER_HOME") {
        let path = PathBuf::from(path);
        return if path.is_absolute() { path } else { project_root().join(path) };
    }
    if cfg!(windows) {
        std::env::var_os("APPDATA")
            .map(PathBuf::from)
            .unwrap_or_else(|| home_dir().join("AppData").join("Roaming"))
            .join("usdx-launcher")
    } else if cfg!(target_os = "macos") {
        home_dir().join("Library").join("Application Support").join("usdx-launcher")
    } else {
        std::env::var_os("XDG_CONFIG_HOME")
            .map(PathBuf::from)
            .unwrap_or_else(|| home_dir().join(".config"))
            .join("usdx-launcher")
    }
}

fn default_config_path() -> PathBuf {
    let portable = project_root().join("game").join("config.ini");
    if portable.is_file() {
        return portable;
    }
    if cfg!(windows) {
        std::env::var_os("APPDATA")
            .map(PathBuf::from)
            .unwrap_or_else(|| home_dir().join("AppData").join("Roaming"))
            .join("ultrastardx")
            .join("config.ini")
    } else if cfg!(target_os = "macos") {
        home_dir()
            .join("Library")
            .join("Application Support")
            .join("UltraStar Deluxe")
            .join("config.ini")
    } else {
        home_dir().join(".ultrastardx").join("config.ini")
    }
}

fn default_executable_path() -> PathBuf {
    let filename = if cfg!(windows) { "ultrastardx.exe" } else { "ultrastardx" };
    project_root().join("game").join(filename)
}

fn resolve_user_path(value: &str) -> PathBuf {
    let expanded = if let Some(rest) = value.strip_prefix("~/") {
        home_dir().join(rest)
    } else if value == "~" {
        home_dir()
    } else {
        PathBuf::from(value)
    };
    if expanded.is_absolute() {
        expanded
    } else {
        project_root().join(expanded)
    }
}

fn parse_ini(text: &str) -> HashMap<String, HashMap<String, String>> {
    let mut sections = HashMap::<String, HashMap<String, String>>::new();
    let mut section = String::new();
    for line in text.trim_start_matches('\u{feff}').lines() {
        let trimmed = line.trim();
        if trimmed.is_empty() || trimmed.starts_with(';') || trimmed.starts_with('#') {
            continue;
        }
        if trimmed.starts_with('[') && trimmed.ends_with(']') {
            section = trimmed[1..trimmed.len() - 1].trim().to_ascii_lowercase();
            sections.entry(section.clone()).or_default();
        } else if let Some((key, value)) = line.split_once('=') {
            sections
                .entry(section.clone())
                .or_default()
                .insert(key.trim().to_ascii_lowercase(), value.trim().to_string());
        }
    }
    sections
}

fn ini_value(sections: &HashMap<String, HashMap<String, String>>, section: &str, key: &str) -> Option<String> {
    sections
        .get(&section.to_ascii_lowercase())
        .and_then(|values| values.get(&key.to_ascii_lowercase()))
        .cloned()
}

fn set_ini_value(text: &str, section: &str, key: &str, value: &str) -> String {
    let newline = if text.contains("\r\n") { "\r\n" } else { "\n" };
    let had_final_newline = text.ends_with('\n') || text.ends_with('\r');
    let mut lines: Vec<String> = text.lines().map(str::to_string).collect();
    let section_name = section.to_ascii_lowercase();
    let key_name = key.to_ascii_lowercase();
    let section_start = lines.iter().position(|line| {
        let trimmed = line.trim();
        trimmed.starts_with('[')
            && trimmed.ends_with(']')
            && trimmed[1..trimmed.len() - 1].trim().eq_ignore_ascii_case(&section_name)
    });

    match section_start {
        None => {
            if lines.last().is_some_and(|line| !line.trim().is_empty()) {
                lines.push(String::new());
            }
            lines.push(format!("[{section}]"));
            lines.push(format!("{key}={value}"));
        }
        Some(start) => {
            let end = (start + 1..lines.len())
                .find(|index| {
                    let line = lines[*index].trim();
                    line.starts_with('[') && line.ends_with(']')
                })
                .unwrap_or(lines.len());
            let matches: Vec<usize> = (start + 1..end)
                .filter(|index| {
                    lines[*index]
                        .split_once('=')
                        .is_some_and(|(existing, _)| existing.trim().eq_ignore_ascii_case(&key_name))
                })
                .collect();
            if matches.is_empty() {
                lines.insert(end, format!("{key}={value}"));
            } else {
                for index in matches {
                    lines[index] = format!("{key}={value}");
                }
            }
        }
    }

    let mut result = lines.join(newline);
    if had_final_newline {
        result.push_str(newline);
    }
    result
}

fn read_config(path: &Path) -> Result<String, String> {
    match fs::read_to_string(path) {
        Ok(text) => Ok(text.trim_start_matches('\u{feff}').to_string()),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(String::new()),
        Err(error) => Err(format!("Could not read config file: {error}")),
    }
}

fn load_saved_state() -> Result<Map<String, Value>, String> {
    let path = launcher_data_dir().join("settings.json");
    let text = match fs::read_to_string(path) {
        Ok(text) => text,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(Map::new()),
        Err(error) => return Err(format!("Could not read launcher settings: {error}")),
    };
    let value: Value = serde_json::from_str(&text)
        .map_err(|error| format!("Could not parse launcher settings: {error}"))?;
    value
        .as_object()
        .cloned()
        .ok_or_else(|| "Launcher settings must contain a JSON object.".to_string())
}

fn write_saved_state(state: &Map<String, Value>) -> Result<(), String> {
    let directory = launcher_data_dir();
    fs::create_dir_all(&directory).map_err(|error| format!("Could not create settings directory: {error}"))?;
    let contents = serde_json::to_string_pretty(state)
        .map_err(|error| format!("Could not serialize launcher settings: {error}"))?;
    fs::write(directory.join("settings.json"), format!("{contents}\n"))
        .map_err(|error| format!("Could not save launcher settings: {error}"))
}

fn path_from_saved(state: &Map<String, Value>, key: &str, fallback: PathBuf) -> PathBuf {
    state
        .get(key)
        .and_then(Value::as_str)
        .filter(|value| !value.trim().is_empty())
        .map(resolve_user_path)
        .unwrap_or(fallback)
}

fn configured_song_directories(sections: &HashMap<String, HashMap<String, String>>) -> Vec<Value> {
    let Some(entries) = sections.get("directories") else {
        return Vec::new();
    };
    let mut directories = Vec::new();
    for (key, value) in entries {
        let Some(suffix) = key.strip_prefix("songdir") else {
            continue;
        };
        if !suffix.is_empty() && !suffix.chars().all(|character| character.is_ascii_digit()) {
            continue;
        }
        let path = resolve_user_path(value);
        let index = suffix.parse::<u32>().unwrap_or(0);
        directories.push((index, json!({
            "key": format!("SongDir{suffix}"),
            "value": value,
            "path": path.to_string_lossy(),
            "exists": path.is_dir()
        })));
    }
    directories.sort_by_key(|(index, _)| *index);
    directories.into_iter().map(|(_, item)| item).collect()
}

fn configured_song_directory(sections: &HashMap<String, HashMap<String, String>>) -> Option<String> {
    let directories = configured_song_directories(sections);
    directories
        .iter()
        .find(|entry| entry["exists"] == true)
        .or_else(|| directories.first())
        .and_then(|entry| entry["path"].as_str())
        .map(str::to_string)
}

fn add_song_directory(text: &str, directory: &Path) -> String {
    let sections = parse_ini(text);
    let configured = sections.get("directories");
    let target = directory.canonicalize().unwrap_or_else(|_| directory.to_path_buf());
    let mut used = HashSet::new();
    if let Some(entries) = configured {
        for (key, value) in entries {
            let Some(suffix) = key.strip_prefix("songdir") else {
                continue;
            };
            if suffix.is_empty() || suffix.chars().all(|character| character.is_ascii_digit()) {
                if let Ok(index) = suffix.parse::<u32>() {
                    used.insert(index);
                }
                let existing = resolve_user_path(value).canonicalize().unwrap_or_else(|_| resolve_user_path(value));
                if existing == target {
                    return text.to_string();
                }
            }
        }
    }
    let mut index = 1;
    while used.contains(&index) {
        index += 1;
    }
    set_ini_value(text, "Directories", &format!("SongDir{index}"), &directory.to_string_lossy())
}

fn input_device_configs(sections: &HashMap<String, HashMap<String, String>>) -> Vec<InputDevice> {
    let Some(record) = sections.get("record") else {
        return Vec::new();
    };
    let mut devices = HashMap::<u32, InputDevice>::new();
    for (key, name) in record {
        let Some(index_text) = key.strip_prefix("devicename[").and_then(|value| value.strip_suffix(']')) else {
            continue;
        };
        let Ok(index) = index_text.parse::<u32>() else {
            continue;
        };
        if index == 0 {
            continue;
        }
        let latency_key = format!("latency[{index}]");
        devices.insert(index, InputDevice {
            index,
            name: name.clone(),
            latency: record.get(&latency_key).and_then(|value| value.parse::<i64>().ok()),
            latency_present: record.contains_key(&latency_key),
            channels: Vec::new(),
        });
    }
    for (key, value) in record {
        let Some((channel_text, device_text)) = key.strip_prefix("channel").and_then(|rest| rest.split_once('[')) else {
            continue;
        };
        let Some(device_text) = device_text.strip_suffix(']') else {
            continue;
        };
        let (Ok(channel), Ok(device)) = (channel_text.parse::<u32>(), device_text.parse::<u32>()) else {
            continue;
        };
        if channel == 0 {
            continue;
        }
        if let Some(input) = devices.get_mut(&device) {
            let player = value.parse::<u32>().unwrap_or(0);
            input.channels.push(InputChannel {
                index: channel,
                player: if player <= 12 { player } else { 0 },
            });
        }
    }
    let mut result: Vec<InputDevice> = devices.into_values().collect();
    for device in &mut result {
        device.channels.sort_by_key(|channel| channel.index);
    }
    result.sort_by_key(|device| device.index);
    result
}

fn input_device_indices_in_use(
    sections: &HashMap<String, HashMap<String, String>>,
) -> HashSet<u32> {
    let Some(record) = sections.get("record") else {
        return HashSet::new();
    };
    record
        .keys()
        .filter_map(|key| {
            if let Some(index) = key
                .strip_prefix("devicename[")
                .or_else(|| key.strip_prefix("latency["))
                .and_then(|value| value.strip_suffix(']'))
            {
                return index.parse::<u32>().ok();
            }
            key.strip_prefix("channel")
                .and_then(|value| value.split_once('['))
                .and_then(|(_, index)| index.strip_suffix(']'))
                .and_then(|index| index.parse::<u32>().ok())
        })
        .filter(|index| *index > 0)
        .collect()
}

fn input_devices_json(devices: &[InputDevice]) -> Vec<Value> {
    devices
        .iter()
        .map(|device| json!({
            "index": device.index,
            "name": device.name,
            "latency": device.latency,
            "latencyPresent": device.latency_present,
            "availability": "unknown",
            "channels": device.channels.iter().map(|channel| json!({
                "index": channel.index,
                "player": channel.player
            })).collect::<Vec<_>>()
        }))
        .collect()
}

fn read_audio_settings(sections: &HashMap<String, HashMap<String, String>>) -> Value {
    let record = sections.get("record");
    let sound = sections.get("sound");
    let volume = |key: &str, default: u32| -> u32 {
        let value = sound.and_then(|values| values.get(&key.to_ascii_lowercase()));
        match value.map(|item| item.trim()) {
            Some(item) if item.eq_ignore_ascii_case("off") => 0,
            Some(item) => item.trim_end_matches('%').parse::<u32>().unwrap_or(default).min(100),
            None => default,
        }
    };
    let devices = input_device_configs(sections);
    let mic_boost = record
        .and_then(|values| values.get("micboost"))
        .filter(|value| ["Off", "+6dB", "+12dB", "+18dB"].contains(&value.as_str()))
        .cloned()
        .unwrap_or_else(|| "Off".to_string());
    let threshold = record
        .and_then(|values| values.get("threshold"))
        .filter(|value| ["5%", "10%", "15%", "20%", "25%", "30%", "40%", "60%"].contains(&value.as_str()))
        .cloned()
        .unwrap_or_else(|| "10%".to_string());


let mut map = serde_json::Map::new();
map.insert("micDelay".to_string(), serde_json::json!(ini_value(sections, "game", "micdelay").and_then(|value| value.parse::<i64>().ok()).unwrap_or(140)));
map.insert("avDelay".to_string(), serde_json::json!(ini_value(sections, "game", "avdelay").and_then(|value| value.parse::<i64>().ok()).unwrap_or(0)));
map.insert("micBoost".to_string(), serde_json::json!(mic_boost));
map.insert("threshold".to_string(), serde_json::json!(threshold));
    let audio_output_buffer_size = {
        let value = ini_value(sections, "sound", "audiooutputbuffersize").unwrap_or_else(|| "Auto".to_string());
        if ["Auto", "256", "512", "1024", "2048", "4096", "8192", "16384", "32768", "65536"].contains(&value.as_str()) { value } else { "Auto".to_string() }
    };
    map.insert("audioOutputBufferSize".to_string(), serde_json::Value::String(audio_output_buffer_size));
map.insert("volumes".to_string(), serde_json::json!({
    "audioVolume": volume("audiovolume", 100),
    "vocalsVolume": volume("vocalsvolume", 100),
    "sfxVolume": volume("sfxvolume", 100),
    "backgroundMusicVolume": volume("backgroundmusicvolume", 40)
}));
map.insert("devices".to_string(), serde_json::Value::Array(input_devices_json(&devices)));
serde_json::Value::Object(map)
}

fn parse_integer(value: Option<&Value>, label: &str, default: i64, minimum: i64, maximum: i64) -> Result<i64, String> {
    let Some(value) = value else {
        return Ok(default);
    };
    let parsed = value
        .as_i64()
        .or_else(|| value.as_str().and_then(|text| text.parse::<i64>().ok()))
        .ok_or_else(|| format!("{label} must be an integer."))?;
    if parsed < minimum || parsed > maximum {
        return Err(format!("{label} must be between {minimum} and {maximum}."));
    }
    Ok(parsed)
}

fn apply_audio_settings(text: &str, payload: Option<&Value>) -> Result<String, String> {
    let Some(audio) = payload else {
        return Ok(text.to_string());
    };
    if !audio.is_object() {
        return Err("Audio settings payload must be an object.".to_string());
    }
    let sections = parse_ini(text);
    let mic_delay = parse_integer(audio.get("micDelay"), "Mic delay", 140, 0, i64::MAX)?;
    let av_delay = parse_integer(audio.get("avDelay"), "AV delay", 0, i64::MIN, i64::MAX)?;
    let mic_boost = audio.get("micBoost").and_then(Value::as_str).unwrap_or("Off");
    let threshold = audio.get("threshold").and_then(Value::as_str).unwrap_or("10%");
    let output_buffer = audio.get("audioOutputBufferSize").and_then(Value::as_str).unwrap_or("Auto");
    if !["Off", "+6dB", "+12dB", "+18dB"].contains(&mic_boost)
        || !["5%", "10%", "15%", "20%", "25%", "30%", "40%", "60%"].contains(&threshold)
        || !["Auto", "256", "512", "1024", "2048", "4096", "8192", "16384", "32768", "65536"].contains(&output_buffer)
    {
        return Err("Microphone settings are invalid.".to_string());
    }
    let mut updated = set_ini_value(text, "Game", "MicDelay", &mic_delay.to_string());
    updated = set_ini_value(&updated, "Game", "AVDelay", &av_delay.to_string());
    updated = set_ini_value(&updated, "Record", "MicBoost", mic_boost);
    updated = set_ini_value(&updated, "Record", "Threshold", threshold);
    updated = set_ini_value(&updated, "Sound", "AudioOutputBufferSize", output_buffer);

    if let Some(volumes) = audio.get("volumes").and_then(Value::as_object) {
        for (field, key) in [
            ("audioVolume", "AudioVolume"),
            ("vocalsVolume", "VocalsVolume"),
            ("sfxVolume", "SfxVolume"),
            ("backgroundMusicVolume", "BackgroundMusicVolume"),
        ] {
            if let Some(value) = volumes.get(field) {
                let volume = parse_integer(Some(value), key, 100, 0, 100)?;
                updated = set_ini_value(&updated, "Sound", key, &volume.to_string());
            }
        }
    }

    let devices = input_device_configs(&sections);
    let reserved_device_indices = input_device_indices_in_use(&sections);
    let mut configured: HashMap<u32, InputDevice> = devices
        .iter()
        .cloned()
        .map(|device| (device.index, device))
        .collect();
    let mut assignments: HashMap<(u32, u32), u32> = devices
        .iter()
        .flat_map(|device| device.channels.iter().map(move |channel| ((device.index, channel.index), channel.player)))
        .collect();
    let mut seen_devices = HashSet::new();
    if let Some(device_values) = audio.get("devices").and_then(Value::as_array) {
        for device_value in device_values {
            let index = parse_integer(device_value.get("index"), "Input device index", 0, 1, u32::MAX as i64)? as u32;
            if !seen_devices.insert(index) {
                return Err("Input device is listed more than once.".to_string());
            }
            let device = if let Some(device) = configured.get(&index) {
                device.clone()
            } else {
                if device_value.get("pending").and_then(Value::as_bool) != Some(true) {
                    return Err("Input device is not present in the config.".to_string());
                }
                if reserved_device_indices.contains(&index) {
                    return Err("Input device index is reserved by existing Record settings.".to_string());
                }
                let name = device_value
                    .get("name")
                    .and_then(Value::as_str)
                    .map(str::trim)
                    .filter(|name| {
                        !name.is_empty() && !name.contains('\r') && !name.contains('\n')
                    })
                    .ok_or_else(|| "Input device name is invalid.".to_string())?;
                if configured
                    .values()
                    .any(|device| device.name.eq_ignore_ascii_case(name))
                {
                    return Err("Input device is already present in the config.".to_string());
                }
                let channel_values = device_value
                    .get("channels")
                    .and_then(Value::as_array)
                    .ok_or_else(|| "Input device channels must be a list.".to_string())?;
                let mut channels = Vec::with_capacity(channel_values.len());
                let mut new_channel_indices = HashSet::new();
                for channel in channel_values {
                    let channel_index = parse_integer(
                        channel.get("index"),
                        "Input channel index",
                        0,
                        1,
                        u32::MAX as i64,
                    )? as u32;
                    let player = parse_integer(channel.get("player"), "Assigned player", 0, 0, 12)? as u32;
                    if !new_channel_indices.insert(channel_index) {
                        return Err("Input channel is listed more than once.".to_string());
                    }
                    channels.push(InputChannel {
                        index: channel_index,
                        player,
                    });
                }
                if channels.is_empty() {
                    return Err("At least one input channel must be configured.".to_string());
                }
                let device = InputDevice {
                    index,
                    name: name.to_string(),
                    latency: Some(-1),
                    latency_present: true,
                    channels,
                };
                updated = set_ini_value(
                    &updated,
                    "Record",
                    &format!("DeviceName[{index}]"),
                    &device.name,
                );
                updated = set_ini_value(
                    &updated,
                    "Record",
                    &format!("Latency[{index}]"),
                    "-1",
                );
                configured.insert(index, device.clone());
                device
            };
            if let Some(latency_value) = device_value.get("latency").filter(|value| !value.is_null()) {
                if device.latency_present {
                    let latency = parse_integer(Some(latency_value), "Input device latency", -1, -1, i64::MAX)?;
                    updated = set_ini_value(&updated, "Record", &format!("Latency[{index}]"), &latency.to_string());
                }
            }
            if let Some(channels) = device_value.get("channels").and_then(Value::as_array) {
                let configured_channels: HashSet<u32> = device.channels.iter().map(|channel| channel.index).collect();
                let mut seen_channels = HashSet::new();
                for channel in channels {
                    let channel_index = parse_integer(channel.get("index"), "Input channel index", 0, 1, u32::MAX as i64)? as u32;
                    let player = parse_integer(channel.get("player"), "Assigned player", 0, 0, 12)? as u32;
                    if !configured_channels.contains(&channel_index) || !seen_channels.insert(channel_index) {
                        return Err("Input channel is not present in the config.".to_string());
                    }
                    assignments.insert((index, channel_index), player);
                    updated = set_ini_value(
                        &updated,
                        "Record",
                        &format!("Channel{channel_index}[{index}]"),
                        &player.to_string(),
                    );
                }
            }
        }
    } else if audio.get("devices").is_some() {
        return Err("Input devices must be a list.".to_string());
    }

    let mut assigned_players = HashSet::new();
    for player in assignments.values().copied().filter(|player| *player > 0) {
        if !assigned_players.insert(player) {
            return Err(format!("Spieler {player} ist mehr als einem Mikrofonkanal zugewiesen."));
        }
    }
    Ok(updated)
}

fn validate_new_audio_devices(config_text: &str, audio: Option<&Value>) -> Result<(), String> {
    let Some(device_values) = audio
        .and_then(|audio| audio.get("devices"))
        .and_then(Value::as_array)
    else {
        return Ok(());
    };
    let sections = parse_ini(config_text);
    let existing_indices: HashSet<u32> = input_device_configs(&sections)
        .into_iter()
        .map(|device| device.index)
        .collect();
    let reserved_indices = input_device_indices_in_use(&sections);

    for device in device_values {
        let index = parse_integer(device.get("index"), "Input device index", 0, 1, u32::MAX as i64)? as u32;
        if existing_indices.contains(&index) {
            continue;
        }
        if reserved_indices.contains(&index) {
            return Err("Input device index is reserved by existing Record settings.".to_string());
        }
        if device.get("pending").and_then(Value::as_bool) != Some(true) {
            return Err("Input device is not present in the config.".to_string());
        }
        let name = device
            .get("name")
            .and_then(Value::as_str)
            .ok_or_else(|| "Input device name is invalid.".to_string())?;
        let channels = device
            .get("channels")
            .and_then(Value::as_array)
            .ok_or_else(|| "Input device channels must be a list.".to_string())?
            .iter()
            .map(|channel| {
                parse_integer(
                    channel.get("index"),
                    "Input channel index",
                    0,
                    1,
                    u32::MAX as i64,
                )
                .map(|channel| channel as u32)
            })
            .collect::<Result<Vec<_>, _>>()?;
        audio::validate_new_input_device(name, &channels)?;
    }
    Ok(())
}

fn read_config_state(saved: &Map<String, Value>) -> Result<(PathBuf, String, HashMap<String, HashMap<String, String>>), String> {
    let config_file = path_from_saved(saved, "configFile", default_config_path());
    let text = read_config(&config_file)?;
    let sections = parse_ini(&text);
    Ok((config_file, text, sections))
}

fn state_value(app: &AppHandle, runtime: &RuntimeState) -> Result<Value, String> {
    let saved = load_saved_state()?;
    let (config_file, _, sections) = read_config_state(&saved)?;
    let song_directory = saved
        .get("songDirectory")
        .and_then(Value::as_str)
        .filter(|value| !value.trim().is_empty())
        .map(str::to_string)
        .or_else(|| configured_song_directory(&sections))
        .unwrap_or_else(|| home_dir().join("Music").join("UltraStar Deluxe").to_string_lossy().to_string());
    let song_directory = resolve_user_path(&song_directory);
    if song_directory.is_dir() {
        app.asset_protocol_scope()
            .allow_directory(&song_directory, true)
            .map_err(|error| format!("Could not allow song media access: {error}"))?;
    }
    let audio = read_audio_settings(&sections);
    let players = ini_value(&sections, "game", "players").unwrap_or_else(|| "1".to_string());
    let difficulty = ini_value(&sections, "game", "difficulty").unwrap_or_else(|| "Medium".to_string());
    let fullscreen = ini_value(&sections, "graphics", "fullscreen").unwrap_or_else(|| "Borderless".to_string());
    let auto_exit = saved
        .get("autoExitAfterGame")
        .and_then(Value::as_str)
        .is_some_and(|value| value.eq_ignore_ascii_case("true"));
    let preview_volume = match saved.get("previewVolume").and_then(Value::as_str) {
        Some(value) => {
            let volume = value.parse::<f64>().map_err(|_| "Stored preview volume is invalid.".to_string())?;
            if !volume.is_finite() || !(0.0..=1.0).contains(&volume) {
                return Err("Stored preview volume is outside the supported range.".to_string());
            }
            volume
        }
        None => 0.65,
    };
    let preview_muted = match saved.get("previewMuted").and_then(Value::as_str) {
        Some(value) if value.eq_ignore_ascii_case("true") => true,
        Some(value) if value.eq_ignore_ascii_case("false") => false,
        Some(_) => return Err("Stored preview mute setting is invalid.".to_string()),
        None => false,
    };
    let process_status = runtime
        .process_status
        .lock()
        .map_err(|_| "Game process state is unavailable.".to_string())?
        .clone();
    Ok(json!({
        "settings": {
            "songDirectory": song_directory.to_string_lossy(),
            "songDirectoryAvailable": song_directory.is_dir(),
            "songDirectories": configured_song_directories(&sections),
            "configFile": config_file.to_string_lossy(),
            "executablePath": saved.get("executablePath").and_then(Value::as_str).map(str::to_string).unwrap_or_else(|| default_executable_path().to_string_lossy().to_string()),
            "players": if ["1", "2", "3", "4", "6"].contains(&players.as_str()) { players } else { "1".to_string() },
            "difficulty": if ["Easy", "Medium", "Hard"].contains(&difficulty.as_str()) { difficulty } else { "Medium".to_string() },
            "fullscreen": if ["Off", "On", "Borderless"].contains(&fullscreen.as_str()) { fullscreen } else { "Borderless".to_string() },
            "audio": audio,
            "preview": {
                "volume": preview_volume,
                "muted": preview_muted
            },
            "autoExitAfterGame": auto_exit
        },
        "gameProcess": process_status
    }))
}

#[tauri::command]
fn get_state(app: AppHandle, runtime: State<'_, RuntimeState>) -> Result<Value, String> {
    state_value(&app, &runtime)
}

#[tauri::command]
fn save_settings(app: AppHandle, runtime: State<'_, RuntimeState>, payload: Value) -> Result<Value, String> {
    let settings = payload.as_object().ok_or_else(|| "Settings payload must be an object.".to_string())?;
    let song_directory = settings
        .get("songDirectory")
        .and_then(Value::as_str)
        .filter(|value| !value.trim().is_empty())
        .map(resolve_user_path)
        .ok_or_else(|| "Song directory is required.".to_string())?;
    if !song_directory.is_dir() {
        return Err("Song directory does not exist or is not a directory.".to_string());
    }
    let config_file = settings
        .get("configFile")
        .and_then(Value::as_str)
        .filter(|value| !value.trim().is_empty())
        .map(resolve_user_path)
        .ok_or_else(|| "Config file is required.".to_string())?;
    if config_file.exists() && !config_file.is_file() {
        return Err("Config path is not a file.".to_string());
    }
    let executable = settings
        .get("executablePath")
        .and_then(Value::as_str)
        .unwrap_or("")
        .trim()
        .to_string();
    let players = settings.get("players").and_then(Value::as_str).unwrap_or("1");
    let difficulty = settings.get("difficulty").and_then(Value::as_str).unwrap_or("Medium");
    let fullscreen = settings.get("fullscreen").and_then(Value::as_str).unwrap_or("Borderless");
    if !["1", "2", "3", "4", "6"].contains(&players)
        || !["Easy", "Medium", "Hard"].contains(&difficulty)
        || !["Off", "On", "Borderless"].contains(&fullscreen)
    {
        return Err("One or more game settings are invalid.".to_string());
    }
    let auto_exit = match settings.get("autoExitAfterGame") {
        Some(value) => value.as_bool().ok_or_else(|| "Auto-exit setting must be true or false.".to_string())?,
        None => false,
    };
    let preview = settings.get("preview").and_then(Value::as_object);
    let preview_volume = match preview.and_then(|values| values.get("volume")) {
        Some(value) => {
            let volume = value.as_f64().ok_or_else(|| "Preview volume must be a number from 0 to 1.".to_string())?;
            if !volume.is_finite() || !(0.0..=1.0).contains(&volume) {
                return Err("Preview volume is outside the supported range.".to_string());
            }
            volume
        }
        None => 0.65,
    };
    let preview_muted = match preview.and_then(|values| values.get("muted")) {
        Some(value) => value.as_bool().ok_or_else(|| "Preview mute setting must be true or false.".to_string())?,
        None => false,
    };

    let mut config_text = read_config(&config_file)?;
    validate_new_audio_devices(&config_text, settings.get("audio"))?;
    config_text = add_song_directory(&config_text, &song_directory);
    config_text = set_ini_value(&config_text, "Game", "Players", players);
    config_text = set_ini_value(&config_text, "Game", "Difficulty", difficulty);
    config_text = set_ini_value(&config_text, "Graphics", "FullScreen", fullscreen);
    config_text = apply_audio_settings(&config_text, settings.get("audio"))?;
    if let Some(parent) = config_file.parent() {
        fs::create_dir_all(parent).map_err(|error| format!("Could not create config directory: {error}"))?;
    }
    fs::write(&config_file, config_text).map_err(|error| format!("Could not save config file: {error}"))?;

    let mut saved = load_saved_state()?;
    saved.insert("songDirectory".to_string(), json!(song_directory.to_string_lossy()));
    saved.insert("configFile".to_string(), json!(config_file.to_string_lossy()));
    saved.insert("executablePath".to_string(), json!(if executable.is_empty() { String::new() } else { resolve_user_path(&executable).to_string_lossy().to_string() }));
    saved.insert("previewVolume".to_string(), json!(preview_volume.to_string()));
    saved.insert("previewMuted".to_string(), json!(preview_muted.to_string()));
    saved.insert("autoExitAfterGame".to_string(), json!(auto_exit.to_string()));
    write_saved_state(&saved)?;
    app.asset_protocol_scope()
        .allow_directory(&song_directory, true)
        .map_err(|error| format!("Could not allow song media access: {error}"))?;
    state_value(&app, &runtime)
}

fn parse_song_tags(text: &str) -> HashMap<String, String> {
    let mut tags = HashMap::new();
    for line in text.trim_start_matches('\u{feff}').lines() {
        if !line.starts_with('#') {
            break;
        }
        if let Some((key, value)) = line[1..].split_once(':') {
            tags.insert(key.trim().to_ascii_uppercase(), value.trim().to_string());
        }
    }
    tags
}

fn time_from_beat(tags: &HashMap<String, String>, beat: i64) -> Option<f64> {
    let bpm = tags.get("BPM")?.parse::<f64>().ok()?;
    let gap = tags.get("GAP").and_then(|value| value.parse::<f64>().ok()).unwrap_or(0.0);
    if !bpm.is_finite() || bpm <= 0.0 || !gap.is_finite() {
        return None;
    }
    Some((gap / 1000.0 + beat as f64 * 60.0 / bpm).max(0.0))
}

fn preview_start_seconds(tags: &HashMap<String, String>, contents: &str) -> Option<f64> {
    if let Some(start) = tags.get("PREVIEWSTART").and_then(|value| value.parse::<f64>().ok()) {
        if start.is_finite() && start > 0.0 {
            return Some(start);
        }
    }
    if let Some(beat) = tags.get("MEDLEYSTARTBEAT").and_then(|value| value.parse::<i64>().ok()) {
        if let Some(start) = time_from_beat(tags, beat) {
            return Some(start);
        }
    }
    if tags.get("RELATIVE").is_some_and(|value| value.eq_ignore_ascii_case("yes"))
        || tags.get("CALCMEDLEY").is_some_and(|value| value.eq_ignore_ascii_case("off"))
    {
        return None;
    }
    if contents.lines()
        .find(|line| line.chars().next().is_some_and(|character| ":F*RGP".contains(character)))
        .is_some_and(|line| line.starts_with('P'))
    {
        return None;
    }

    let mut lines: Vec<(String, Option<i64>)> = Vec::new();
    let mut sentence = String::new();
    let mut first_beat = None;
    let mut has_notes = false;
    for line in contents.lines() {
        if line.starts_with('-') {
            if has_notes {
                lines.push((sentence.clone(), first_beat));
            }
            sentence.clear();
            first_beat = None;
            has_notes = false;
            continue;
        }
        let Some(note_type) = line.chars().next() else {
            continue;
        };
        if ![':', 'F', '*', 'R', 'G'].contains(&note_type) {
            continue;
        }
        let fields: Vec<&str> = line.split_whitespace().collect();
        if fields.len() < 4 {
            continue;
        }
        let Ok(beat) = fields[1].parse::<i64>() else {
            continue;
        };
        first_beat.get_or_insert(beat);
        has_notes = true;
        if note_type != 'F' && fields.len() > 4 {
            if !sentence.is_empty() {
                sentence.push(' ');
            }
            sentence.push_str(&fields[4..].join(" "));
        }
    }
    if has_notes {
        lines.push((sentence, first_beat));
    }

    let mut best_start = None;
    let mut best_length = 0;
    for start in 0..lines.len().saturating_sub(1) {
        for repeated_at in start + 1..lines.len() {
            if lines[start].0 != lines[repeated_at].0 {
                continue;
            }
            let max_length = (lines.len() - 1 - repeated_at).min(repeated_at - start - 1);
            let mut length = 1;
            while length <= max_length
                && lines[start + length].0 == lines[repeated_at + length].0
            {
                length += 1;
            }
            if length > best_length {
                best_start = Some(start);
                best_length = length;
            }
        }
    }
    if best_length <= 3 {
        return None;
    }
    time_from_beat(tags, lines[best_start?].1?)
}

fn resolve_media_in_root(root: &Path, candidate: PathBuf, extensions: &[&str]) -> Option<String> {
    let resolved = candidate.canonicalize().ok()?;
    if !resolved.starts_with(root) || !resolved.is_file() {
        return None;
    }
    let extension = resolved.extension()?.to_string_lossy().to_ascii_lowercase();
    if !extensions.iter().any(|allowed| *allowed == extension.as_str()) {
        return None;
    }
    relative_path(root, &resolved)
}

fn media_file_in(base_dir: Option<&Path>, root: &Path, requested: &str, extensions: &[&str]) -> Option<String> {
    if requested.is_empty() {
        return None;
    }
    let input = PathBuf::from(requested);
    if input.is_absolute() {
        return resolve_media_in_root(root, input, extensions);
    }
    if let Some(dir) = base_dir {
        if let Some(found) = resolve_media_in_root(root, dir.join(&input), extensions) {
            return Some(found);
        }
    }
    resolve_media_in_root(root, root.join(input), extensions)
}

fn media_file(root: &Path, requested: &str, extensions: &[&str]) -> Option<String> {
    media_file_in(None, root, requested, extensions)
}

fn relative_path(root: &Path, path: &Path) -> Option<String> {
    let relative = path.strip_prefix(root).ok()?;
    let components: Vec<String> = relative
        .components()
        .map(|part| part.as_os_str().to_string_lossy().to_string())
        .collect();
    Some(components.join("/"))
}

fn find_cover(root: &Path, song_file: &Path, cover: &str) -> Option<String> {
    if let Some(found) = media_file_in(song_file.parent(), root, cover, IMAGE_EXTENSIONS) {
        return Some(found);
    }
    let parent = song_file.parent()?;
    let stem = song_file.file_stem()?.to_string_lossy();
    for base in ["cover".to_string(), stem.to_string()] {
        for extension in IMAGE_EXTENSIONS {
            let candidate = parent.join(format!("{base}.{extension}"));
            let candidate_path = candidate.to_string_lossy();
            if let Some(found) = media_file(root, candidate_path.as_ref(), IMAGE_EXTENSIONS) {
                return Some(found);
            }
        }
    }
    None
}

fn collect_song_files(root: &Path) -> Result<Vec<PathBuf>, String> {
    let mut pending = vec![root.to_path_buf()];
    let mut files = Vec::new();
    while let Some(directory) = pending.pop() {
        let entries = fs::read_dir(&directory)
            .map_err(|error| format!("Could not read {}: {error}", directory.display()))?;
        let mut entries: Vec<_> = entries.filter_map(Result::ok).collect();
        entries.sort_by_key(|entry| entry.file_name().to_string_lossy().to_ascii_lowercase());
        for entry in entries {
            let file_type = entry.file_type().map_err(|error| format!("Could not inspect file: {error}"))?;
            if file_type.is_symlink() {
                continue;
            }
            if file_type.is_dir() {
                pending.push(entry.path());
            } else if file_type.is_file()
                && entry.path().extension().is_some_and(|extension| extension.to_string_lossy().eq_ignore_ascii_case("txt"))
            {
                files.push(entry.path());
                if files.len() > MAX_SONGS {
                    return Err(format!("Song library exceeds the {MAX_SONGS} file scan limit."));
                }
            }
        }
    }
    Ok(files)
}

fn scan_songs(root: &Path) -> Result<Value, String> {
    let root = root.canonicalize().map_err(|_| "Song directory is not available.".to_string())?;
    if !root.is_dir() {
        return Err("Song path is not a directory.".to_string());
    }
    let files = collect_song_files(&root)?;
    let mut songs = Vec::new();
    let mut warnings = Vec::new();
    for file in files {
        let metadata = fs::metadata(&file).map_err(|error| format!("Could not inspect song file: {error}"))?;
        if metadata.len() > MAX_SONG_TEXT_BYTES {
            if warnings.len() < 25 {
                warnings.push(format!("Skipped oversized song file: {}", file.display()));
            }
            continue;
        }
        let contents = String::from_utf8_lossy(
            &fs::read(&file).map_err(|error| format!("Could not read song file: {error}"))?,
        )
        .into_owned();
        let tags = parse_song_tags(&contents);
        let title = tags.get("TITLE").cloned().unwrap_or_else(|| {
            file.file_stem()
                .map(|stem| stem.to_string_lossy().to_string())
                .unwrap_or_default()
        });
        let artist = tags.get("ARTIST").cloned().unwrap_or_else(|| "Unknown artist".to_string());
        let audio_tag = tags.get("AUDIO").filter(|value| !value.is_empty()).or_else(|| tags.get("MP3")).cloned().unwrap_or_default();
        let relative = relative_path(&root, &file).ok_or_else(|| "Song file is outside the song directory.".to_string())?;
        songs.push(json!({
            "file": relative,
            "title": title,
            "artist": artist,
            "genre": tags.get("GENRE"),
            "year": tags.get("YEAR"),
            "bpm": tags.get("BPM"),
            "previewStart": preview_start_seconds(&tags, &contents),
            "cover": find_cover(&root, &file, tags.get("COVER").map(String::as_str).unwrap_or("")),
            "video": media_file_in(file.parent(), &root, tags.get("VIDEO").map(String::as_str).unwrap_or(""), VIDEO_EXTENSIONS),
            "audio": media_file_in(file.parent(), &root, &audio_tag, AUDIO_EXTENSIONS)
        }));
    }
    songs.sort_by(|left, right| {
        left["title"].as_str().unwrap_or("").to_lowercase()
            .cmp(&right["title"].as_str().unwrap_or("").to_lowercase())
            .then_with(|| left["artist"].as_str().unwrap_or("").to_lowercase().cmp(&right["artist"].as_str().unwrap_or("").to_lowercase()))
    });
    Ok(json!({
        "songDirectory": root.to_string_lossy().trim_start_matches("\\\\?\\"),
        "songs": songs,
        "warnings": warnings
    }))
}

#[tauri::command]
fn read_song_media(app: AppHandle, song_root: String, relative_path: String) -> Result<String, String> {
let root_path = resolve_user_path(&song_root)
    .canonicalize()
    .map_err(|_| "Song directory is not available.".to_string())?;
app.asset_protocol_scope()
    .allow_directory(&root_path, true)
    .map_err(|error| format!("Could not allow song media access: {error}"))?;
let rel = relative_path.trim_start_matches('/').trim_start_matches('\\');
let candidate = root_path.join(rel);
let resolved = candidate.canonicalize().map_err(|_| "Media file not found.".to_string())?;
if !resolved.starts_with(&root_path) || !resolved.is_file() {
    return Err("Media file is outside the song directory.".to_string());
}
let ext = resolved.extension().and_then(|e| e.to_str()).unwrap_or("").to_ascii_lowercase();
let mime = match ext.as_str() {
    "jpg" | "jpeg" => "image/jpeg",
    "png" => "image/png",
    "webp" => "image/webp",
    "mp3" => "audio/mpeg",
    "m4a" => "audio/mp4",
    "ogg" | "oga" => "audio/ogg",
    "opus" => "audio/opus",
    "wav" => "audio/wav",
    "mp4" => "video/mp4",
    "webm" => "video/webm",
    "mkv" => "video/x-matroska",
    _ => "application/octet-stream",
};
let bytes = fs::read(&resolved).map_err(|error| format!("Could not read media file: {error}"))?;
use base64::Engine as _;
let encoded = base64::engine::general_purpose::STANDARD.encode(bytes);
Ok(format!("data:{mime};base64,{encoded}"))
}

#[tauri::command]
fn scan_library(app: AppHandle, song_directory: String) -> Result<Value, String> {
    let directory = resolve_user_path(&song_directory)
        .canonicalize()
        .map_err(|_| "Song directory is not available.".to_string())?;
    app.asset_protocol_scope()
        .allow_directory(&directory, true)
        .map_err(|error| format!("Could not allow song media access: {error}"))?;
    scan_songs(&directory)
}

#[tauri::command]
fn list_input_devices(app: AppHandle, runtime: State<'_, RuntimeState>) -> Result<Value, String> {
    let state = state_value(&app, &runtime)?;
    let devices = state["settings"]["audio"]["devices"].as_array().cloned().unwrap_or_default();
    let config_file = state["settings"]["configFile"]
        .as_str()
        .ok_or_else(|| "Config file path is unavailable.".to_string())?;
    let config_text = read_config(&resolve_user_path(config_file))?;
    let sections = parse_ini(&config_text);
    let mut reserved_indices: Vec<u32> = input_device_indices_in_use(&sections)
        .into_iter()
        .collect();
    reserved_indices.sort_unstable();
    let mut result = audio::list_input_devices(&devices)?;
    if let Some(result) = result.as_object_mut() {
        result.insert("reservedDeviceIndices".to_string(), json!(reserved_indices));
    }
    Ok(result)
}

#[tauri::command]
fn start_microphone_test(
    app: AppHandle,
    runtime: State<'_, RuntimeState>,
    device_index: u32,
    channel_index: u32,
) -> Result<Value, String> {
    let state = state_value(&app, &runtime)?;
    let devices = state["settings"]["audio"]["devices"].as_array().cloned().unwrap_or_default();
    audio::start_microphone_test(app, &runtime.audio, &devices, device_index, channel_index)
}

#[tauri::command]
fn stop_microphone_test(
    runtime: State<'_, RuntimeState>,
    device_index: u32,
    channel_index: u32,
) -> Result<Value, String> {
    audio::stop_microphone_test(&runtime.audio, device_index, channel_index)
}

fn validated_song_file(root: &Path, relative_file: &str) -> Result<PathBuf, String> {
    let requested = PathBuf::from(relative_file);
    if requested.is_absolute() {
        return Err("Song file must be relative to the configured song directory.".to_string());
    }
    let root = root.canonicalize().map_err(|_| "Song directory is not available.".to_string())?;
    let file = root
        .join(requested)
        .canonicalize()
        .map_err(|_| "Selected song file is outside the song directory or no longer exists.".to_string())?;
    if !file.starts_with(&root) || !file.is_file()
        || !file.extension().is_some_and(|extension| extension.to_string_lossy().eq_ignore_ascii_case("txt"))
    {
        return Err("Selected song is not a .txt song file inside the song directory.".to_string());
    }
    Ok(file)
}

#[tauri::command]
fn launch_game(
    app: AppHandle,
    runtime: State<'_, RuntimeState>,
    song_file: Option<String>,
) -> Result<Value, String> {
    let state = state_value(&app, &runtime)?;
    let settings = &state["settings"];
    let executable = resolve_user_path(settings["executablePath"].as_str().unwrap_or(""));
    let config_file = resolve_user_path(settings["configFile"].as_str().unwrap_or(""));
    let song_directory = resolve_user_path(settings["songDirectory"].as_str().unwrap_or(""));
    if !executable.is_file() {
        return Err(format!("UltraStar Deluxe executable not found: {}", executable.display()));
    }
    if !config_file.is_file() {
        return Err("Save settings first so the selected config file exists.".to_string());
    }
    if !song_directory.is_dir() {
        return Err("Song directory does not exist or is not a directory.".to_string());
    }
    let song = song_file.map(|relative| validated_song_file(&song_directory, &relative)).transpose()?;
    let mut arguments = vec![
        "-configfile".to_string(),
        config_file.to_string_lossy().to_string(),
        "-songpath".to_string(),
        song_directory.to_string_lossy().to_string(),
    ];
    if let Some(song) = &song {
        arguments.push("-song".to_string());
        arguments.push(song.to_string_lossy().to_string());
    }

    {
        let mut launching = runtime.launching.lock().map_err(|_| "Game launch state is unavailable.".to_string())?;
        if *launching {
            return Err("UltraStar Deluxe is already running.".to_string());
        }
        *launching = true;
    }

    let mut child = match Command::new(&executable)
        .args(&arguments)
        .current_dir(executable.parent().unwrap_or_else(|| Path::new(".")))
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .spawn()
    {
        Ok(child) => child,
        Err(error) => {
            if let Ok(mut launching) = runtime.launching.lock() {
                *launching = false;
            }
            return Err(format!("Could not start UltraStar Deluxe: {error}"));
        }
    };
    let pid = child.id();
    let process_status = runtime.process_status.clone();
    let launching = runtime.launching.clone();
    let auto_exit = settings["autoExitAfterGame"].as_bool().unwrap_or(false);
    let app_handle = app.clone();
    
    let sync_app = app_handle.clone();
    let sync_launching = launching.clone();
    std::thread::spawn(move || {
        while sync_launching.lock().map(|g| *g).unwrap_or(false) {
            let _ = overlay::sync_overlay_to_pid(&sync_app, pid);
            std::thread::sleep(std::time::Duration::from_millis(250));
        }
    });

    if let Ok(mut status) = process_status.lock() {
        *status = Some(json!({
            "pid": pid,
            "status": "running",
            "startedAt": SystemTime::now().duration_since(UNIX_EPOCH).unwrap_or_default().as_secs_f64(),
            "exitCode": null
        }));
    }
    if let Some(window) = app.get_webview_window("main") {
        let _ = window.hide();
    }
    std::thread::spawn(move || {
        let exit_code = child.wait().ok().and_then(|status| status.code());
        if let Ok(mut status) = process_status.lock() {
            if let Some(current) = status.as_mut() {
                current["status"] = json!("exited");
                current["exitCode"] = json!(exit_code);
            }
        }
        if let Ok(mut is_launching) = launching.lock() {
            *is_launching = false;
        }
        if let Some(overlay) = app_handle.get_webview_window("overlay") {
            let _ = overlay.hide();
        }
        if auto_exit {
            app_handle.exit(0);
        } else if let Some(window) = app_handle.get_webview_window("main") {
            let _ = window.show();
            let _ = window.unminimize();
            let _ = window.set_focus();
        }
    });
    Ok(json!({"pid": pid, "arguments": arguments, "status": "running"}))
}

#[tauri::command]
fn focus_launcher_window(app: AppHandle) -> Result<(), String> {
    let window = app
        .get_webview_window("main")
        .ok_or_else(|| "Launcher window is unavailable.".to_string())?;
    window.show().map_err(|error| error.to_string())?;
    window.unminimize().map_err(|error| error.to_string())?;
    window.set_focus().map_err(|error| error.to_string())
}

fn main() {
    let app = tauri::Builder::default()
        .manage(RuntimeState::default())
        .invoke_handler(tauri::generate_handler![
      read_song_media,
            get_state,
            save_settings,
            scan_library,
            launch_game,
            list_input_devices,
            start_microphone_test,
            stop_microphone_test,
            focus_launcher_window,
            overlay::set_overlay_state,
            overlay::push_overlay_tick
        ])
        .build(tauri::generate_context!())
        .expect("error while building the USDX launcher");
    app.run(|app_handle, event| {
        if let tauri::RunEvent::Exit = event {
            if let Err(error) = app_handle.state::<RuntimeState>().audio.stop_all() {
                eprintln!("Could not stop microphone input before exit: {error}");
            }
        }
    });
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn adds_detected_device_channels_without_dropping_unknown_ini_keys() {
        let config = "[Record]\nCustomRecordSetting=keep\n";
        let audio = json!({
            "devices": [{
                "index": 1,
                "name": "USB Microphone",
                "pending": true,
                "latency": -1,
                "channels": [
                    {"index": 1, "player": 2},
                    {"index": 2, "player": 0}
                ]
            }]
        });

        let updated = apply_audio_settings(config, Some(&audio)).unwrap();
        let record = parse_ini(&updated);
        let record = record.get("record").unwrap();
        assert_eq!(
            record.get("devicename[1]").map(String::as_str),
            Some("USB Microphone")
        );
        assert_eq!(record.get("latency[1]").map(String::as_str), Some("-1"));
        assert_eq!(record.get("channel1[1]").map(String::as_str), Some("2"));
        assert_eq!(record.get("channel2[1]").map(String::as_str), Some("0"));
        assert_eq!(
            record.get("customrecordsetting").map(String::as_str),
            Some("keep")
        );
    }

    #[test]
    fn rejects_assigning_one_player_to_multiple_new_channels() {
        let audio = json!({
            "devices": [{
                "index": 1,
                "name": "USB Microphone",
                "pending": true,
                "latency": -1,
                "channels": [
                    {"index": 1, "player": 1},
                    {"index": 2, "player": 1}
                ]
            }]
        });

        assert!(apply_audio_settings("[Record]\n", Some(&audio)).is_err());
    }

    #[test]
    fn reserves_device_indices_used_by_existing_record_keys() {
        let sections = parse_ini("[Record]\nLatency[3]=50\nChannel1[5]=2\n");
        let used_indices = input_device_indices_in_use(&sections);

        assert!(used_indices.contains(&3));
        assert!(used_indices.contains(&5));
        assert!(!used_indices.contains(&1));
    }
}
