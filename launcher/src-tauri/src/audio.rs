use cpal::traits::{DeviceTrait, HostTrait, StreamTrait};
use cpal::{Device, SampleFormat, Stream, StreamConfig};
use serde_json::{json, Value};
use std::collections::HashMap;
use std::sync::{mpsc, Arc, Mutex};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};
use tauri::{AppHandle, Emitter};

const LEVEL_INTERVAL: Duration = Duration::from_millis(60);
const MAX_CONFIGURABLE_INPUT_CHANNELS: usize = 64;

#[derive(Default)]
pub struct AudioState {
    active_stream: Mutex<Option<ActiveStream>>,
}

impl AudioState {
    pub fn stop_all(&self) -> Result<(), String> {
        let active_stream = self
            .active_stream
            .lock()
            .map_err(|_| "Microphone stream state is unavailable.".to_string())?
            .take();
        if let Some(active_stream) = active_stream {
            active_stream.stop()?;
        }
        Ok(())
    }
}

struct ActiveStream {
    device_index: u32,
    channel_index: u32,
    stop: mpsc::Sender<()>,
    worker: JoinHandle<()>,
}

impl ActiveStream {
    fn stop(self) -> Result<(), String> {
        let _ = self.stop.send(());
        self.worker
            .join()
            .map_err(|_| "Microphone input worker stopped unexpectedly.".to_string())
    }
}

struct NamedInputDevice {
    device: Device,
    name: String,
}

fn enumerate_input_devices() -> Result<Vec<NamedInputDevice>, String> {
    let host = cpal::default_host();
    let devices = host
        .input_devices()
        .map_err(|error| format!("Could not enumerate microphone inputs: {error}"))?;
    let mut name_counts = HashMap::<String, usize>::new();
    let mut result = Vec::new();

    for device in devices {
        let name = device
            .name()
            .map_err(|error| format!("Could not read microphone device name: {error}"))?
            .trim()
            .to_string();
        let count = name_counts.entry(name.to_lowercase()).or_default();
        *count += 1;
        let unique_name = if *count == 1 {
            name
        } else {
            format!("{name} ({count})")
        };
        result.push(NamedInputDevice {
            device,
            name: unique_name,
        });
    }

    Ok(result)
}

fn find_configured_device<'a>(
    devices: &'a [NamedInputDevice],
    configured_name: &str,
) -> Option<&'a NamedInputDevice> {
    devices
        .iter()
        .find(|device| device.name.to_lowercase() == configured_name.trim().to_lowercase())
}

pub fn list_input_devices(configured_devices: &[Value]) -> Result<Value, String> {
    let input_devices = match enumerate_input_devices() {
        Ok(devices) => devices,
        Err(error) => {
            let devices: Vec<Value> = configured_devices
                .iter()
                .map(|configured| {
                    let mut configured = configured.clone();
                    if let Some(object) = configured.as_object_mut() {
                        object.insert("availability".to_string(), json!("missing"));
                    }
                    configured
                })
                .collect();
            return Ok(json!({
                "devices": devices,
                "availableDevices": [],
                "source": "cpal",
                "levelAvailable": false,
                "message": format!("CPAL konnte Eingabegeräte nicht erkennen: {error}")
            }));
        }
    };
    let available_devices: Vec<Value> = input_devices
        .iter()
        .enumerate()
        .map(|(index, input)| {
            let channels = input
                .device
                .default_input_config()
                .map(|config| config.channels())
                .unwrap_or(0);
            json!({
                "index": index + 1,
                "name": input.name,
                "channelCount": channels
            })
        })
        .collect();

    let mut connected_count = 0;
    let devices: Vec<Value> = configured_devices
        .iter()
        .map(|configured| {
            let mut configured = configured.clone();
            let configured_name = configured["name"].as_str().unwrap_or("");
            let matched = find_configured_device(&input_devices, configured_name);
            if let Some(object) = configured.as_object_mut() {
                object.insert(
                    "availability".to_string(),
                    json!(if matched.is_some() {
                        "connected"
                    } else {
                        "missing"
                    }),
                );
                if let Some(input) = matched {
                    connected_count += 1;
                    let channel_count = input
                        .device
                        .default_input_config()
                        .map(|config| config.channels())
                        .unwrap_or(0);
                    object.insert("nativeName".to_string(), json!(input.name));
                    object.insert("inputChannels".to_string(), json!(channel_count));
                }
            }
            configured
        })
        .collect();

    let message = if available_devices.is_empty() {
        "CPAL konnte keine Eingabegeräte erkennen.".to_string()
    } else {
        format!(
            "CPAL: {} Eingabegeräte erkannt; {connected_count} gespeicherte Zuordnungen verbunden.",
            available_devices.len()
        )
    };

    Ok(json!({
        "devices": devices,
        "availableDevices": available_devices,
        "source": "cpal",
        "levelAvailable": true,
        "message": message
    }))
}

pub fn validate_new_input_device(name: &str, channel_indices: &[u32]) -> Result<(), String> {
    let name = name.trim();
    if name.is_empty() || name.contains('\r') || name.contains('\n') {
        return Err("Input device name is invalid.".to_string());
    }
    if channel_indices.is_empty() {
        return Err("At least one input channel must be configured.".to_string());
    }
    if channel_indices.len() > MAX_CONFIGURABLE_INPUT_CHANNELS {
        return Err(format!(
            "At most {MAX_CONFIGURABLE_INPUT_CHANNELS} input channels can be configured."
        ));
    }

    let input_devices = enumerate_input_devices()?;
    let input_device = find_configured_device(&input_devices, name)
        .ok_or_else(|| format!("Input device is not currently connected: {name}"))?;
    let channel_count = input_device
        .device
        .default_input_config()
        .map_err(|error| format!("Could not read microphone input format: {error}"))?
        .channels();
    if channel_indices
        .iter()
        .any(|channel| *channel == 0 || *channel > u32::from(channel_count))
    {
        return Err(format!(
            "One or more channels are not available on input device {name}."
        ));
    }
    Ok(())
}

struct LevelAccumulator {
    sum_squared: f64,
    peak: f32,
    sample_count: u64,
    last_emit: Instant,
}

impl Default for LevelAccumulator {
    fn default() -> Self {
        Self {
            sum_squared: 0.0,
            peak: 0.0,
            sample_count: 0,
            last_emit: Instant::now(),
        }
    }
}

fn normalized(value: f32) -> f32 {
    if value.is_finite() {
        value.clamp(-1.0, 1.0)
    } else {
        0.0
    }
}

fn build_level_stream<T>(
    app: AppHandle,
    device: &Device,
    config: &StreamConfig,
    device_index: u32,
    channel_index: u32,
    convert: fn(T) -> f32,
) -> Result<Stream, String>
where
    T: cpal::SizedSample + Copy + Send + 'static,
{
    let channel_count = usize::from(config.channels);
    let channel_offset = usize::try_from(channel_index - 1)
        .map_err(|_| "Microphone channel index is invalid.".to_string())?;
    let accumulator = Arc::new(Mutex::new(LevelAccumulator::default()));
    let callback_accumulator = Arc::clone(&accumulator);
    let data_callback = move |data: &[T], _info: &cpal::InputCallbackInfo| {
        let mut block_sum_squared = 0.0_f64;
        let mut block_peak = 0.0_f32;
        let mut block_sample_count = 0_u64;
        for frame in data.chunks(channel_count) {
            if let Some(sample) = frame.get(channel_offset) {
                let value = normalized(convert(*sample));
                block_sum_squared += f64::from(value) * f64::from(value);
                block_peak = block_peak.max(value.abs());
                block_sample_count += 1;
            }
        }
        if block_sample_count == 0 {
            return;
        }

        let event_payload = {
            let Ok(mut current) = callback_accumulator.lock() else {
                return;
            };
            current.sum_squared += block_sum_squared;
            current.peak = current.peak.max(block_peak);
            current.sample_count += block_sample_count;
            if current.last_emit.elapsed() < LEVEL_INTERVAL {
                return;
            }

            let rms = (current.sum_squared / current.sample_count as f64)
                .sqrt()
                .clamp(0.0, 1.0) as f32;
            let peak = current.peak;
            current.sum_squared = 0.0;
            current.peak = 0.0;
            current.sample_count = 0;
            current.last_emit = Instant::now();
            json!({
                "deviceIndex": device_index,
                "channelIndex": channel_index,
                "rms": rms,
                "peak": peak
            })
        };

        if let Err(error) = app.emit("mic:level", event_payload) {
            eprintln!("Could not publish microphone level: {error}");
        }
    };
    let error_callback = |error| eprintln!("Microphone input stream error: {error}");
    device
        .build_input_stream(
            config,
            data_callback,
            error_callback,
            Some(Duration::from_secs(1)),
        )
        .map_err(|error| format!("Could not open microphone input stream: {error}"))
}

fn stream_for_device(
    app: AppHandle,
    device: &Device,
    device_index: u32,
    channel_index: u32,
) -> Result<Stream, String> {
    use SampleFormat::{F32, F64, I16, I32, U16};

    let supported_config = device
        .default_input_config()
        .map_err(|error| format!("Could not read microphone input format: {error}"))?;
    if channel_index == 0 || channel_index > u32::from(supported_config.channels()) {
        return Err(format!(
            "Microphone channel {channel_index} is not available on this device."
        ));
    }
    let config = supported_config.config();
    match supported_config.sample_format() {
        F32 => build_level_stream(
            app,
            device,
            &config,
            device_index,
            channel_index,
            |value: f32| value,
        ),
        F64 => build_level_stream(
            app,
            device,
            &config,
            device_index,
            channel_index,
            |value: f64| value as f32,
        ),
        I16 => build_level_stream(
            app,
            device,
            &config,
            device_index,
            channel_index,
            |value: i16| value as f32 / 32768.0,
        ),
        I32 => build_level_stream(
            app,
            device,
            &config,
            device_index,
            channel_index,
            |value: i32| value as f64 as f32 / 2_147_483_648.0,
        ),
        U16 => build_level_stream(
            app,
            device,
            &config,
            device_index,
            channel_index,
            |value: u16| (value as f32 - 32768.0) / 32768.0,
        ),
        format => Err(format!(
            "Microphone sample format {format:?} is not supported."
        )),
    }
}

fn start_stream_worker(
    app: AppHandle,
    configured_name: String,
    device_index: u32,
    channel_index: u32,
) -> Result<ActiveStream, String> {
    let (ready_sender, ready_receiver) = mpsc::sync_channel(1);
    let (stop_sender, stop_receiver) = mpsc::channel();
    let worker = thread::Builder::new()
        .name("usdx-microphone-test".to_string())
        .spawn(move || {
            let stream_result = (|| {
                let input_devices = enumerate_input_devices()?;
                let input_device = find_configured_device(&input_devices, &configured_name)
                    .ok_or_else(|| {
                        format!("Configured microphone is not connected: {configured_name}")
                    })?;
                let stream =
                    stream_for_device(app, &input_device.device, device_index, channel_index)?;
                stream
                    .play()
                    .map_err(|error| format!("Could not start microphone input stream: {error}"))?;
                Ok(stream)
            })();

            match stream_result {
                Ok(stream) => {
                    if ready_sender.send(Ok(())).is_ok() {
                        let _stream = stream;
                        let _ = stop_receiver.recv();
                    }
                }
                Err(error) => {
                    let _ = ready_sender.send(Err(error));
                }
            }
        })
        .map_err(|error| format!("Could not start microphone input worker: {error}"))?;

    match ready_receiver.recv() {
        Ok(Ok(())) => Ok(ActiveStream {
            device_index,
            channel_index,
            stop: stop_sender,
            worker,
        }),
        Ok(Err(error)) => {
            worker
                .join()
                .map_err(|_| "Microphone input worker stopped unexpectedly.".to_string())?;
            Err(error)
        }
        Err(_) => {
            worker
                .join()
                .map_err(|_| "Microphone input worker stopped unexpectedly.".to_string())?;
            Err("Microphone input worker stopped before starting.".to_string())
        }
    }
}

fn configured_channel_exists(devices: &[Value], device_index: u32, channel_index: u32) -> bool {
    devices.iter().any(|device| {
        device["index"].as_u64() == Some(u64::from(device_index))
            && device["channels"].as_array().is_some_and(|channels| {
                channels
                    .iter()
                    .any(|channel| channel["index"].as_u64() == Some(u64::from(channel_index)))
            })
    })
}

pub fn start_microphone_test(
    app: AppHandle,
    state: &AudioState,
    configured_devices: &[Value],
    device_index: u32,
    channel_index: u32,
) -> Result<Value, String> {
    if !configured_channel_exists(configured_devices, device_index, channel_index) {
        return Err("Input device channel is not present in the saved config.".to_string());
    }
    let mut active_stream = state
        .active_stream
        .lock()
        .map_err(|_| "Microphone stream state is unavailable.".to_string())?;
    if active_stream.as_ref().is_some_and(|stream| {
        stream.device_index == device_index && stream.channel_index == channel_index
    }) {
        return Ok(json!({
            "supported": true,
            "running": true,
            "message": "Mikrofontest läuft bereits."
        }));
    }
    if let Some(previous_stream) = active_stream.take() {
        previous_stream.stop()?;
    }

    let configured_name = configured_devices
        .iter()
        .find(|device| device["index"].as_u64() == Some(u64::from(device_index)))
        .and_then(|device| device["name"].as_str())
        .ok_or_else(|| "Configured microphone device was not found.".to_string())?;
    let stream = start_stream_worker(
        app,
        configured_name.to_string(),
        device_index,
        channel_index,
    )?;
    *active_stream = Some(ActiveStream {
        device_index: stream.device_index,
        channel_index: stream.channel_index,
        stop: stream.stop,
        worker: stream.worker,
    });

    Ok(json!({
        "supported": true,
        "running": true,
        "message": format!("Mikrofon {} · Kanal {} wird getestet.", configured_name, channel_index)
    }))
}

pub fn stop_microphone_test(
    state: &AudioState,
    device_index: u32,
    channel_index: u32,
) -> Result<Value, String> {
    let mut active_stream = state
        .active_stream
        .lock()
        .map_err(|_| "Microphone stream state is unavailable.".to_string())?;
    let matches = active_stream.as_ref().is_some_and(|stream| {
        stream.device_index == device_index && stream.channel_index == channel_index
    });
    let stream = if matches { active_stream.take() } else { None };
    drop(active_stream);
    if let Some(stream) = stream {
        stream.stop()?;
    }
    Ok(json!({
        "supported": true,
        "running": false,
        "message": if matches { "Mikrofontest gestoppt." } else { "Für diesen Kanal läuft kein Mikrofontest." }
    }))
}
