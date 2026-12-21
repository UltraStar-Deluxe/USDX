use tauri::{AppHandle, Manager, WebviewWindow};

#[tauri::command]
pub fn set_overlay_state(app: AppHandle, visible: bool, click_through: bool) -> Result<(), String> {
    let win: WebviewWindow = app.get_webview_window("overlay").ok_or("Overlay nicht gefunden")?;
    win.set_ignore_cursor_events(click_through).map_err(|e| e.to_string())?;
    if visible { win.show().map_err(|e| e.to_string())?; } else { win.hide().map_err(|e| e.to_string())?; }
    Ok(())
}

#[tauri::command]
pub fn push_overlay_tick(app: AppHandle, scores: [u32; 4], elapsed_sec: f64, total_sec: f64, paused: bool) -> Result<(), String> {
    let win = app.get_webview_window("overlay").ok_or("Overlay nicht gefunden")?;
    let script = format!(
        "window.usdxOverlay&&(window.usdxOverlay.setScores([{},{},{},{}]),window.usdxOverlay.setTime({},{}),window.usdxOverlay.setPaused({}));",
        scores[0], scores[1], scores[2], scores[3], elapsed_sec, total_sec, paused
    );
    win.eval(&script).map_err(|e| e.to_string())
}