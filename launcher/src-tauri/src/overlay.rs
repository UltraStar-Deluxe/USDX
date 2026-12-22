use tauri::{AppHandle, Manager, PhysicalPosition, PhysicalSize, WebviewWindow};

#[cfg(windows)]
pub fn get_usdx_window_rect(pid: u32) -> Option<(i32, i32, u32, u32)> {
    use windows_sys::Win32::Foundation::{BOOL, HWND, LPARAM, RECT};
    use windows_sys::Win32::UI::WindowsAndMessaging::{
        EnumWindows, GetWindowRect, GetWindowThreadProcessId, IsWindowVisible,
    };

    struct SearchData {
        target_pid: u32,
        found_rect: Option<(i32, i32, u32, u32)>,
    }

    unsafe extern "system" fn enum_proc(hwnd: HWND, lparam: LPARAM) -> BOOL {
        let data = &mut *(lparam as *mut SearchData);
        let mut win_pid: u32 = 0;
        GetWindowThreadProcessId(hwnd, &mut win_pid);
        if win_pid == data.target_pid && IsWindowVisible(hwnd) != 0 {
            let mut rect = RECT { left: 0, top: 0, right: 0, bottom: 0 };
            if GetWindowRect(hwnd, &mut rect) != 0 {
                let w = (rect.right - rect.left).max(0) as u32;
                let h = (rect.bottom - rect.top).max(0) as u32;
                if w > 200 && h > 150 {
                    data.found_rect = Some((rect.left, rect.top, w, h));
                    return 0; // gefunden, Suche beenden
                }
            }
        }
        1
    }

    let mut data = SearchData {
        target_pid: pid,
        found_rect: None,
    };
    unsafe {
        EnumWindows(Some(enum_proc), &mut data as *mut _ as LPARAM);
    }
    data.found_rect
}

#[cfg(not(windows))]
pub fn get_usdx_window_rect(_pid: u32) -> Option<(i32, i32, u32, u32)> {
    None
}

pub fn sync_overlay_to_pid(app: &AppHandle, pid: u32) -> Result<bool, String> {
    let Some((x, y, w, h)) = get_usdx_window_rect(pid) else {
        return Ok(false);
    };
    let win: WebviewWindow = app
        .get_webview_window("overlay")
        .ok_or("Overlay nicht gefunden")?;
    win.set_position(PhysicalPosition::new(x, y))
        .map_err(|e| e.to_string())?;
    win.set_size(PhysicalSize::new(w, h))
        .map_err(|e| e.to_string())?;
    Ok(true)
}

#[tauri::command]
pub fn set_overlay_state(
    app: AppHandle,
    visible: bool,
    click_through: bool,
) -> Result<(), String> {
    let win: WebviewWindow = app
        .get_webview_window("overlay")
        .ok_or("Overlay nicht gefunden")?; //[span_5](start_span)[span_5](end_span)
    win.set_ignore_cursor_events(click_through)
        .map_err(|e| e.to_string())?; //[span_6](start_span)[span_6](end_span)
    if visible {
        win.show().map_err(|e| e.to_string())?; //[span_7](start_span)[span_7](end_span)
    } else {
        win.hide().map_err(|e| e.to_string())?; //[span_8](start_span)[span_8](end_span)
    }
    Ok(())
}

#[tauri::command]
pub fn push_overlay_tick(
    app: AppHandle,
    scores: [u32; 4],
    elapsed_sec: f64,
    total_sec: f64,
    paused: bool,
) -> Result<(), String> {
    let win = app
        .get_webview_window("overlay")
        .ok_or("Overlay nicht gefunden")?; //[span_9](start_span)[span_9](end_span)
    let script = format!(
        "window.usdxOverlay&&(window.usdxOverlay.setScores([{},{},{},{}]),window.usdxOverlay.setTime({},{}),window.usdxOverlay.setPaused({}));",
        scores[0], scores[1], scores[2], scores[3], elapsed_sec, total_sec, paused
    ); //[span_10](start_span)[span_10](end_span)
    win.eval(&script).map_err(|e| e.to_string()) //[span_11](start_span)[span_11](end_span)
}
