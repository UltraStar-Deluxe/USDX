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
