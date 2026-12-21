import { invoke } from "@tauri-apps/api/core";
import { listen } from "@tauri-apps/api/event";

export const startSingOverlay = async (totalSec: number) => {
  await invoke("set_overlay_state", { visible: true, clickThrough: true });
  await invoke("push_overlay_tick", { scores: [0, 0, 0, 0], elapsedSec: 0, totalSec, paused: false });
};

listen<{ paused: boolean }>("overlay:pause-state", async (ev) => {
  await invoke("set_overlay_state", { visible: true, clickThrough: !ev.payload.paused });
});