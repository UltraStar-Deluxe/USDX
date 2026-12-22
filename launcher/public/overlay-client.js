(() => {
  const tauri = window.__TAURI__;
  const invoke = tauri?.core?.invoke?.bind(tauri.core);
  const listen = tauri?.event?.listen?.bind(tauri.event);
  let active = false;
  let actionHandler = null;
  let listenersReady = null;

  function ensureListeners() {
    if (!invoke || typeof listen !== "function") {
      return Promise.resolve(false);
    }
    if (!listenersReady) {
      listenersReady = (async () => {
        await listen("overlay:pause-state", async ({ payload }) => {
          if (!active) return;
          try {
            await invoke("set_overlay_state", {
              visible: true,
              clickThrough: !payload?.paused,
            });
          } catch (error) {
            console.error("Could not update USDX overlay pause state:", error);
          }
        });
        await listen("overlay:action", async ({ payload }) => {
          const action = payload?.action;
          if (action === "exit") {
            try {
              await stopUsdxOverlay();
            } catch (error) {
              console.error("Could not hide the USDX overlay:", error);
            }
          }
          if (actionHandler && ["restart", "exit"].includes(action)) {
            try {
              await actionHandler(action);
            } catch (error) {
              console.error(`Could not handle USDX overlay action "${action}":`, error);
            }
          }
        });
        return true;
      })().catch((error) => {
        listenersReady = null;
        throw error;
      });
    }
    return listenersReady;
  }

  async function startUsdxOverlay(totalSec = 0) {
    if (!invoke) return false;
    await ensureListeners();
    active = true;
    try {
      await invoke("set_overlay_state", { visible: true, clickThrough: true });
      await invoke("push_overlay_tick", {
        scores: [0, 0, 0, 0],
        elapsedSec: 0,
        totalSec: Number.isFinite(totalSec) && totalSec > 0 ? totalSec : 0,
        paused: false,
      });
      return true;
    } catch (error) {
      active = false;
      throw error;
    }
  }

  async function stopUsdxOverlay() {
    active = false;
    if (!invoke) return false;
    await invoke("set_overlay_state", { visible: false, clickThrough: true });
    return true;
  }

  window.usdxOverlayClient = {
    startUsdxOverlay,
    stopUsdxOverlay,
    onAction(handler) {
      actionHandler = handler;
    },
  };
})();
