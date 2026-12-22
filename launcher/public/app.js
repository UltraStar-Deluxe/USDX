const elements = {
  configFile: document.querySelector("#config-file"),
  configMessage: document.querySelector("#config-message"),
  difficulty: document.querySelector("#difficulty"),
  executablePath: document.querySelector("#executable-path"),
  fullscreen: document.querySelector("#fullscreen"),
  activeSong: document.querySelector("#active-song"),
  activeSongCopy: document.querySelector("#active-song-copy"),
  audioFields: document.querySelector("#audio-settings-fields"),
  autoExitAfterGame: document.querySelector("#auto-exit-after-game"),
  gridPreview: document.querySelector("#grid-preview"),
  gridPreviewCover: document.querySelector("#grid-preview-cover"),
  gridPreviewDetails: document.querySelector("#grid-preview-details"),
  gridPreviewMedia: document.querySelector("#grid-preview-media"),
  gameStatus: document.querySelector("#game-status"),
  libraryMessage: document.querySelector("#library-message"),
  layoutToggle: document.querySelector("#layout-toggle"),
  normalContent: document.querySelector("#normal-content"),
  next: document.querySelector("#next-button"),
  partyMessage: document.querySelector("#party-message"),
  partyPlayerSummary: document.querySelector("#party-player-summary"),
  players: document.querySelector("#players"),
  play: document.querySelector("#play-button"),
  previewAudio: document.querySelector("#preview-audio"),
  previewMute: document.querySelector("#preview-mute"),
  previewStatus: document.querySelector("#preview-status"),
  previewVideo: document.querySelector("#preview-video"),
  previewVolume: document.querySelector("#preview-volume"),
  previewVolumeValue: document.querySelector("#preview-volume-value"),
  previous: document.querySelector("#previous-button"),
  roulette: document.querySelector("#roulette"),
  rouletteYearCount: document.querySelector("#roulette-year-count"),
  rouletteYearIndicator: document.querySelector("#roulette-year-indicator"),
  rouletteYearLabel: document.querySelector("#roulette-year-label"),
  rouletteWrap: document.querySelector("#roulette-wrap"),
  save: document.querySelector("#save-button"),
  scan: document.querySelector("#scan-button"),
  search: document.querySelector("#search"),
  sortMode: document.querySelector("#sort-mode"),
  selectedArtist: document.querySelector("#selected-artist"),
  selectedMeta: document.querySelector("#selected-meta"),
  selectedTitle: document.querySelector("#selected-title"),
  settingsForm: document.querySelector("#settings-form"),
  songDirectory: document.querySelector("#song-directory"),
  songDirectorySelect: document.querySelector("#song-directory-select"),
  statsArtists: document.querySelector("#stats-artists"),
  statsGenres: document.querySelector("#stats-genres"),
  statsSongs: document.querySelector("#stats-songs"),
};

const views = [...document.querySelectorAll(".view")];
let allSongs = [];
let visibleSongs = [];
let songGroups = [];
let selectedIndex = 0;
let hasScanned = false;
let songDirectoryAvailable = false;
let currentView = "home";
let currentLayout = "roulette";
let currentSort = "title-asc";
let previewTimer = null;
let previewSyncTimer = null;
let previewGeneration = 0;
let activePreview = null;
let activePreviewAudioUnavailable = false;
let wheelNavigationTimer = null;
let accumulatedWheelDelta = 0;
let lastGameStatus = null;
let activeMicrophoneTest = null;
let microphoneLevelListenerPromise = null;

async function httpJson(url, options = {}) {
  const response = await fetch(url, {
    ...options,
    headers: {
      "Content-Type": "application/json",
      ...(options.headers || {}),
    },
  });
  const result = await response.json();
  if (!response.ok) {
    throw new Error(result.error || `Anfrage fehlgeschlagen (${response.status}).`);
  }
  return result;
}

function createBackendAdapter() {
  const tauri = window.__TAURI__;
  const invoke = typeof tauri?.core?.invoke === "function"
    ? tauri.core.invoke.bind(tauri.core)
    : null;
  const isNative = typeof invoke === "function";
  let mediaRoot = "";

  return {
    isNative,
    setMediaRoot(path) {
      mediaRoot = path || "";
    },
    getState() {
      return isNative ? invoke("get_state") : httpJson("/api/state");
    },
    saveSettings(payload) {
      return isNative
        ? invoke("save_settings", { payload })
        : httpJson("/api/settings", { method: "POST", body: JSON.stringify(payload) });
    },
    scanLibrary(songDirectory) {
      return isNative
        ? invoke("scan_library", { songDirectory })
        : httpJson("/api/scan", { method: "POST", body: JSON.stringify({ songDirectory }) });
    },
    launchGame(songFile) {
      return isNative
        ? invoke("launch_game", { songFile })
        : httpJson("/api/launch", { method: "POST", body: JSON.stringify({ songFile }) });
    },
    listInputDevices() {
      return isNative ? invoke("list_input_devices") : httpJson("/api/audio-devices");
    },
    startMicrophoneTest(deviceIndex, channelIndex) {
      const payload = { deviceIndex, channelIndex };
      return isNative
        ? invoke("start_microphone_test", payload)
        : httpJson("/api/microphone-test/start", { method: "POST", body: JSON.stringify(payload) });
    },
    stopMicrophoneTest(deviceIndex, channelIndex) {
      const payload = { deviceIndex, channelIndex };
      return isNative
        ? invoke("stop_microphone_test", payload)
        : httpJson("/api/microphone-test/stop", { method: "POST", body: JSON.stringify(payload) });
    },
    listenMicrophoneLevel(handler) {
      const listen = tauri?.event?.listen?.bind(tauri.event);
      return isNative && listen
        ? listen("mic:level", (event) => handler(event.payload))
        : Promise.resolve(() => {});
    },
    focusWindow() {
      return isNative
        ? invoke("focus_launcher_window")
        : httpJson("/api/window/focus", { method: "POST", body: "{}" });
    },
    mediaUrl(kind, relativePath) {
      const convertFileSrc = window.__TAURI__?.core?.convertFileSrc || tauri?.core?.convertFileSrc;
      if (isNative && mediaRoot && convertFileSrc) {
        const cleanRoot = String(mediaRoot).replace(/\\/g, "/").replace(/\/+$/, "");
        const cleanRel = String(relativePath).replace(/\\/g, "/").replace(/^\/+/, "");
        const isAbs = /^[a-zA-Z]:\//.test(cleanRel) || cleanRel.startsWith("//");
        const absolutePath = isAbs ? cleanRel : `${cleanRoot}/${cleanRel}`;
        return convertFileSrc(absolutePath);
      }
      return `/api/${kind}?path=${encodeURIComponent(relativePath)}`;
    },
  };
}

const backend = createBackendAdapter();
const overlayClient = window.usdxOverlayClient;
for (const element of document.querySelectorAll(".native-only")) {
  element.hidden = !backend.isNative;
}

overlayClient?.onAction(async (action) => {
  if (action === "restart") {
    elements.gameStatus.textContent = "Song-Neustart erfordert noch einen USDX-Hook.";
    elements.gameStatus.hidden = false;
    return;
  }
  if (action === "exit") {
    await backend.focusWindow();
    elements.gameStatus.textContent = "Overlay beendet; USDX läuft weiter.";
    elements.gameStatus.hidden = false;
  }
});

function showMessage(element, message, isError = false) {
  element.textContent = message;
  element.classList.toggle("error", isError);
}

function currentSong() {
  return visibleSongs[selectedIndex] || null;
}

function showView(name) {
  if (currentView === "settings" && name !== "settings") {
    void stopActiveMicrophoneTest();
  }
  currentView = name;
  if (name !== "normal") {
    stopPreview();
  }
  for (const view of views) {
    const active = view.id === `view-${name}`;
    view.hidden = !active;
    view.classList.toggle("is-active", active);
  }

  if (name === "normal") {
    if (!hasScanned && elements.songDirectory.value.trim()) {
      if (songDirectoryAvailable) {
        scanLibrary();
      } else {
        showMessage(elements.libraryMessage, "Wähle zuerst einen vorhandenen Songordner in den Einstellungen.");
      }
    } else {
      renderRoulette();
    }
  } else if (name === "stats") {
    updateStats();
  } else if (name === "party") {
    updatePartyPlayerSummary();
  }
}

function selectSettingsCategory(name) {
  const activeSection = [...document.querySelectorAll("[data-settings-section]")]
    .find((section) => !section.hidden);
  if (activeSection?.dataset.settingsSection === "audio" && name !== "audio") {
    void stopActiveMicrophoneTest();
  }
  for (const button of document.querySelectorAll("[data-settings-target]")) {
    button.classList.toggle("is-selected", button.dataset.settingsTarget === name);
  }
  for (const section of document.querySelectorAll("[data-settings-section]")) {
    section.hidden = section.dataset.settingsSection !== name;
  }
}

function selectLayout(name) {
  currentLayout = name;
  for (const button of elements.layoutToggle.querySelectorAll("[data-layout]")) {
    const selected = button.dataset.layout === name;
    button.classList.toggle("is-selected", selected);
    button.setAttribute("aria-pressed", String(selected));
  }
  renderRoulette();
}

function applySearch() {
  const previousFile = currentSong()?.file;
  const query = elements.search.value.trim().toLocaleLowerCase();
  const filteredSongs = allSongs.filter((song) => {
    const text = [song.title, song.artist, song.genre, song.year].filter(Boolean).join(" ").toLocaleLowerCase();
    return text.includes(query);
  });
  if (currentSort === "year") {
    const groupedSongs = new Map();
    for (const song of filteredSongs) {
      const parsedYear = Number.parseInt(song.year, 10);
      const year = Number.isInteger(parsedYear) && parsedYear > 0 ? String(parsedYear) : null;
      if (!groupedSongs.has(year)) {
        groupedSongs.set(year, []);
      }
      groupedSongs.get(year).push(song);
    }
    const years = [...groupedSongs.keys()].sort((left, right) => {
      if (left === null) {
        return 1;
      }
      if (right === null) {
        return -1;
      }
      return Number(right) - Number(left);
    });
    let startIndex = 0;
    songGroups = years.map((year) => {
      const songs = groupedSongs.get(year).sort((left, right) => compareSongs(left, right, currentSort));
      const group = {
        year,
        label: year || "Ohne Jahresangabe",
        songs,
        startIndex,
      };
      startIndex += songs.length;
      return group;
    });
    visibleSongs = songGroups.flatMap((group) => group.songs);
  } else {
    songGroups = [];
    visibleSongs = filteredSongs.sort((left, right) => compareSongs(left, right, currentSort));
  }
  const retainedIndex = visibleSongs.findIndex((song) => song.file === previousFile);
  selectedIndex = retainedIndex >= 0 ? retainedIndex : 0;
  renderRoulette();
}

function compareSongs(left, right, sort) {
  const compareText = (first, second) =>
    String(first || "").localeCompare(String(second || ""), undefined, { numeric: true, sensitivity: "base" });
  if (sort === "artist") {
    return compareText(left.artist, right.artist) || compareText(left.title, right.title);
  }
  if (sort === "year") {
    const leftYear = Number.parseInt(left.year, 10);
    const rightYear = Number.parseInt(right.year, 10);
    if (Number.isNaN(leftYear) !== Number.isNaN(rightYear)) {
      return Number.isNaN(leftYear) ? 1 : -1;
    }
    return (rightYear || 0) - (leftYear || 0) || compareText(left.title, right.title);
  }
  const titleOrder = compareText(left.title, right.title);
  return sort === "title-desc" ? -titleOrder : titleOrder;
}

const uncMediaCache = new Map();
function isUncOrSharePath(rootPath) {
  const norm = String(rootPath || "").replace(/\//g, "\\");
  return norm.startsWith("\\\\") || /^UNC\\/i.test(norm);
}
async function loadUncMediaDataUrl(rootPath, relativePath) {
  const invoke = window.__TAURI__?.core?.invoke || window.__TAURI_INTERNALS__?.invoke;
  if (!invoke || !rootPath || !relativePath) return "";
  const key = `${rootPath}::${relativePath}`;
  if (uncMediaCache.has(key)) return uncMediaCache.get(key);
  const dataUrl = await invoke("read_song_media", {
    songRoot: rootPath,
    relativePath,
  });
  uncMediaCache.set(key, dataUrl);
  return dataUrl;
}

async function resolveMediaSrc(kind, relativePath) {
  if (!relativePath) return "";
  const currentRoot = typeof mediaRoot === "string" ? mediaRoot : "";
  if (backend.isNative && isUncOrSharePath(currentRoot)) {
    try {
      return await loadUncMediaDataUrl(currentRoot, relativePath);
    } catch (err) {
      console.warn("UNC media load failed:", relativePath, err);
      return "";
    }
  }
  return backend.mediaUrl(kind, relativePath);
}

function coverUrl(song) {
  return song.cover ? backend.mediaUrl("cover", song.cover) : "";
}

function makeCover(song) {
  const contents = [];
  if (!song.cover) {
    const placeholder = document.createElement("span");
    placeholder.className = "cover-image cover-placeholder";
    contents.push(placeholder);
  } else {
    const image = document.createElement("img");
    image.className = "cover-image";
    image.alt = `Cover: ${song.title}`;
    image.loading = "lazy";
const initialCover = coverUrl(song);
if (initialCover) {
  image.src = initialCover;
}
if (song.cover && backend.isNative && isUncOrSharePath(typeof mediaRoot === "string" ? mediaRoot : "")) {
  resolveMediaSrc("cover", song.cover).then((src) => {
    if (src) {
      image.src = src;
    } else {
      image.classList.add("cover-placeholder");
    }
  });
}
    image.addEventListener("error", () => {
      image.classList.add("cover-placeholder");
      image.removeAttribute("src");
    }, { once: true });
    contents.push(image);
  }

  return contents;
}

function stopPreview() {
  window.clearTimeout(previewTimer);
  stopPreviewSync();
  previewTimer = null;
  previewGeneration += 1;
  activePreview = null;
  activePreviewAudioUnavailable = false;
  for (const media of [elements.previewVideo, elements.previewAudio]) {
    media.pause();
    media.removeAttribute("src");
    media.load();
    media.hidden = true;
  }
}

function stopPreviewSync() {
  window.clearInterval(previewSyncTimer);
  previewSyncTimer = null;
}

function setPreviewStatus(message) {
  elements.previewStatus.textContent = message;
  elements.previewStatus.hidden = !message;
}

function applyPreviewPreferences() {
  const volume = Number(elements.previewVolume.value);
  elements.previewAudio.muted = elements.previewMute.checked;
  elements.previewAudio.volume = volume;
  elements.previewVideo.muted = Boolean(activePreview?.audio && !activePreviewAudioUnavailable)
    || elements.previewMute.checked;
  elements.previewVideo.volume = volume;
}

function startPreview(song, generation) {
  if (generation !== previewGeneration) {
    return;
  }
  activePreview = song;
  activePreviewAudioUnavailable = !song.audio;
  setPreviewStatus("");
  const previewStart = Number(song.previewStart);
  const seekTo = Number.isFinite(previewStart) && previewStart > 0 ? previewStart : 0;
  const isCurrentPreview = () => generation === previewGeneration && activePreview === song;

  const seekAndPlay = (media, kind) => {
    if (!isCurrentPreview()) {
      return;
    }
    const duration = media.duration;
    const seekPosition = Number.isFinite(duration) && duration > 0
      ? Math.min(seekTo, Math.max(duration - 0.1, 0))
      : seekTo;
    try {
      media.currentTime = seekPosition;
    } catch {
      setPreviewStatus("Der Vorschauzeitpunkt konnte nicht angesprungen werden.");
    }
    media.loop = true;
    media.controls = false;
    if (kind === "video") {
      media.muted = Boolean(song.audio && !activePreviewAudioUnavailable) || elements.previewMute.checked;
      media.volume = Number(elements.previewVolume.value);
    }
    const playback = media.play();
    if (playback) {
      playback.catch(() => {
        if (!isCurrentPreview()) {
          return;
        }
        if (kind === "audio" && song.video) {
          stopPreviewSync();
          activePreviewAudioUnavailable = true;
          applyPreviewPreferences();
          setPreviewStatus("Der Audio-Stream wurde blockiert; Videoton wird verwendet, falls vorhanden.");
        } else if (kind === "video" && song.audio) {
          stopPreviewSync();
          elements.previewVideo.hidden = true;
          setPreviewStatus("Video nicht verfügbar – Audio läuft weiter.");
        } else {
          setPreviewStatus("Der Browser hat die automatische Wiedergabe blockiert.");
        }
      });
    }
  };

  const prepareMedia = (media, kind, relativePath) => {
    if (!relativePath) {
      return;
    }
    media.addEventListener("loadedmetadata", () => seekAndPlay(media, kind), { once: true });
    media.addEventListener("error", () => {
      if (!isCurrentPreview()) {
        return;
      }
      if (kind === "audio") {
        stopPreviewSync();
        activePreviewAudioUnavailable = true;
        applyPreviewPreferences();
        setPreviewStatus(song.video
          ? "Audio-Datei nicht verfügbar; Videoton wird verwendet, falls vorhanden."
          : "Die Audiodatei kann nicht wiedergegeben werden.");
      } else {
        stopPreviewSync();
        media.hidden = true;
        setPreviewStatus(song.audio
          ? "Video nicht verfügbar – Audio läuft weiter."
          : "Diese Videodatei kann nicht wiedergegeben werden.");
      }
    }, { once: true });
const currentRoot = typeof mediaRoot === "string" ? mediaRoot : "";
if (backend.isNative && isUncOrSharePath(currentRoot)) {
  resolveMediaSrc(kind, relativePath).then((src) => {
    if (!isCurrentPreview()) return;
    if (!src) {
      media.dispatchEvent(new Event("error"));
      return;
    }
    media.src = src;
    media.load();
    if (media.readyState >= HTMLMediaElement.HAVE_METADATA) {
      seekAndPlay(media, kind);
    }
  });
} else {
  media.src = backend.mediaUrl(kind, relativePath);
  media.load();
  if (media.readyState >= HTMLMediaElement.HAVE_METADATA) {
    seekAndPlay(media, kind);
  }
}




  };

  elements.previewVideo.hidden = true;
  elements.previewVideo.addEventListener("playing", () => {
    if (isCurrentPreview()) {
      elements.previewVideo.hidden = false;
      setPreviewStatus("");
    }
  }, { once: true });
  elements.previewAudio.addEventListener("playing", () => {
    if (isCurrentPreview()) {
      setPreviewStatus("");
    }
  }, { once: true });
  prepareMedia(elements.previewVideo, "video", song.video);
  prepareMedia(elements.previewAudio, "audio", song.audio);

  if (song.video && song.audio) {
    previewSyncTimer = window.setInterval(() => {
      if (!isCurrentPreview() || elements.previewVideo.paused || elements.previewAudio.paused) {
        return;
      }
      if (Math.abs(elements.previewVideo.currentTime - elements.previewAudio.currentTime) > 0.25) {
        elements.previewAudio.currentTime = elements.previewVideo.currentTime;
      }
    }, 500);
  }
}

function schedulePreview(song) {
  stopPreview();
  const generation = previewGeneration;
  if (!song || (!song.video && !song.audio)) {
    setPreviewStatus("");
    return;
  }
  setPreviewStatus("Vorschau wird geladen …");
  previewTimer = window.setTimeout(
    () => startPreview(song, generation),
    280,
  );
}

function makeSongCard(song, index, active, isGrid, offset = null) {
  const card = document.createElement("button");
  card.type = "button";
  card.className = `cover-card${active ? " is-active" : ""}`;
  if (!isGrid) {
    card.dataset.offset = String(offset);
  }
  card.setAttribute("aria-label", `${song.title} von ${song.artist}`);
  card.setAttribute("aria-pressed", String(active));
  card.append(...makeCover(song));
  if (active && currentView === "normal" && song.video && !isGrid) {
    card.append(elements.previewVideo);
  }
  card.addEventListener("click", () => {
    selectedIndex = index;
    renderRoulette();
  });
  return card;
}

function formatSongCount(count) {
  return `${count} ${count === 1 ? "Song" : "Songs"}`;
}

function selectedSongGroup() {
  return songGroups.find((group) =>
    selectedIndex >= group.startIndex && selectedIndex < group.startIndex + group.songs.length);
}

function renderRoulette() {
  elements.roulette.replaceChildren();
  const isGrid = currentLayout === "grid";
  elements.normalContent.classList.toggle("is-grid", isGrid);
  elements.gridPreview.hidden = !isGrid;
  elements.activeSong.hidden = isGrid;
  const infoContainer = isGrid ? elements.gridPreviewDetails : elements.activeSongCopy;
  for (const info of [
    elements.selectedTitle,
    elements.selectedArtist,
    elements.selectedMeta,
    elements.previewStatus,
  ]) {
    infoContainer.append(info);
  }
  elements.roulette.classList.toggle("is-grid", isGrid);
  elements.rouletteWrap.classList.toggle("is-grid", isGrid);
  elements.previous.hidden = isGrid;
  elements.next.hidden = isGrid;
  const song = currentSong();
  if (!song) {
    elements.rouletteYearIndicator.hidden = true;
    schedulePreview(null);
    elements.gridPreviewCover.replaceChildren(...makeCover({ title: "Kein Song", cover: null }));
    elements.selectedTitle.textContent = "Kein Song ausgewählt";
    elements.selectedArtist.textContent = allSongs.length
      ? "Keine Songs entsprechen deiner Suche."
      : "Scanne deinen Songordner oder passe ihn in den Einstellungen an.";
    elements.selectedMeta.textContent = "";
    elements.play.disabled = true;
    return;
  }

  const group = currentSort === "year" ? selectedSongGroup() : null;
  const isShortYearGroup = !isGrid && group && group.songs.length < 5;
  elements.roulette.classList.toggle("is-short-year-group", Boolean(isShortYearGroup));
  if (isShortYearGroup) {
    elements.roulette.style.setProperty("--year-song-count", String(group.songs.length));
    elements.roulette.style.setProperty("--year-song-width", `${group.songs.length * 190}px`);
  } else {
    elements.roulette.style.removeProperty("--year-song-count");
    elements.roulette.style.removeProperty("--year-song-width");
  }
  if (isGrid) {
    elements.rouletteYearIndicator.hidden = true;
    if (currentSort === "year") {
      for (const songGroup of songGroups) {
        const section = document.createElement("section");
        section.className = "year-group";
        section.setAttribute("aria-label", `${songGroup.label}, ${formatSongCount(songGroup.songs.length)}`);
        const heading = document.createElement("div");
        heading.className = "year-group-heading";
        const label = document.createElement("h2");
        label.textContent = songGroup.label;
        const count = document.createElement("span");
        count.className = "year-group-count";
        count.textContent = formatSongCount(songGroup.songs.length);
        heading.append(label, count);
        const cards = document.createElement("div");
        cards.className = "year-group-cards";
        songGroup.songs.forEach((item, groupIndex) => {
          const index = songGroup.startIndex + groupIndex;
          cards.append(makeSongCard(item, index, index === selectedIndex, true));
        });
        section.append(heading, cards);
        elements.roulette.append(section);
      }
    } else {
      const cards = document.createElement("div");
      cards.className = "flat-song-cards";
      visibleSongs.forEach((item, index) => {
        cards.append(makeSongCard(item, index, index === selectedIndex, true));
      });
      elements.roulette.append(cards);
    }
  } else if (group) {
    elements.rouletteYearIndicator.hidden = false;
    elements.rouletteYearLabel.textContent = group.label;
    elements.rouletteYearCount.textContent = formatSongCount(group.songs.length);
    const localIndex = selectedIndex - group.startIndex;
    const tileCount = Math.min(5, group.songs.length);
    const firstOffset = -Math.floor(tileCount / 2);
    for (let tileIndex = 0; tileIndex < tileCount; tileIndex += 1) {
      const offset = firstOffset + tileIndex;
      const groupIndex = (localIndex + offset + group.songs.length) % group.songs.length;
      const index = group.startIndex + groupIndex;
      elements.roulette.append(makeSongCard(group.songs[groupIndex], index, offset === 0, false, offset));
    }
  } else {
    elements.rouletteYearIndicator.hidden = true;
    for (const offset of [-2, -1, 0, 1, 2]) {
      const index = (selectedIndex + offset + visibleSongs.length) % visibleSongs.length;
      elements.roulette.append(makeSongCard(visibleSongs[index], index, offset === 0, false, offset));
    }
  }

  elements.gridPreviewCover.replaceChildren(...makeCover(song));
  if (isGrid && currentView === "normal" && song.video) {
    elements.gridPreviewMedia.append(elements.previewVideo);
  }
  elements.selectedTitle.textContent = song.title;
  elements.selectedArtist.textContent = song.artist;
  elements.selectedMeta.textContent = [song.genre, song.year, song.bpm ? `${song.bpm} BPM` : ""]
    .filter(Boolean)
    .join(" · ");
  elements.play.disabled = false;
  schedulePreview(currentView === "normal" ? song : null);
}

function renderSongDirectories(settings) {
  const selectedPath = settings.songDirectory || "";
  const directories = [...(settings.songDirectories || [])];
  if (!directories.some((directory) => directory.path === selectedPath)) {
    directories.unshift({
      key: "Aktuell",
      path: selectedPath,
      exists: Boolean(settings.songDirectoryAvailable),
    });
  }
  elements.songDirectorySelect.replaceChildren();
  for (const directory of directories) {
    const option = document.createElement("option");
    option.value = directory.path;
    option.textContent = `${directory.key} · ${directory.path}${directory.exists ? "" : " (nicht verfügbar)"}`;
    elements.songDirectorySelect.append(option);
  }
  elements.songDirectorySelect.value = selectedPath;
}

function readForm() {
  return {
    songDirectory: elements.songDirectory.value.trim(),
    executablePath: elements.executablePath.value.trim(),
    configFile: elements.configFile.value.trim(),
    players: elements.players.value,
    difficulty: elements.difficulty.value,
    fullscreen: elements.fullscreen.value,
    autoExitAfterGame: backend.isNative && elements.autoExitAfterGame.checked,
    audio: readAudioForm(),
    preview: {
      volume: Number(elements.previewVolume.value),
      muted: elements.previewMute.checked,
    },
  };
}

function addAudioField(parent, title, control, className = "") {
  const field = document.createElement("label");
  field.className = `field audio-field${className ? ` ${className}` : ""}`;
  const caption = document.createElement("span");
  caption.textContent = title;
  field.append(caption, control);
  parent.append(field);
  return field;
}

function makeAudioSelect(id, options, selected) {
  const select = document.createElement("select");
  select.id = id;
  for (const [value, label] of options) {
    const option = document.createElement("option");
    option.value = value;
    option.textContent = label;
    select.append(option);
  }
  select.value = String(selected);
  return select;
}

function addAudioNumberField(parent, id, label, value, step, minimum = null) {
  const input = document.createElement("input");
  input.id = id;
  input.type = "number";
  input.step = String(step);
  input.value = String(value);
  if (minimum !== null) {
    input.min = String(minimum);
  }
  return addAudioField(parent, label, input);
}

function renderAudioSettings(audio = {}) {
  elements.audioFields.replaceChildren();
  const controls = document.createElement("div");
  controls.className = "audio-control-grid";

  addAudioNumberField(controls, "audio-mic-delay", "Mikrofon-Delay (ms)", audio.micDelay ?? 140, 10, 0);
  addAudioNumberField(controls, "audio-av-delay", "Audio/Video-Offset (ms)", audio.avDelay ?? 0, 10);
  addAudioField(controls, "Mikrofonverstärkung", makeAudioSelect(
    "audio-mic-boost",
    [["Off", "Aus"], ["+6dB", "+6 dB"], ["+12dB", "+12 dB"], ["+18dB", "+18 dB"]],
    audio.micBoost ?? "Off",
  ));
  addAudioField(controls, "Mikrofonschwelle", makeAudioSelect(
    "audio-threshold",
    ["5%", "10%", "15%", "20%", "25%", "30%", "40%", "60%"].map((value) => [value, value]),
    audio.threshold ?? "10%",
  ));
  addAudioField(controls, "Audio-Ausgabepuffer", makeAudioSelect(
    "audio-output-buffer",
    ["Auto", "256", "512", "1024", "2048", "4096", "8192", "16384", "32768", "65536"]
      .map((value) => [value, value === "Auto" ? "Auto" : `${value} Samples`]),
    audio.audioOutputBufferSize ?? "Auto",
  ));

  const volumeLabels = {
    audioVolume: "Gesamtlautstärke",
    vocalsVolume: "Gesang",
    sfxVolume: "Effekte",
    backgroundMusicVolume: "Hintergrundmusik",
  };
  for (const [key, title] of Object.entries(volumeLabels)) {
    const volume = Number(audio.volumes?.[key] ?? 100);
    const field = document.createElement("label");
    field.className = "field audio-field audio-volume-field";
    const caption = document.createElement("span");
    caption.textContent = title;
    const range = document.createElement("input");
    range.type = "range";
    range.min = "0";
    range.max = "100";
    range.step = "1";
    range.value = String(Math.min(Math.max(volume, 0), 100));
    range.dataset.audioVolume = key;
    const output = document.createElement("output");
    output.textContent = `${range.value}%`;
    range.addEventListener("input", () => {
      output.textContent = `${range.value}%`;
    });
    field.append(caption, range, output);
    controls.append(field);
  }
  elements.audioFields.append(controls);

  const devicesHeading = document.createElement("h3");
  devicesHeading.className = "audio-subheading";
  devicesHeading.textContent = "Mikrofone zuordnen";
  elements.audioFields.append(devicesHeading);
  const deviceStatus = document.createElement("p");
  deviceStatus.className = "settings-hint";
  deviceStatus.textContent = audio.deviceStatus?.message
    || "Nur Zuordnungen aus der ausgewählten INI sind verfügbar.";
  elements.audioFields.append(deviceStatus);
  const detectedDevices = audio.deviceStatus?.availableDevices || [];
  if (detectedDevices.length) {
    const configuredNames = new Set((audio.devices || [])
      .map((device) => normalizeAudioDeviceName(device.nativeName || device.name)));
    const detectedList = document.createElement("div");
    detectedList.className = "audio-detected-device-list";
    const detectedHeading = document.createElement("h4");
    detectedHeading.textContent = "Erkannte Eingänge";
    detectedList.append(detectedHeading);
    for (const detected of detectedDevices) {
      const row = document.createElement("div");
      row.className = "audio-detected-device";
      const details = document.createElement("span");
      const channelCount = Number(detected.channelCount);
      const channelDescription = channelCount > 64
        ? "Mehr als 64 Kanäle (nicht unterstützt)"
        : channelCount
          ? `${channelCount} ${channelCount === 1 ? "Kanal" : "Kanäle"}`
          : "Kanalzahl unbekannt";
      details.textContent = `${detected.name} · ${channelDescription}`;
      const addButton = document.createElement("button");
      addButton.className = "button button-secondary audio-add-device";
      addButton.type = "button";
      const alreadyConfigured = configuredNames.has(normalizeAudioDeviceName(detected.name));
      addButton.disabled = alreadyConfigured
        || !Number.isInteger(channelCount)
        || channelCount < 1
        || channelCount > 64;
      addButton.textContent = alreadyConfigured ? "Bereits hinzugefügt" : "Hinzufügen";
      if (!addButton.disabled) {
        addButton.addEventListener("click", () => {
          addDetectedAudioDevice(detected, audio.deviceStatus);
        });
      }
      row.append(details, addButton);
      detectedList.append(row);
    }
    elements.audioFields.append(detectedList);
  }

  if (!audio.devices?.length) {
    const empty = document.createElement("p");
    empty.className = "settings-hint";
    empty.textContent = "In dieser Config sind keine Mikrofon-Geräte oder Kanalzuordnungen gespeichert.";
    elements.audioFields.append(empty);
    return;
  }

  for (const device of audio.devices) {
    const card = document.createElement("article");
    card.className = "audio-device";
    card.dataset.audioDevice = "";
    card.dataset.deviceIndex = String(device.index);
    card.dataset.deviceName = device.name || "";
    card.dataset.pendingDevice = String(Boolean(device.pending));
    const availability = device.availability || "unknown";
    const isMissing = availability === "missing";
    const isPending = Boolean(device.pending);
    const heading = document.createElement("h4");
    const name = document.createElement("span");
    name.className = "audio-device-name";
    name.textContent = device.name || `Eingangsgerät ${device.index}`;
    const availabilityBadge = document.createElement("span");
    availabilityBadge.className = `audio-availability is-${availability}`;
    availabilityBadge.textContent = availability === "connected"
      ? "Verbunden"
      : availability === "missing" ? "Nicht verbunden" : "Status unbekannt";
    heading.append(name, availabilityBadge);
    card.append(heading);

    if (device.latencyPresent) {
      const latency = document.createElement("input");
      latency.type = "number";
      latency.step = "1";
      latency.value = String(device.latency ?? -1);
      latency.dataset.deviceLatency = "";
      addAudioField(card, "Eingangslatenz (ms, -1 = automatisch)", latency);
    }

    for (const channel of device.channels || []) {
      const options = [["0", "Aus"]];
      for (let player = 1; player <= 12; player += 1) {
        options.push([String(player), `Spieler ${player}`]);
      }
      const select = makeAudioSelect(
        `audio-device-${device.index}-channel-${channel.index}`,
        options,
        channel.player,
      );
      select.dataset.channelIndex = String(channel.index);
      const channelRow = document.createElement("div");
      channelRow.className = "audio-channel-row";
      addAudioField(channelRow, `Kanal ${channel.index} zuweisen`, select);
      const testButton = document.createElement("button");
      testButton.className = "button button-secondary audio-test-button";
      testButton.type = "button";
      testButton.textContent = "Pegeltest";
      testButton.setAttribute("aria-label", `Mikrofon Kanal ${channel.index} testen`);
      testButton.disabled = isMissing || isPending;
      const meter = document.createElement("div");
      meter.className = "audio-level-meter";
      meter.setAttribute("role", "meter");
      meter.setAttribute("aria-valuemin", "0");
      meter.setAttribute("aria-valuemax", "100");
      meter.setAttribute("aria-valuenow", "0");
      meter.setAttribute("aria-label", `Mikrofonpegel Kanal ${channel.index}`);
      const meterFill = document.createElement("span");
      meterFill.className = "audio-level-meter-fill";
      meter.append(meterFill);
      const levelOutput = document.createElement("output");
      levelOutput.className = "audio-level-value";
      levelOutput.textContent = "—";
      const testStatus = document.createElement("p");
      testStatus.className = "settings-hint audio-test-status";
      if (isMissing) testStatus.textContent = "Dieses INI-Gerät ist derzeit nicht angeschlossen.";
      if (isPending) testStatus.textContent = "Bitte erst speichern, dann kann der Pegel getestet werden.";
      testButton.addEventListener("click", () => {
        runMicrophoneTest(testButton, testStatus, meter, meterFill, levelOutput, device.index, channel.index);
      });
      channelRow.append(testButton, meter, levelOutput, testStatus);
      card.append(channelRow);
    }

    if (!device.channels?.length) {
      const hint = document.createElement("p");
      hint.className = "settings-hint";
      hint.textContent = "Keine gespeicherten Kanalzuordnungen für dieses Gerät.";
      card.append(hint);
    }
    elements.audioFields.append(card);
  }
}

function normalizeAudioDeviceName(name) {
  return String(name || "").trim().toLocaleLowerCase();
}

function addDetectedAudioDevice(detected, deviceStatus) {
  const name = String(detected.name || "").trim();
  const channelCount = Number(detected.channelCount);
  if (!name || !Number.isInteger(channelCount) || channelCount < 1 || channelCount > 64) return;

  const audio = readAudioForm();
  const normalizedName = normalizeAudioDeviceName(name);
  if (audio.devices.some((device) => (
    normalizeAudioDeviceName(device.nativeName || device.name) === normalizedName
  ))) {
    return;
  }

  const usedIndices = new Set(audio.devices.map((device) => device.index));
  for (const reservedIndex of deviceStatus?.reservedDeviceIndices || []) {
    usedIndices.add(Number(reservedIndex));
  }
  let index = 1;
  while (usedIndices.has(index)) index += 1;
  audio.devices.push({
    index,
    name,
    latency: -1,
    latencyPresent: true,
    availability: "connected",
    nativeName: name,
    pending: true,
    channels: Array.from({ length: channelCount }, (_, channelIndex) => ({
      index: channelIndex + 1,
      player: 0,
    })),
  });
  renderAudioSettings({ ...audio, deviceStatus });
}

function ensureMicrophoneLevelListener() {
  if (!microphoneLevelListenerPromise) {
    microphoneLevelListenerPromise = backend
      .listenMicrophoneLevel(updateMicrophoneLevel)
      .catch((error) => {
        microphoneLevelListenerPromise = null;
        throw error;
      });
  }
  return microphoneLevelListenerPromise;
}

function updateMicrophoneLevel(level) {
  const active = activeMicrophoneTest;
  if (!active
    || Number(level?.deviceIndex) !== active.deviceIndex
    || Number(level?.channelIndex) !== active.channelIndex) {
    return;
  }
  const rms = Math.min(1, Math.max(0, Number(level.rms) || 0));
  const peak = Math.min(1, Math.max(0, Number(level.peak) || 0));
  const percentage = Math.round(peak * 100);
  active.meterFill.style.width = `${percentage}%`;
  active.meter.setAttribute("aria-valuenow", String(percentage));
  active.levelOutput.textContent = `RMS ${Math.round(rms * 100)}% · Spitze ${percentage}%`;
}

function clearMicrophoneTestUi(test, message = "") {
  test.button.dataset.running = "false";
  test.button.textContent = "Pegeltest";
  test.meterFill.style.width = "0%";
  test.meter.setAttribute("aria-valuenow", "0");
  test.levelOutput.textContent = "—";
  test.status.textContent = message;
}

async function stopActiveMicrophoneTest() {
  const test = activeMicrophoneTest;
  if (!test) return true;
  test.button.disabled = true;
  try {
    const result = await backend.stopMicrophoneTest(test.deviceIndex, test.channelIndex);
    if (activeMicrophoneTest === test) activeMicrophoneTest = null;
    clearMicrophoneTestUi(test, result.message || "Mikrofontest gestoppt.");
    return !result.running;
  } catch (error) {
    showMessage(test.status, error.message, true);
    return false;
  } finally {
    test.button.disabled = false;
  }
}

async function runMicrophoneTest(button, status, meter, meterFill, levelOutput, deviceIndex, channelIndex) {
  if (activeMicrophoneTest?.deviceIndex === deviceIndex
    && activeMicrophoneTest?.channelIndex === channelIndex) {
    await stopActiveMicrophoneTest();
    return;
  }
  button.disabled = true;
  try {
    if (activeMicrophoneTest && !(await stopActiveMicrophoneTest())) return;
    await ensureMicrophoneLevelListener();
    const result = await backend.startMicrophoneTest(deviceIndex, channelIndex);
    status.textContent = result.message || (result.running ? "Mikrofontest läuft." : "");
    if (result.running) {
      activeMicrophoneTest = {
        button,
        status,
        meter,
        meterFill,
        levelOutput,
        deviceIndex,
        channelIndex,
      };
      button.dataset.running = "true";
      button.textContent = "Test stoppen";
    }
  } catch (error) {
    showMessage(status, error.message, true);
  } finally {
    button.disabled = false;
  }
}

function readAudioForm() {
  return {
    micDelay: Number(document.querySelector("#audio-mic-delay").value),
    avDelay: Number(document.querySelector("#audio-av-delay").value),
    micBoost: document.querySelector("#audio-mic-boost").value,
    threshold: document.querySelector("#audio-threshold").value,
    audioOutputBufferSize: document.querySelector("#audio-output-buffer").value,
    volumes: Object.fromEntries(
      [...elements.audioFields.querySelectorAll("[data-audio-volume]")]
        .map((input) => [input.dataset.audioVolume, Number(input.value)]),
    ),
    devices: [...elements.audioFields.querySelectorAll("[data-audio-device]")].map((device) => ({
      index: Number(device.dataset.deviceIndex),
      name: device.dataset.deviceName,
      pending: device.dataset.pendingDevice === "true",
      latency: device.querySelector("[data-device-latency]")
        ? Number(device.querySelector("[data-device-latency]").value)
        : null,
      channels: [...device.querySelectorAll("[data-channel-index]")].map((select) => ({
        index: Number(select.dataset.channelIndex),
        player: Number(select.value),
      })),
    })),
  };
}

async function saveSettings() {
  if (activeMicrophoneTest && !(await stopActiveMicrophoneTest())) return false;
  const payload = readForm();
  const conflicts = findMicAssignmentConflicts(payload.audio.devices);
  if (conflicts.length) {
    showMessage(
      elements.configMessage,
      `Spieler ${conflicts.join(", ")} ist mehrfach einem Mikrofonkanal zugewiesen.`,
      true,
    );
    return false;
  }
  elements.save.disabled = true;
  showMessage(elements.configMessage, "Einstellungen werden gespeichert …");
  try {
    const state = await backend.saveSettings(payload);
    songDirectoryAvailable = Boolean(state.settings.songDirectoryAvailable);
    backend.setMediaRoot(state.settings.songDirectory);
    const inputState = await backend.listInputDevices();
    state.settings.audio.devices = inputState.devices;
    state.settings.audio.deviceStatus = inputState;
    const previousSongDirectory = elements.songDirectory.value.trim();
    populateSettings(state.settings);
    if (previousSongDirectory !== state.settings.songDirectory) {
      hasScanned = false;
    }
    showMessage(elements.configMessage, "Einstellungen gespeichert. Vorhandene Songordner bleiben erhalten.");
    updatePartyPlayerSummary();
    return true;
  } catch (error) {
    showMessage(elements.configMessage, error.message, true);
    return false;
  } finally {
    elements.save.disabled = false;
  }
}

function findMicAssignmentConflicts(devices) {
  const assignedPlayers = new Set();
  const conflicts = new Set();
  for (const device of devices) {
    for (const channel of device.channels || []) {
      const player = Number(channel.player);
      if (player === 0) {
        continue;
      }
      if (assignedPlayers.has(player)) {
        conflicts.add(player);
      }
      assignedPlayers.add(player);
    }
  }
  return [...conflicts].sort((left, right) => left - right);
}

async function scanLibrary() {
  elements.scan.disabled = true;
  showMessage(elements.libraryMessage, "Songordner werden durchsucht …");
  try {
    const result = await backend.scanLibrary(elements.songDirectory.value.trim());
    backend.setMediaRoot(result.songDirectory);
    allSongs = result.songs;
    hasScanned = true;
    selectedIndex = 0;
    applySearch();
    const warning = result.warnings.length ? ` ${result.warnings.length} Hinweise beim Scannen.` : "";
    showMessage(elements.libraryMessage, `${allSongs.length} Songs gefunden.${warning}`);
    if (result.warnings.length) {
      showMessage(elements.configMessage, result.warnings.join(" | "), true);
    }
    updateStats();
  } catch (error) {
    allSongs = [];
    visibleSongs = [];
    songGroups = [];
    hasScanned = false;
    renderRoulette();
    showMessage(elements.libraryMessage, error.message, true);
    updateStats();
  } finally {
    elements.scan.disabled = false;
  }
}

function populateSettings(settings) {
  elements.songDirectory.value = settings.songDirectory || "";
  renderSongDirectories(settings);
  elements.executablePath.value = settings.executablePath || "";
  elements.configFile.value = settings.configFile || "";
  elements.players.value = settings.players || "1";
  elements.difficulty.value = settings.difficulty || "Medium";
  elements.fullscreen.value = settings.fullscreen || "Borderless";
  elements.autoExitAfterGame.checked = Boolean(settings.autoExitAfterGame);
  elements.previewVolume.value = String(settings.preview?.volume ?? 0.65);
  elements.previewMute.checked = Boolean(settings.preview?.muted);
  renderAudioSettings(settings.audio);
  elements.previewVolumeValue.textContent =
    `${Math.round(Number(elements.previewVolume.value) * 100)}%`;
  applyPreviewPreferences();
  updatePartyPlayerSummary();
}

function updatePartyPlayerSummary() {
  const count = elements.players.value;
  elements.partyPlayerSummary.textContent = `${count} ${count === "1" ? "Spieler" : "Spieler"} eingestellt`;
}

function updateStats() {
  const artists = new Set(allSongs.map((song) => song.artist).filter(Boolean));
  const genres = new Set(allSongs.map((song) => song.genre).filter(Boolean));
  elements.statsSongs.textContent = String(allSongs.length);
  elements.statsArtists.textContent = String(artists.size);
  elements.statsGenres.textContent = String(genres.size);
}

function updateGameStatus(processState) {
  if (!processState) {
    elements.gameStatus.textContent = "";
    elements.gameStatus.hidden = true;
    lastGameStatus = null;
    return;
  }
  const previousStatus = lastGameStatus;
  lastGameStatus = processState.status;
  elements.gameStatus.hidden = false;
  if (processState.status === "running") {
    elements.gameStatus.textContent = `UltraStar läuft · PID ${processState.pid}`;
    elements.gameStatus.classList.add("is-running");
  } else {
    elements.gameStatus.textContent = "UltraStar wurde beendet";
    elements.gameStatus.classList.remove("is-running");
    if (previousStatus === "running") {
      overlayClient?.stopUsdxOverlay()
        .catch((error) => console.error("Could not hide the USDX overlay:", error));
      backend.focusWindow()
        .then((result) => {
          if (result?.supported === false) {
            showMessage(elements.configMessage, result.message);
          }
        })
        .catch((error) => showMessage(elements.configMessage, error.message, true));
    }
  }
}

async function refreshState() {
  try {
    const state = await backend.getState();
    backend.setMediaRoot(state.settings.songDirectory);
    if (!elements.settingsForm.dataset.ready) {
      const inputState = await backend.listInputDevices();
      state.settings.audio.devices = inputState.devices;
      state.settings.audio.deviceStatus = inputState;
      populateSettings(state.settings);
      elements.settingsForm.dataset.ready = "true";
    }
    songDirectoryAvailable = Boolean(state.settings.songDirectoryAvailable);
    updateGameStatus(state.gameProcess);
    return state;
  } catch (error) {
    showMessage(elements.configMessage, error.message, true);
    return null;
  }
}

async function launchGame(songFile) {
  if (activeMicrophoneTest && !(await stopActiveMicrophoneTest())) return;
  if (!(await saveSettings())) {
    if (currentView === "party") {
      showMessage(elements.partyMessage, elements.configMessage.textContent, true);
    }
    return;
  }
  showMessage(currentView === "party" ? elements.partyMessage : elements.libraryMessage, "");
  try {
    const result = await backend.launchGame(songFile);
    updateGameStatus({ ...result, status: "running" });
    if (songFile) {
      overlayClient?.startUsdxOverlay()
        .catch((error) => console.error("Could not start the USDX overlay:", error));
    }
    showView("home");
  } catch (error) {
    const message = currentView === "party" ? elements.partyMessage : elements.libraryMessage;
    showMessage(message, error.message, true);
  }
}

for (const button of document.querySelectorAll("[data-view-target]")) {
  button.addEventListener("click", (event) => {
    event.preventDefault();
    showView(button.dataset.viewTarget);
  });
}
for (const button of document.querySelectorAll("[data-settings-target]")) {
  button.addEventListener("click", () => selectSettingsCategory(button.dataset.settingsTarget));
}

elements.settingsForm.addEventListener("submit", async (event) => {
  event.preventDefault();
  await saveSettings();
});
elements.scan.addEventListener("click", scanLibrary);
elements.search.addEventListener("input", applySearch);
elements.sortMode.addEventListener("change", () => {
  currentSort = elements.sortMode.value;
  applySearch();
});
elements.rouletteWrap.addEventListener("wheel", (event) => {
  if (currentView !== "normal" || currentLayout !== "roulette" || visibleSongs.length < 2) {
    return;
  }
  const delta = Math.abs(event.deltaX) > Math.abs(event.deltaY) ? event.deltaX : event.deltaY;
  if (Math.abs(delta) < 8) {
    return;
  }
  event.preventDefault();
  accumulatedWheelDelta += delta;
  window.clearTimeout(wheelNavigationTimer);
  wheelNavigationTimer = window.setTimeout(() => {
    if (currentView === "normal" && currentLayout === "roulette" && visibleSongs.length > 1) {
      selectedIndex = (selectedIndex + (accumulatedWheelDelta > 0 ? 1 : -1) + visibleSongs.length)
        % visibleSongs.length;
      renderRoulette();
    }
    accumulatedWheelDelta = 0;
  }, 140);
}, { passive: false });
elements.songDirectorySelect.addEventListener("change", () => {
  elements.songDirectory.value = elements.songDirectorySelect.value;
  hasScanned = false;
  scanLibrary();
});
for (const button of elements.layoutToggle.querySelectorAll("[data-layout]")) {
  button.addEventListener("click", () => selectLayout(button.dataset.layout));
}
elements.previous.addEventListener("click", () => {
  if (visibleSongs.length) {
    selectedIndex = (selectedIndex - 1 + visibleSongs.length) % visibleSongs.length;
    renderRoulette();
  }
});
elements.next.addEventListener("click", () => {
  if (visibleSongs.length) {
    selectedIndex = (selectedIndex + 1) % visibleSongs.length;
    renderRoulette();
  }
});
elements.play.addEventListener("click", () => {
  const song = currentSong();
  if (song) {
    launchGame(song.file);
  }
});
elements.previewMute.addEventListener("change", applyPreviewPreferences);
elements.previewVolume.addEventListener("input", () => {
  const volume = Number(elements.previewVolume.value);
  elements.previewVolumeValue.textContent = `${Math.round(volume * 100)}%`;
  applyPreviewPreferences();
});
for (const button of document.querySelectorAll("[data-party-preset]")) {
  button.addEventListener("click", () => {
    elements.players.value = button.dataset.players;
    elements.difficulty.value = button.dataset.difficulty;
    updatePartyPlayerSummary();
    showMessage(elements.partyMessage, `${button.querySelector("strong").textContent} wird vorbereitet …`);
    launchGame(null);
  });
}

document.addEventListener("keydown", (event) => {
  if (event.target instanceof HTMLInputElement || event.target instanceof HTMLSelectElement) {
    return;
  }
  if (document.querySelector("#view-normal").hidden) {
    return;
  }
  if (event.key === "ArrowLeft") {
    elements.previous.click();
  } else if (event.key === "ArrowRight") {
    elements.next.click();
  } else if (event.key === "Enter" && currentSong()) {
    elements.play.click();
  }
});

refreshState().then((state) => {
  if (state?.settings.songDirectoryAvailable) {
    scanLibrary();
  }
});
window.setInterval(refreshState, 2000);
