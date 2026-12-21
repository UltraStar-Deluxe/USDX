const elements = {
  configFile: document.querySelector("#config-file"),
  configMessage: document.querySelector("#config-message"),
  difficulty: document.querySelector("#difficulty"),
  executablePath: document.querySelector("#executable-path"),
  fullscreen: document.querySelector("#fullscreen"),
  audioFields: document.querySelector("#audio-settings-fields"),
  gameStatus: document.querySelector("#game-status"),
  libraryMessage: document.querySelector("#library-message"),
  layoutToggle: document.querySelector("#layout-toggle"),
  next: document.querySelector("#next-button"),
  partyLaunch: document.querySelector("#party-launch-button"),
  partyMessage: document.querySelector("#party-message"),
  partyPlayerSummary: document.querySelector("#party-player-summary"),
  players: document.querySelector("#players"),
  play: document.querySelector("#play-button"),
  previous: document.querySelector("#previous-button"),
  roulette: document.querySelector("#roulette"),
  rouletteWrap: document.querySelector("#roulette-wrap"),
  save: document.querySelector("#save-button"),
  scan: document.querySelector("#scan-button"),
  search: document.querySelector("#search"),
  selectedArtist: document.querySelector("#selected-artist"),
  selectedMeta: document.querySelector("#selected-meta"),
  selectedTitle: document.querySelector("#selected-title"),
  settingsForm: document.querySelector("#settings-form"),
  songDirectory: document.querySelector("#song-directory"),
  statsArtists: document.querySelector("#stats-artists"),
  statsGenres: document.querySelector("#stats-genres"),
  statsSongs: document.querySelector("#stats-songs"),
};

const views = [...document.querySelectorAll(".view")];
let allSongs = [];
let visibleSongs = [];
let selectedIndex = 0;
let hasScanned = false;
let songDirectoryAvailable = false;
let currentView = "home";
let currentLayout = "roulette";

async function requestJson(url, options = {}) {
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

function showMessage(element, message, isError = false) {
  element.textContent = message;
  element.classList.toggle("error", isError);
}

function currentSong() {
  return visibleSongs[selectedIndex] || null;
}

function showView(name) {
  currentView = name;
  for (const view of views) {
    const active = view.id === `view-${name}`;
    view.hidden = !active;
    view.classList.toggle("is-active", active);
  }

  if (name === "normal" && !hasScanned && elements.songDirectory.value.trim()) {
    if (songDirectoryAvailable) {
      scanLibrary();
    } else {
      showMessage(elements.libraryMessage, "Wähle zuerst einen vorhandenen Songordner in den Einstellungen.");
    }
  } else if (name === "stats") {
    updateStats();
  } else if (name === "party") {
    updatePartyPlayerSummary();
  }
}

function selectSettingsCategory(name) {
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
  visibleSongs = allSongs.filter((song) => {
    const text = [song.title, song.artist, song.genre, song.year].filter(Boolean).join(" ").toLocaleLowerCase();
    return text.includes(query);
  });
  const retainedIndex = visibleSongs.findIndex((song) => song.file === previousFile);
  selectedIndex = retainedIndex >= 0 ? retainedIndex : 0;
  renderRoulette();
}

function coverUrl(song) {
  return song.cover ? `/api/cover?path=${encodeURIComponent(song.cover)}` : "";
}

function makeCover(song, isActive) {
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
    image.src = coverUrl(song);
    image.addEventListener("error", () => {
      image.classList.add("cover-placeholder");
      image.removeAttribute("src");
    }, { once: true });
    contents.push(image);
  }

  if (isActive && song.video) {
    const video = document.createElement("video");
    video.className = "cover-video";
    video.muted = true;
    video.autoplay = true;
    video.loop = true;
    video.playsInline = true;
    video.preload = "metadata";
    video.setAttribute("aria-label", `Stumme Vorschau: ${song.title}`);
    video.src = `/api/video?path=${encodeURIComponent(song.video)}`;
    video.addEventListener("playing", () => {
      if (video.isConnected) {
        video.closest(".cover-card")?.classList.add("is-video-playing");
      }
    });
    video.addEventListener("error", () => {
      video.closest(".cover-card")?.classList.remove("is-video-playing");
    });
    video.addEventListener("loadedmetadata", () => {
      video.currentTime = 0;
      const playback = video.play();
      if (playback) {
        playback.catch(() => video.closest(".cover-card")?.classList.remove("is-video-playing"));
      }
    });
    contents.push(video);
  }

  return contents;
}

function renderRoulette() {
  const oldPreview = elements.roulette.querySelector("video");
  if (oldPreview) {
    oldPreview.pause();
    oldPreview.removeAttribute("src");
    oldPreview.load();
  }
  elements.roulette.replaceChildren();
  const isGrid = currentLayout === "grid";
  elements.roulette.classList.toggle("is-grid", isGrid);
  elements.rouletteWrap.classList.toggle("is-grid", isGrid);
  elements.previous.hidden = isGrid;
  elements.next.hidden = isGrid;
  const song = currentSong();
  if (!song) {
    elements.selectedTitle.textContent = "Kein Song ausgewählt";
    elements.selectedArtist.textContent = allSongs.length
      ? "Keine Songs entsprechen deiner Suche."
      : "Scanne deinen Songordner oder passe ihn in den Einstellungen an.";
    elements.selectedMeta.textContent = "";
    elements.play.disabled = true;
    return;
  }

  const cardIndexes = isGrid ? visibleSongs.map((_, index) => index) : [-2, -1, 0, 1, 2];
  for (const offset of cardIndexes) {
    const index = isGrid ? offset : (selectedIndex + offset + visibleSongs.length) % visibleSongs.length;
    const item = visibleSongs[index];
    const card = document.createElement("button");
    card.type = "button";
    const active = isGrid ? index === selectedIndex : offset === 0;
    card.className = `cover-card${active ? " is-active" : ""}`;
    if (!isGrid) {
      card.dataset.offset = String(offset);
    }
    card.setAttribute("aria-label", `${item.title} von ${item.artist}`);
    card.setAttribute("aria-pressed", String(active));
    card.append(...makeCover(item, active && !isGrid));

    card.addEventListener("click", () => {
      selectedIndex = index;
      renderRoulette();
    });
    elements.roulette.append(card);
  }

  elements.selectedTitle.textContent = song.title;
  elements.selectedArtist.textContent = song.artist;
  elements.selectedMeta.textContent = [song.genre, song.year, song.bpm ? `${song.bpm} BPM` : ""]
    .filter(Boolean)
    .join(" · ");
  elements.play.disabled = false;
}

function readForm() {
  return {
    songDirectory: elements.songDirectory.value.trim(),
    executablePath: elements.executablePath.value.trim(),
    configFile: elements.configFile.value.trim(),
    players: elements.players.value,
    difficulty: elements.difficulty.value,
    fullscreen: elements.fullscreen.value,
    audio: readAudioForm(),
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
    previewVolume: "Vorschau",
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
  devicesHeading.textContent = "Gespeicherte Eingangsgeräte";
  elements.audioFields.append(devicesHeading);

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
    const heading = document.createElement("h4");
    heading.textContent = device.name || `Eingangsgerät ${device.index}`;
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
      addAudioField(card, `Kanal ${channel.index} zuweisen`, select);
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
  elements.save.disabled = true;
  showMessage(elements.configMessage, "Einstellungen werden gespeichert …");
  try {
    const state = await requestJson("/api/settings", {
      method: "POST",
      body: JSON.stringify(readForm()),
    });
    songDirectoryAvailable = Boolean(state.settings.songDirectoryAvailable);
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

async function scanLibrary() {
  elements.scan.disabled = true;
  showMessage(elements.libraryMessage, "Songordner werden durchsucht …");
  try {
    const result = await requestJson("/api/scan", {
      method: "POST",
      body: JSON.stringify({ songDirectory: elements.songDirectory.value.trim() }),
    });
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
  elements.executablePath.value = settings.executablePath || "";
  elements.configFile.value = settings.configFile || "";
  elements.players.value = settings.players || "1";
  elements.difficulty.value = settings.difficulty || "Medium";
  elements.fullscreen.value = settings.fullscreen || "Borderless";
  renderAudioSettings(settings.audio);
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
    return;
  }
  elements.gameStatus.hidden = false;
  if (processState.status === "running") {
    elements.gameStatus.textContent = `UltraStar läuft · PID ${processState.pid}`;
    elements.gameStatus.classList.add("is-running");
  } else {
    elements.gameStatus.textContent = "UltraStar wurde beendet";
    elements.gameStatus.classList.remove("is-running");
  }
}

async function refreshState() {
  try {
    const state = await requestJson("/api/state");
    if (!elements.settingsForm.dataset.ready) {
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
  if (!(await saveSettings())) {
    if (currentView === "party") {
      showMessage(elements.partyMessage, elements.configMessage.textContent, true);
    }
    return;
  }
  showMessage(currentView === "party" ? elements.partyMessage : elements.libraryMessage, "");
  try {
    const result = await requestJson("/api/launch", {
      method: "POST",
      body: JSON.stringify({ songFile }),
    });
    updateGameStatus({ ...result, status: "running" });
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
elements.partyLaunch.addEventListener("click", () => launchGame(null));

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
