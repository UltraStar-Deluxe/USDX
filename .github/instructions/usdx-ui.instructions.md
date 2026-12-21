---
applyTo: "**"
---
# USDX Companion UI & Overlay Rules

- Architecture: Keep real-time pitch rendering, note bars, hit feedback, and audio/video sync inside `ultrastardx.exe`. Use the Tauri overlay only for P1-P4 scores, `TIME`, and the pause menu.
- Visual system: Cyan (`#22d3ee`), violet (`#a855f7`), gold (`#fbbf24`), frosted glass panels (`backdrop-filter`), and click-through enabled only while the pause menu is closed.
- Portability: Do not commit `UltraStarDeluxe/` or `themes\ModernColor` backups/binaries; verify exported sprites against backups before replacing theme assets.
