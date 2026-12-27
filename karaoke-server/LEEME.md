# Karaoke con cola para UltraStar Deluxe

Hay dos partes:

1. **USDX parcheado**: cuando está en la pantalla de selección de temas, toma el próximo de la cola. Pone el nombre del que canta, arranca solo a los 6 segundos y usa su propio puntaje de afinación con los micrófonos. Al terminar devuelve el puntaje y a los 12 segundos vuelve solo a la selección.
2. **Servidor de anotación** (`karaoke-server`): la gente escanea un QR, pone su nombre (una sola vez, queda guardado en el celu) y elige tema. La TV muestra el QR, quién canta, en cuánto canta el próximo, quiénes siguen, los últimos puntajes y el ranking de la noche. Tiene además un modo **"sin iniciar"** para antes de arrancar: la TV rota el catálogo de a ocho temas y la gente mira la lista y guarda favoritos; cuando abrís el karaoke, desde esa misma página se anotan.

Es para **un micrófono**: cada anotación es una persona. Los temas a dos voces se pueden cantar igual (USDX muestra las dos letras y puntúa).

Si la carpeta `karaoke` no existe junto a `ultrastardx.exe`, el USDX parcheado funciona exactamente igual que el original.

---

## 1. Conseguir el USDX parcheado (una sola vez)

El parche está en la rama `karaoke` de este repositorio, sobre la **release estable v2026.10.0** de USDX. GitHub lo compila solo, sin instalar nada:

1. En la pestaña **Actions**, elegí el último "Build" en verde de la rama `karaoke`. Hay que tener la sesión de GitHub iniciada.
2. Abajo, en **Artifacts**, bajá **UltraStarDeluxe-windows-portable-…**. Si ya venció, volvé a correr el build (unos 15 minutos).
3. Descomprimilo en una carpeta, por ejemplo `C:\Karaoke\USDX`. Copiá ahí tu carpeta `songs`, o apuntá a tus canciones como se explica abajo.

> Tu instalación actual queda intacta y podés tener las dos.

## 2. Instalar el servidor

1. Instalá Python 3 desde https://www.python.org/downloads/ (tildá **"Add python.exe to PATH"**).
2. Bajá este repositorio (**Code → Download ZIP**, en la rama `karaoke`) y copiá la carpeta `karaoke-server` **adentro** de la carpeta del USDX parcheado, así:
   ```
   C:\Karaoke\USDX\ultrastardx.exe
   C:\Karaoke\USDX\songs\...
   C:\Karaoke\USDX\karaoke-server\Iniciar karaoke.bat
   ```
3. Abrí una vez **`Iniciar karaoke.bat`** y cerralo: así se crea `config.json` con los valores por defecto. Ese archivo es tuyo, no se sube al repositorio.
4. Si tus canciones están en otro lado, editá `karaoke-server\config.json`:
   ```json
   "song_dirs": ["D:\\Musica\\UltraStar"]
   ```
   (con barras dobles). En USDX también tenés que configurar esa carpeta (o abrirlo con `ultrastardx.exe -songpath "D:\Musica\UltraStar"`).
5. Cambiá `host_pin` por un PIN tuyo.
6. Si querés que la TV muestre un QR para conectarse al Wi-Fi, completá `wifi_ssid` (nombre de la red) y `wifi_password`. Para una red abierta poné `"wifi_security": "nopass"`.

## 3. La noche del karaoke

1. Doble clic en **`Iniciar karaoke.bat`**. La primera vez Windows pregunta por el firewall: permitilo en **redes privadas**. La ventana muestra tres direcciones:
   - **Anotarse**: la que va en el QR, para los invitados.
   - **Pantalla TV**: `…/tv`, abrila en un navegador en la tele o en una segunda pantalla.
   - **Anfitrión**: `…/host`, abrila en tu celu con el PIN.
2. Abrí USDX y configurá los micrófonos una vez (Opciones → Grabación). Después dejalo en el menú principal o en la lista de temas: da igual.
3. Listo. Cada vez que alguien se anota, USDX salta solo a la lista, toma el tema, lo arranca, puntúa y pasa al siguiente.

Los celulares tienen que estar en el **mismo Wi-Fi** que la PC.

### Antes de cada fiesta

El ranking y la cola quedan guardados de una noche a la otra. Para arrancar de cero, en el panel del anfitrión tocá **Borrar ranking** y sacá con ✕ a quien haya quedado en la cola.

### Reglas y controles

- Cada persona puede tener **1 tema en la cola a la vez** (se cambia con `max_per_person`). Cuando canta, se puede volver a anotar y queda al final.
- Desde el panel **Anfitrión** podés:
  - pasar de **"sin iniciar"** a **"abierto"** (y volver): sin iniciar, nadie se anota y la TV muestra el catálogo;
  - pausar la cola automática;
  - subir, bajar o sacar gente;
  - anotar a alguien a mano;
  - devolver a la cola un tema que USDX todavía no tomó;
  - "Destrabar" si USDX se cerró en medio de un tema.
- Para cortar un tema en curso: **Escape** en USDX. Queda como "cortado", muestra el puntaje parcial y sigue el próximo. En la pantalla de puntaje, Escape o Enter vuelven directo a la lista.
- Si apretás Escape en la lista durante la cuenta regresiva ("Ahora canta: …"), ese pedido se cancela y sigue el próximo.
- La cola sobrevive si cerrás y abrís el servidor (se guarda en `USDX\karaoke\state.json`).

### Pausa entre cantantes

Cuando alguien termina, la pantalla de la TV (`/tv`) pasa a una pantalla completa con quién cantó, el tema, el puntaje, una calificación propia y algunos datos (nuevo #1, cuántas veces cantó, si mejoró), y abajo quién sigue con una cuenta regresiva. Mientras tanto el servidor espera la **pausa entre cantantes** (20 s por defecto, se cambia con − y + en el panel del anfitrión) y recién ahí le manda el próximo tema a USDX. En el panel también está el botón **Arrancar ya** para saltear la espera.

Las calificaciones salen solo del puntaje y se pueden cambiar en `config.json` (`ratings`: puntaje mínimo, texto y emoji).

### Probar sin cantar: simulador

Necesita que ya exista `config.json` (abrí antes el servidor una vez) y que haya canciones.

Doble clic en **`Simular noche (prueba).bat`**. Levanta un servidor de prueba en el puerto **8001**, con su propia cola y su propio ranking (carpeta `karaoke-server\prueba`), y hace de USDX en silencio: inventa invitados que se anotan, "cantan" 20 segundos y sacan puntajes al azar. La noche real y USDX no se tocan. La TV de prueba está en `:8001/tv` y el panel en `:8001/host`, con el mismo PIN.

Desde una consola se le pueden agregar opciones, por ejemplo `python simular_noche.py --cancion 10 --temas 20 --lobby 15`:

| Opción | Qué hace | Por defecto |
|---|---|---|
| `--cancion` | segundos que dura cada tema | 20 |
| `--pausa` | pausa entre cantantes | 10 |
| `--temas` | cuántos temas en total | 10 |
| `--personas` | cuántos invitados inventar | 6 |
| `--cortes` | probabilidad de que corten un tema | 0.12 |
| `--lobby` | segundos en "sin iniciar" antes de abrir | 0 |
| `--puerto` | puerto del servidor de prueba | 8001 |
| `--continuar` | no borra la noche de prueba anterior | |

### Tiempos estimados

El "te toca en ~N min" y el contador de la TV salen de la duración de cada tema, calculada desde su `.txt` (`#END` o la última nota), más la pausa entre cantantes y la cuenta regresiva de USDX. Si un `.txt` no tiene datos usables, se asumen 210 segundos (`default_duration`).

### Si algo no anda

- **Al abrir, la pantalla parpadea o tarda mucho**: la primera vez USDX recorre todas las canciones y arma la caché de tapas; con muchos temas tarda varios minutos y parece colgado. Las siguientes veces abre rápido. Si parpadea, en `config.ini` (junto a `ultrastardx.exe`) poné `FullScreen=Borderless` (o `Off`) en la sección `[Graphics]`.

- **El QR muestra una IP rara**: poné la correcta en `public_url` del `config.json`, por ejemplo `"http://192.168.0.20:8000/"`. La IP de la PC la ves con `ipconfig`.
- **USDX no toma los temas**: tiene que estar en la pantalla de selección de temas, en modo normal (no en Party). En `Error.log` de USDX tiene que aparecer `Karaoke: modo cola ACTIVADO`.
- **"No encontré el tema"**: el servidor y USDX están leyendo carpetas de canciones distintas. Revisá `song_dirs` y la carpeta de canciones de USDX, y tocá "Volver a leer las canciones" en el panel.

## Cómo hablan entre sí (por si querés tocar algo)

Todo pasa por archivos de texto en `USDX\karaoke\`:

| Archivo | Lo escribe | Contenido |
|---|---|---|
| `next.txt` | servidor | `id`, `file`, `artist`, `title`, `players`, `name1..N` |
| `playing.txt` | USDX (renombra `next.txt` al tomarlo) | lo mismo |
| `result.txt` | USDX al terminar | `id`, `status` (ok / partial / aborted / notfound), `name1..N`, `score1..N` |

Los tiempos (6 s antes de arrancar y 12 s en el puntaje) están en `KARAOKE_START_DELAY_MS` y `KARAOKE_SCORE_SHOW_MS` en `UKaraokeQueue.pas`.

El código de USDX es GPL v2, así que el parche también. El generador de QR (`qrcode.js`, de Kazuhiko Arase) es MIT.
