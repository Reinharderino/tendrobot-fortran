# TendroBot (Fortran)

Bot de música para Discord escrito en Fortran 2018 + OpenMP. Es un port de
[ParaBot](https://github.com/Danielxpj/ParaBot) (Node.js + discord.js), con los
mismos comandos, los mismos textos y las mismas variables de entorno.
Encima de eso agrega procesamiento de audio propio: masterizado por defecto
(True Clean), ecualizador con presets y efectos combinables.

## Agradecimientos

Gracias a [Danielxpj/ParaBot](https://github.com/Danielxpj/ParaBot), que sirvió
como guía y base de este proyecto: los comandos, los textos, el flujo de la cola y
la configuración salen de ahí.

## Comandos

Todos llevan un prefijo que se elige con `COMMAND_PREFIX`. Por defecto es
`forti` (`/forti-play`, `/forti-queue`…); con `COMMAND_PREFIX=tb` serían
`/tb-play`, `/tb-queue`, etc.

| Comando | Qué hace |
|---|---|
| `/…-play <búsqueda o URL>` | Reproduce desde YouTube o YouTube Music |
| `/…-pause`, `/…-resume` | Pausa / reanuda |
| `/…-skip`, `/…-stop` | Salta la canción / detiene y vacía la cola |
| `/…-leave` | Sale del canal de voz |
| `/…-queue`, `/…-nowplaying` | Muestra la cola (paginada) / la canción actual |
| `/…-remove <pos>`, `/…-clear`, `/…-shuffle` | Quita una, vacía o mezcla la cola |
| `/…-volume <0-100>` | Volumen |
| `/…-loop <off/song/queue>` | Modo de repetición |
| `/…-eq <preset>` | Preset de ecualizador ([Audio](#audio)) |
| `/…-fx <efecto>` | Alterna un efecto; "Quitar todos" (`off`) los apaga ([Audio](#audio)) |
| `/…-help` | Ayuda |

La tarjeta "Reproduciendo ahora" trae botones de control, volumen, loop, mezclar y limpiar,
más un menú de ecualizador y otro de efectos (selección múltiple).

## Instalación

Se distribuye como imagen de contenedor; funciona igual con Docker y con Podman.
La imagen compila todo desde fuente (incluida libdave), así que no hace falta
nada más instalado en el equipo.

**Requisitos:** Linux x86-64 (yt-dlp, Deno y libdave se bajan/compilan para
x86-64), Docker con Compose o Podman, ~2 GB de RAM para compilar y ~300 MB
para correr el bot. La primera compilación tarda varios minutos.

### 1. Crear el bot en Discord

1. En el [Developer Portal](https://discord.com/developers/applications), **New
   Application**. El *Application ID* de *General Information* es `CLIENT_ID`.
2. En **Bot**, **Reset Token** y copiarlo: es `DISCORD_TOKEN`. No hace falta
   activar ningún *Privileged Gateway Intent*.
3. Invitar el bot a tu servidor con esta URL (reemplazando `CLIENT_ID`), que
   pide los permisos Ver canales, Enviar mensajes, Insertar enlaces, Conectar y
   Hablar:

   ```
   https://discord.com/oauth2/authorize?client_id=CLIENT_ID&scope=bot+applications.commands&permissions=3165184
   ```

### 2. Configurar

```sh
git clone https://github.com/Reinharderino/tendrobot-fortran.git
cd tendrobot-fortran
cp .env.example .env      # completar DISCORD_TOKEN y CLIENT_ID
```

En [`.env.example`](.env.example) están todas las variables con su valor por
defecto. Si el bot va a convivir con otro que use los mismos nombres de comando,
cambiar `COMMAND_PREFIX` (por ejemplo `COMMAND_PREFIX=tb` da `/tb-play`).

### 3. Compilar, registrar los comandos y arrancar

Con Docker (con Podman, lo mismo con `podman compose`):

```sh
docker compose build
docker compose run --rm tendrobot --deploy-commands   # registra los /comandos
docker compose up -d
docker compose logs -f                                 # debe aparecer "Logged in as ..."
```

Los comandos globales pueden tardar hasta una hora en aparecer; con
`COMMAND_GUILD_ID=<id del servidor>` se registran solo ahí y aparecen al
instante. Hay que volver a correr `--deploy-commands` cada vez que una
actualización cambie comandos u opciones (presets, efectos…), y recargar Discord
(Ctrl+R).

`restart: unless-stopped` lo vuelve a levantar si se cae y al reiniciar el
equipo (con Docker; con Podman, ver abajo).

### Podman con systemd (sin compose)

```sh
podman build --format docker -t localhost/tendrobot-fortran:latest -f Containerfile .
podman run --rm --env-file .env localhost/tendrobot-fortran:latest --deploy-commands
sudo cp deploy/tendrobot.container /etc/containers/systemd/   # ajustar las rutas
sudo systemctl daemon-reload && sudo systemctl start tendrobot
```

`--format docker` hace falta para que se conserve el `HEALTHCHECK`. Sin root, el
archivo va en `~/.config/containers/systemd/` y se usa `systemctl --user`.

### Cookies de YouTube (opcional)

Si YouTube responde "Sign in to confirm you're not a bot" o 403, exportar las
cookies de una sesión de YouTube en formato Netscape (por ejemplo con la extensión
*Get cookies.txt LOCALLY*) a `CookieGoesHere/cookies.txt` y agregar a `.env`:

```sh
YTDLP_COOKIES=/app/CookieGoesHere/cookies.txt
```

El bot corre como el usuario 10001 dentro del contenedor y yt-dlp reescribe ese
archivo, así que la carpeta tiene que ser suya: `sudo chown -R 10001
CookieGoesHere` (con Podman sin root: `podman unshare chown -R 10001
CookieGoesHere`). Conviene usar una cuenta de YouTube secundaria.

### Actualizar

```sh
git pull
docker compose build && docker compose up -d
docker compose run --rm tendrobot --deploy-commands   # si cambiaron comandos
```

Si YouTube deja de funcionar (403, errores de extracción), lo normal es que haya
que actualizar yt-dlp: subir `YTDLP_VERSION` y `YTDLP_SHA256` en el
`Containerfile` (el hash es el de `yt-dlp_linux.zip`, en `SHA2-256SUMS` del
release) y recompilar. Se usa la versión *onedir* porque la de un solo archivo
descomprime ~100 MB en `/tmp` cada vez que corre, y en un CPU lento eso son
segundos de espera por canción.

### Problemas comunes

- **`Fatal gateway close code 4004`**: token inválido o regenerado.
- **El bot no aparece en el canal / "No tengo permisos"**: revisar los permisos
  Conectar y Hablar en ese canal de voz.
- **No aparecen los comandos**: faltó `--deploy-commands`, o son globales y
  todavía no se propagan (usar `COMMAND_GUILD_ID` para probar).
- **Se cae al empezar a sonar (SIGILL)**: un binario compilado para un CPU más
  nuevo; la imagen compila libdave para x86-64 base justamente para evitarlo, no
  reemplazarla por la `libdave.so` oficial.

## Audio

Todo el procesamiento corre en Fortran sobre el PCM de 48 kHz estéreo del hilo de
audio, en bloques de 20 ms. Los cambios son instantáneos (no se reinicia ffmpeg),
se guardan por cola (se pierden cuando el bot sale del canal) y no existen con
`OPUS_PASSTHROUGH=true`, porque ahí el audio no se decodifica.

```
ffmpeg → PCM → ecualizador / True Clean → efectos → volumen → soft clip → Opus
```

### Ecualizador (`src/equalizer.f90`)

Uno a la vez. Son biquads RBJ (Audio EQ Cookbook) con un preamp que compensa la
mitad del realce máximo de cada curva.

| Preset | Clave | Qué hace |
|---|---|---|
| 💎 True Clean | `clean` | **Por defecto.** Masterizado ligero (ver abajo) |
| ➖ Plano | `flat` | Sin procesar: apaga True Clean |
| 💥 Bass boost | `bass` | Graves más fuertes |
| 🎧 Hip-hop | `hiphop` | Sub-bajo con punch y voz clara |
| 🎸 Rock | `rock` | Graves y agudos, medios atrás |
| ✨ Pop | `pop` | Medios presentes y brillantes |
| 🎤 Voces | `vocal` | Realza la voz, quita retumbe |
| 🔔 Agudos | `treble` | Más brillo |
| 📻 Lo-fi | `lofi` | Radio vieja: sin graves ni agudos |
| 🌙 Noche | `night` | Graves suaves para escuchar bajito |

**True Clean** sigue el orden clásico de una cadena de masterización, con cambios
chicos (1 a 3 dB por paso) para que el audio suene más lleno sin aplastarlo:

1. **EQ de limpieza:** paso alto a 25 Hz y −1,5 dB en 300 Hz (lo "barroso").
2. **Compresor de pegamento:** 2:1, umbral −14 dBFS, ataque 30 ms (deja pasar los
   golpes), release 250 ms y +1,5 dB de ganancia de compensación.
3. **Saturación tipo cinta:** transparente en lo suave, redondea los picos y
   agrega armónicos impares (cuerpo).
4. **EQ de tono:** +1,5 dB en 100 Hz (cuerpo) y +1,5 dB en 10 kHz (aire).
5. **Imagen estéreo:** graves en mono bajo 120 Hz; lo de arriba se abre un 15 %.
6. **Limitador:** +1 dB de drive, look-ahead de 1,5 ms y techo en −1,5 dBFS (pico
   por muestra; el medio dB de margen cubre los picos entre muestras de un
   objetivo de −1 dBTP).

### Efectos (`src/effects.f90`)

Se combinan entre sí y con cualquier preset; van después del ecualizador en orden
fijo. Elegir cualquier efecto activa además un **compresor** (umbral −24 dBFS,
3:1, +8 dB) que va primero en la cadena y no se elige aparte.

| Efecto | Clave | Qué hace |
|---|---|---|
| 🎙️ Karaoke | `karaoke` | Quita lo que está al centro (la voz) y conserva el bajo |
| 🔊 Bajo+ | `bass` | Bajo psicoacústico: genera armónicos del sub-bajo para que se sienta en parlantes chicos |
| 🌐 Inmersivo 3D | `3d` | Escenario amplio y fijo: ensancha sobre 250 Hz, crossfeed con sombra de cabeza y reflexiones tempranas, todo en fase para que en parlantes no "gire" |
| 🔄 Audio 8D | `8d` | El sonido gira alrededor de la cabeza (una vuelta cada 9 s), más opaco cuando pasa por detrás |
| ⛰️ Eco | `echo` | Eco ping-pong estéreo de 330 ms |
| 🏛️ Sala | `reverb` | Reverberación de sala grande (Freeverb) |

Orden: compresor → karaoke → bajo+ → 3D → 8D → eco → sala. Después del volumen,
un soft clip sobre el 85 % de la escala evita el recorte duro.

## Dependencias

Solo las que no tiene sentido reimplementar:

| Pieza | Para qué |
|---|---|
| libcurl | TLS, HTTPS (REST) y WebSocket (gateway y voz) |
| OpenSSL libcrypto | AES-256-GCM y ChaCha20-Poly1305 del transporte de voz |
| libopus | Codificación Opus |
| libdave (Discord) | Cifrado de extremo a extremo DAVE / MLS (obligatorio en voz) |
| yt-dlp + Deno | Extracción de YouTube (Deno resuelve los desafíos JS) |
| ffmpeg | Decodificación a PCM / remux Ogg |

Todo lo demás está en Fortran: JSON, protocolo del gateway, gateway de voz v8,
IP discovery, RTP, HChaCha20 (para XChaCha20), demux Ogg, cola, comandos, UI y el
procesamiento de audio. No hay Node.js ni npm en ninguna parte.

## Hilos (OpenMP)

- hilo 0: gateway principal, gateways de voz con DAVE, timers
- hilo 1: audio cada 20 ms (PCM → EQ/efectos → Opus → DAVE → AEAD → UDP)
- hilos 2..N: workers para comandos, REST y yt-dlp (`WORKER_THREADS`, por defecto 3)

Ver `src/state.f90` para el orden de locks.

## Desarrollo

```sh
docker build --target dev -t tendrobot-fortran-dev -f Containerfile .
docker run --rm -v "$PWD":/src -w /src tendrobot-fortran-dev make test
```

(Con Podman y SELinux, montar con `-v "$PWD":/src:Z`.) Fuera del contenedor basta
un Debian/Ubuntu reciente con `gfortran make libcurl4-openssl-dev libopus-dev
libssl-dev` y `make`; para correrlo hacen falta además `ffmpeg`, `yt-dlp` y
`deno` en el `PATH`. El `libdave.so` de `third_party/` es el oficial (necesita
AVX2); la imagen usa uno compilado desde fuente.

`tests/test_base.f90` cubre JSON, UTF-16, cifrado, UI y el DSP: respuesta de cada
preset contra la teoría, techo del limitador y bajo en mono de True Clean,
crossfeed y estabilidad del 3D, giro del 8D y que toda combinación de efectos
quede acotada. `tests/test_audio.f90` + `tests/verify_packets.py` reproducen una
URL real y verifican los paquetes UDP con libsodium/OpenSSL independientes; con
un cuarto argumento `prefetch` el stream pasa antes por la precarga.

## Diferencias con ParaBot (JS)

- Paginación de `/…-queue`: en JS los botones Previous/Next caían en el
  handler de `queue_<guild>` y siempre reenviaban la página 1; aquí paginan.
- "Volver a agregar" recordaba siempre la primera canción terminada
  (`lastPlayedSong` nunca se actualizaba); aquí es la última.
- El botón de requeue se quita a los 60 s aunque ya haya otra canción sonando.
- Requeue sin cola activa ya no hace que el bot entre a voz para nada.
- `OPUS_PASSTHROUGH=true` usa `ffmpeg -c:a copy -f ogg` (remux, sin decodificar)
  en vez de demuxear WebM en proceso.
- Los mensajes de error de yt-dlp muestran la línea `ERROR:` en vez del comando
  completo o del código de salida.
- Tarjeta "Reproduciendo ahora" rediseñada: barra de progreso con estado
  (▶️/⏸️, `🔴 EN VIVO` en directos), la siguiente canción de la cola, el loop en
  español y los íconos del ecualizador y los efectos activos. Se refresca al
  instante al cambiar volumen, loop, ecualizador, efectos o la cola.
- Segunda fila de botones: volumen −10/+10, loop (sin loop → canción → cola),
  mezclar y limpiar la cola. No mandan mensaje: la tarjeta actualizada es la
  respuesta. Los de volumen se desactivan con `OPUS_PASSTHROUGH=true`.
- La siguiente canción de la cola se precarga 40 s antes de que termine la actual
  (yt-dlp + ffmpeg arrancan en un worker, fuera del lock del servidor, y quedan
  esperando con los primeros bytes leídos), así que el cambio de canción no tiene
  pausa. Si la cola cambia, la precarga se descarta y la canción arranca normal.
- `YTDLP_STARTUP_TIMEOUT_MS` (20 s por defecto) cuenta tiempo *sin progreso*:
  cada línea que imprime yt-dlp o ffmpeg lo renueva, con un tope de tres veces el
  valor por intento. En JS era un plazo fijo y una red lenta hacía fallar la canción.
- Si un video no se puede reproducir desde el servidor (bajado, bloqueado por
  región, privado…), no se reintenta: se busca otra subida del mismo tema
  (título + artista, misma duración ±10 %) y suena esa, con un aviso en el canal.
  Se intenta una sola vez por canción; si no hay otra subida con esa duración, se
  avisa y sigue la cola. Si pasa en la precarga, el cambio se hace antes y sin
  aviso de error.
- Ecualizador, True Clean por defecto y efectos combinables (ver [Audio](#audio)).

Variables propias, que el bot JS no tiene: `COMMAND_PREFIX`, `COMMAND_GUILD_ID`
y `WORKER_THREADS`.

## Licencia

MIT, ver [LICENSE](LICENSE). `third_party/libdave` mantiene sus propias licencias
(en `third_party/libdave/licenses/`).
