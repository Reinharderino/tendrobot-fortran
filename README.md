# TendroBot (Fortran)

Bot de música para Discord escrito en Fortran 2018 + OpenMP, con sonido
masterizado de fábrica, ecualizador, efectos 3D/8D y cambios de canción sin
pausa. Nativo, multihilo y sin Node.js.

## Features

- 💎 **Suena mejor sin tocar nada.** Cada canción pasa por *True Clean*, una
  cadena de masterización ligera (limpieza, compresión de pegamento, saturación
  tipo cinta, imagen estéreo y limitador). [Detalles](#audio).
- 🎚️ **Ecualizador y efectos en vivo.** 10 presets y 6 efectos combinables
  (Inmersivo 3D, Audio 8D, Sala, Eco, Karaoke, Bajo+). Se aplican al instante,
  sin cortar ni reiniciar la canción.
- ⚡ **Sin silencios entre canciones.** La siguiente de la cola se precarga 40 s
  antes de que termine la actual.
- 🔁 **Videos caídos que igual suenan.** Si un video está bajado, privado o
  bloqueado en tu región, busca otra subida del mismo tema (misma duración) y la
  reproduce; si pasa en la precarga, ni se nota.
- 🎛️ **Tarjeta "Reproduciendo ahora" interactiva.** Barra de progreso, directos
  marcados `🔴 EN VIVO`, la siguiente canción, el ecualizador y los efectos
  activos; botones de pausa, salto, volumen ±10, loop, mezclar y limpiar, y menús
  de ecualizador y efectos. Se actualiza al momento, sin llenar el canal de
  mensajes.
- 📜 **Cola completa.** Búsqueda con autocompletado, playlists, cola paginada,
  loop de canción o de cola, mezclar, quitar por posición y "volver a agregar" la
  última canción.
- 🔒 **Voz cifrada de extremo a extremo** con DAVE, el protocolo E2EE de Discord.
- 🛡️ **Aguanta redes lentas.** El tiempo de arranque cuenta *sin progreso* (no un
  plazo fijo), con reintentos, y los errores dicen la causa real de yt-dlp.
- 🪶 **Liviano y nativo.** Un binario Fortran: el audio corre en su propio hilo
  cada 20 ms y los comandos en workers; con `OPUS_PASSTHROUGH=true` ni siquiera
  decodifica.
- 🐳 **Se instala con un comando** (Docker o Podman), con prefijo de comandos
  configurable y registro en un solo servidor para pruebas.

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

### 3. Descargar, registrar los comandos y arrancar

Con Docker (con Podman, lo mismo con `podman compose`):

```sh
docker compose pull                                    # imagen lista de ghcr.io
docker compose run --rm tendrobot --deploy-commands   # registra los /comandos
docker compose up -d
docker compose logs -f                                 # debe aparecer "Logged in as ..."
```

Los comandos globales pueden tardar hasta una hora en aparecer; con
`COMMAND_GUILD_ID=<id del servidor>` se registran solo ahí y aparecen al
instante. Hay que volver a correr `--deploy-commands` cada vez que una
actualización cambie comandos u opciones (presets, efectos…), y recargar Discord
(Ctrl+R).

La imagen tiene la misma visibilidad que el repo: mientras sea privado, hay que
hacer antes `docker login ghcr.io` con un token que tenga `read:packages`.

Para compilar la imagen en vez de descargarla: `docker compose build` en lugar
de `docker compose pull` (tarda varios minutos la primera vez). Cada versión
publicada está en [Releases](https://github.com/Reinharderino/tendrobot-fortran/releases);
para fijar una, cambiar `:latest` por `:1.0.0` (por ejemplo) en `compose.yaml`.

`restart: unless-stopped` lo vuelve a levantar si se cae y al reiniciar el
equipo (con Docker; con Podman, ver abajo).

### Podman con systemd (sin compose)

```sh
podman pull ghcr.io/reinharderino/tendrobot-fortran:latest
podman run --rm --env-file .env ghcr.io/reinharderino/tendrobot-fortran:latest --deploy-commands
sudo cp deploy/tendrobot.container /etc/containers/systemd/   # ajustar las rutas
sudo systemctl daemon-reload && sudo systemctl start tendrobot
```

Si se compila con `podman build`, usar `--format docker` para que se conserve el
`HEALTHCHECK`, y apuntar `Image=` del `.container` a esa imagen. Sin root, el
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
docker compose pull && docker compose up -d           # o: build en vez de pull
docker compose run --rm tendrobot --deploy-commands   # si cambiaron comandos
```

Si YouTube deja de funcionar (403, errores de extracción), lo normal es que haya
que actualizar yt-dlp: esperar una versión nueva de la imagen, o subir `YTDLP_VERSION` y `YTDLP_SHA256` en el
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

## Agradecimientos

Gracias a [Danielxpj/ParaBot](https://github.com/Danielxpj/ParaBot), que sirvió
como guía y punto de partida de este proyecto: la idea, los comandos y el flujo
de la cola nacieron ahí.

## Publicar una versión

Empujar un tag `vX.Y.Z` (`git tag v1.1.0 && git push origin v1.1.0`) dispara
[`.github/workflows/release.yml`](.github/workflows/release.yml): corre los tests,
publica la imagen en `ghcr.io/reinharderino/tendrobot-fortran` con las etiquetas
`X.Y.Z`, `X.Y` y `latest`, y crea el release con las notas generadas de los
commits.

## Licencia

MIT, ver [LICENSE](LICENSE). `third_party/libdave` mantiene sus propias licencias
(en `third_party/libdave/licenses/`).
