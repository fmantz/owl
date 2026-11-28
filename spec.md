# Tool: owl – keeps an eye on your machine (`owl`)

A terminal UI application in the style of Midnight Commander. It bundles four system tools in one keyboard-driven
interface: a disk usage browser, a network scanner, a process monitor and a REST/OpenAPI client.

---

## 1. Global UI

### 1.1 Screen layout

```
┌─ owl ─ [1] Files ─────────────────────────────────────────────── 14:02 ─┐
│                                                                          │
│                     feature content area                                 │
│                                                                          │
├──────────────────────────────┬───────────────────────────────────────────┤
│ Legend                       │ status / messages / progress              │
│ [Alt+1] Files                │                                           │
│ [Alt+2] Network              │                                           │
│ [Alt+3] Processes            │                                           │
│ [Alt+4] REST                 │                                           │
├──────────────────────────────┴───────────────────────────────────────────┤
│ [Enter]Open [Bksp]Up [D]Delete [d]Script [r]Rescan                       │
│ [↑↓]Move [Alt+1-4]Feature [Tab]Next [F1]Help [q]Quit                     │
└──────────────────────────────────────────────────────────────────────────┘
```

- **Title bar (top):** the app name, the active feature, and the clock.
- **Legend (bottom-left, fixed):** lists every feature name with the key that switches to it. The legend is identical in
  every feature, and the active feature is highlighted.
- **Status area (next to the legend):** messages, errors and progress bars of the active feature.
- **Menu bar (bottom two rows, MC style, context-sensitive):** the user never has to remember a key. Every key that
  works in the current situation is always visible here, with its key in brackets, e.g. `[D] Delete`.
  - **Row 1:** the actions of the active feature and its current context.
  - **Row 2:** global and navigation keys (move, switch feature, help, quit).
  - The menu always reflects the **current context**, not just the active feature:
    - In a confirm dialog it shows only `[o] OK  [c] Cancel`.
    - In a text field it shows e.g. `[Enter] Apply  [Esc] Cancel  [←→] Cursor`.
    - In a detail view it shows `[Esc] Back` plus that view's actions.
  - Actions that exist in the feature but don't apply to the selected item (e.g. `[D] Delete` on `..`) are shown
    **dimmed**, so the set of keys stays stable.
  - If a row is too wide for the terminal, entries are abbreviated (`[D]Del`), never dropped. Below the minimum size,
    the "terminal too small" message is shown instead.
  - Every key listed in the per-feature key tables below must appear in the menu bar whenever it is usable.

### 1.2 Global keys

| Key                         | Action                                              |
|-----------------------------|-----------------------------------------------------|
| `Alt+1` … `Alt+4`           | Switch to feature 1 … 4                             |
| `F2` … `F5`                 | Switch to feature 1 … 4 (alternative)               |
| `Tab` / `Shift+Tab`         | Next / previous feature                             |
| `F1` or `?`                 | Help overlay listing all keys of the active feature |
| `q` or `F10`                | Quit (not active while a text field has focus)      |
| `Ctrl+C`                    | Quit immediately                                    |
| `Esc`                       | Close dialog / cancel input                         |
| `↑` `↓` `PgUp` `PgDn` `Home` `End` | Move the selection in lists                  |

> Note: `Ctrl+1..4` was requested originally. Most terminals don't send a distinct key code for Ctrl+digit, so it
> was replaced by `Alt+1..4` and the F-keys.

### 1.3 General behaviour

- On exit, normal or by `Ctrl+C`/crash, the app always restores the terminal (raw mode off, cursor on, alternate screen
  left).
- The layout adapts to terminal resizes (SIGWINCH). The minimum supported size is 80×24. Below that, the app shows a
  "terminal too small" message.
- Every confirmation uses the same dialog style: `[o] OK  [c] Cancel`. `Esc` means cancel.
- Long-running work (directory sizing, network scans, HTTP requests) never blocks the UI. It runs in the background and
  reports progress in the status area.
- Each feature keeps its state (selection, scroll position, scan results) when you switch away and back.
### 1.4 Colour scheme (Classic MC blue)

All colours are defined in one central `Theme` object. UI code refers only to semantic roles, never to raw colours.

| Role                    | Colour                                                          |
|-------------------------|-----------------------------------------------------------------|
| Background              | blue `#0000AF` (ANSI 256: 19, 16-colour fallback: blue)         |
| Normal text             | white                                                           |
| Directories / headings  | bright white, bold                                              |
| Selection bar           | black on cyan                                                   |
| Borders / frames        | cyan                                                            |
| Title bar               | black on cyan, active feature name bold                         |
| Legend: active feature  | yellow, bold                                                    |
| Menu bar: key `[x]`     | black on cyan                                                   |
| Menu bar: label         | white on blue (dimmed entries: grey)                            |
| Dialogs                 | black on light grey, with a red frame for destructive confirmations |
| Text input fields       | black on cyan                                                   |
| Bars / meters           | green < 50 %, yellow 50–80 %, red > 80 %                        |
| Status: ok / warning / error | green / yellow / red (bright)                              |
| Disabled / unreadable   | grey                                                            |
| HTTP method badges      | GET green, POST yellow, PUT blue-cyan, PATCH magenta, DELETE red |
| HTTP status             | 2xx green, 3xx cyan, 4xx yellow, 5xx red                        |

- Uses true colour when the terminal supports it (`COLORTERM=truecolor`), otherwise 256 colours, with a fallback to the
  16 ANSI colours. The look must stay recognisable in every mode.
- Colour is never the only carrier of information. Bars have a length, statuses have text or symbols (`✓`, `!`, `✗`).

### 1.5 Command line

```
owl [--feature files|net|proc|rest] [--path <dir>] [--subnet <cidr>] [--ports <spec>] [--host <host[:port]>]
```

All options are optional. They set the start feature and that feature's initial values.

---

## 2. Feature 1 – Files (disk usage browser)

- Browsing starts in the current working directory, or in `--path`.
- The list shows directories and files together, sorted by **size, largest first**.
  - Directory sizes are computed recursively in the background, like `ncdu`. While a directory is still being
    computed, its row shows a spinner/"…" and the list re-sorts once the size is known.
  - Symlinks are not followed. They are shown with their link size and marked `→`.
  - Unreadable entries are shown, greyed out, with a `!` marker.
- Each row shows the name, the human-readable size (binary units: `B`, `KiB`, `MiB`, `GiB`, `TiB`, one decimal), its
  % of the current directory's total, and a **horizontal bar** proportional to that percentage.
- The status area shows the current path, the total size, the item count, and the free space on the filesystem.

| Key                         | Action                                                                            |
|-----------------------------|-----------------------------------------------------------------------------------|
| `↑` / `↓`                   | Move selection                                                                    |
| `Enter`                     | Open the directory (on `..`: go to the parent)                                    |
| `Backspace` / `←`           | Go to the parent directory                                                        |
| `D`                         | Delete the selected file or directory now (with confirmation)                     |
| `d`                         | Add an `rm` command for the selected entry to the delete script (deletes nothing) |
| `r`                         | Rescan the current directory                                                      |

**Deletion**

There are two ways to delete: `D` deletes at once, after a confirmation; `d` deletes nothing and collects an `rm`
command in the session's delete script, which the user reviews and runs later. Both are disabled where nothing can be
deleted: on `..`, on a directory whose size is not known yet, while a delete runs and while another directory is being
loaded. `d` is also disabled while the previous `d` is still being written.

- **Delete now (`D`):**
  - `D` opens a confirmation dialog with the name, type, size and, for directories, the number of contained items:
    `Delete "build/" (1 284 items, 412.3 MiB)?  [o] OK  [c] Cancel`.
  - `o` deletes the entry, recursively for directories. `c` or `Esc` cancels.
  - Errors such as missing permissions are shown in the status area. A partial failure lists how many entries could
    not be deleted.
  - A delete never empties a mount point: a directory that is one, the selected one or one below it, is left alone and
    counts as failed. So does a directory if that can't be told, e.g. without mount ids (before Linux 5.8) and a
    readable mount table.
- **The delete script (`d`):** `d` asks nothing and deletes nothing. It appends an `rm` command for the selected entry
  to the session's delete script and says so in the status area, with the number of entries in it and the full path of
  the script on the line below, wrapped if it is long (`$HOME` is shown as `~`), e.g. `Added to the delete script
  (3 entries)` and `~/project/delete_files_2026-11-02_10-15-30.sh`. A long path may take the rows of the free space,
  the total and at last the directory while the note is shown.
  - **Name:** one file per owl session, `delete_files_<session start>.sh`, with the session start (when owl started)
    in local time and no colons: `delete_files_2026-11-02_10-15-30.sh`. The file is created on the first `d` only, so
    a session without `d` leaves no file.
  - **Location:** the directory owl was started from (the working directory, not `--path`), else `$HOME` if that
    directory can't be written to or its file system can't keep the file private to the user. A file already at that
    name is never touched; the next place is tried. If neither works, the error is shown in the status area.
  - **Content:** a bash script with a header, written once when the file is created, then one comment line per entry
    with the time, the type, the size if known and the item count of a directory, followed by its `rm` command. The
    file is executable for the user: mode 0744, with the umask narrowing what group and others get.

    ```bash
    #!/usr/bin/env bash
    # Delete script written by owl, session started 2026-11-02 10:15:30.
    # Nothing has been deleted yet. Review the commands, then run:  bash delete_files_2026-11-02_10-15-30.sh
    # Mounts added below a listed directory after it was collected would be emptied: check before running.
    set -u

    # 2026-11-02 10:16:02  directory, 1 284 items, 412.3 MiB
    rm -rf -- '/home/user/project/build'
    # 2026-11-02 10:17:40  file, 2.1 GiB
    rm -f -- '/home/user/Downloads/debian.iso'
    ```

  - **Commands:** directories get `rm -rf --`. Files, symlinks and special files get `rm -f --`; a symlink is removed
    itself, never its target. `--` always ends the options, so a name starting with `-` can't become one.
  - **Mount points:** `rm -rf` does not stop at a mount point, it empties it. A directory that is one, or has one below
    it, when `d` is pressed, however its path is spelled, therefore gets a comment naming it instead of a command, with
    a warning in the status area, and is not counted or marked. So does a directory if that can't be told, e.g. because
    the mount table can't be read. A mount added after `d` can't be seen, so the script's
    header says to check for mounts before running it.
  - **Quoting:** paths are absolute and always quoted: in single quotes, with `'` written as `'\''`. A name with a
    control character (C0, DEL or C1), a format character such as a bidi override, or a line or paragraph separator,
    uses `$'…'` quoting, with those characters as octal escapes of their UTF-8 bytes, so the script stays one command
    per line and reads as what it does. A name that is not valid UTF-8 gets a comment naming it instead of a command, as
    its decoded path could name another file.
  - **Writing:** each `d` appends and flushes at once, so the file is complete even if owl crashes later. Lines already
    in the file are never rewritten or truncated, and owl never writes through a symlink at the script's path. A write
    that fails partway is cut off again. If that fails too, the script has a cut-off line: owl says not to run it and
    appends nothing more to it.
  - **Editing:** the script may be edited or replaced during the session, even by a tool that writes a new file
    (`sed -i`), as long as it stays private to the user; if the edit left no final newline, the next entry still starts
    on its own line. owl refuses to append to a file owned by another user, writable
    by group or others, or with another hard link, so nobody else can swap in a script of their own; the error is shown
    in the status area. If the script is gone, `d` says so and clears the marks, and the next `d` starts a new script.
  - **No duplicates:** `d` on an entry that is already in the script adds nothing and says so: `Already in the delete
    script`, with the path below it. `d` on an entry that got only a comment looks at it again and repeats the warning,
    with no second comment; it adds the command once nothing keeps it out any more.
  - **Marking:** entries in the script are marked `×` before the name, in the warning colour, also after navigating
    away and back, until `d` finds the script gone (see **Editing**).

---

## 3. Feature 2 – Network (hosts, ports, traffic)

Layout: the host/port list on the left, and the traffic panel on the right (about 40% width).

### 3.1 Host and port scan (left)

- **No root required.**
- **Two scan modes.** A scan runs **only when started manually**, never automatically:
  - **`[s]` this host:** probes the selected ports on the machine owl runs on only, with no host discovery and no
    sweep of the subnet. This host is its own IPv4 address on the primary interface (the interface of the detected
    subnet), found in a job from the `/32 host LOCAL` entries of `/proc/net/fib_trie`, plus `127.0.0.1`.
    - It is listed as at most two rows: the own address, and `127.0.0.1` (hostname `localhost`) only when that has an
      open port the own address doesn't also have.
    - If the own address can't be found, only `127.0.0.1` is scanned, and the status area says so.
    - `[s]` works even when no subnet is known.
  - **`[S]` network:** finds every device in the subnet, then probes the selected ports on each device found:
    1. Read known neighbours from `/proc/net/arp`.
    2. Do a TCP connect sweep over every other address of the local subnet. The subnet is auto-detected from the
       primary interface (e.g. `192.168.1.0/24`) and can be overridden.
    3. Probe every live host, the ARP neighbours and the hosts the sweep found, on **all** selected ports, and list
       each one with its own open ports.
    4. Look up hostnames with reverse DNS. If no name is found, only the IP is shown.
  - While either scan runs, `[s]` and `[S]` both **stop** it. `[r]` clears the results and repeats the **last** mode,
    or the network mode if no scan has run yet.
  - Every scan replaces the result list: a scan of this host never mixes with the rows of an earlier network scan, nor
    the reverse. The status area names the mode, e.g. `Scan: done (network) · 12 hosts found` or
    `Scan: done (this host) · 1 host found`.
- **Ports:** both modes probe the same ports, by default `common`, a built-in list of about 100 common ports (e.g. 21,
  22, 25, 53, 80, 110, 143, 443, 445, 3306, 3389, 5432, 6379, 8080, 8443, 9200, 27017, …). The status area shows them,
  e.g. `Ports: common (100 ports)`.
- Results appear as they come in, with a progress bar (`hosts scanned / total`). The scan runs with limited concurrency
  (default 256 open connections) and a short connect timeout (default 500 ms).
- Each host is listed with its IP, hostname, MAC (if it is in the ARP cache), and its open ports with service names
  (`22/ssh`, `443/https`). Hosts are sorted by IP.
- **Restricting the scan:** `[p]` opens a dialog with:
  - Subnet (CIDR), e.g. `192.168.1.0/24`, as a text field.
  - Ports, as radio buttons `(•)`/`( )`: `common` (the default list), `all` (1–65535) or `custom`, with a text field
    for a single port (`22`), a range (`8000-8100`) or a comma-separated mix of both (`22,80,443,8000-8100`). The
    custom field can only be edited while `custom` is selected, and is dimmed otherwise.
  - The dialog opens with the current setting selected: `--ports common` or `all` selects that option, any other
    value selects `custom` with that text.
  - `↑`/`↓` and `Tab`/`Shift+Tab` move between the subnet field, the ports options and the custom field. On the
    options, `←`/`→` and `Space` select the previous or the next one; selecting `custom` moves into its field.
    `Enter` checks and applies, `Esc` cancels.
  - Invalid input (an invalid subnet, or an empty or invalid custom value) is rejected with an inline error message,
    and the invalid field gets the focus.

| Key | Action                                                                           |
|-----|----------------------------------------------------------------------------------|
| `s` | Scan this host (own address and `127.0.0.1`) / stop a running scan               |
| `S` | Scan the network (every device in the subnet) / stop a running scan              |
| `r` | Rescan: repeat the last mode (the network if none ran) with the current settings |
| `p` | Edit the subnet and the ports (common, all or custom) in the settings dialog     |

### 3.2 Traffic panel (right)

- Data comes from `/proc`, so no root and no libpcap are needed. The panel refreshes every second.
- **Per interface** (from `/proc/net/dev`): RX/TX total bytes, current rate (human-readable per second), and a sparkline
  of the last 60 s.
- **Active connections** (from `/proc/net/tcp`, `tcp6`, `udp`, `udp6`): grouped by protocol, with a count per
  protocol. Each connection is listed with its local and remote address:port, its state, and the service/protocol name
  derived from the port (e.g. `443 → https`).
- Limitation: byte counts are per interface, not per connection or protocol.

---

## 4. Feature 3 – Processes

- Data comes from `/proc`. The list refreshes every 2 s.
- **Header meters:** one usage bar per CPU core (like htop), plus memory and swap bars.
- **Process list:** PID, user, name/command, CPU% (with an inline bar), memory (RSS, human-readable and %), thread
  count, **last core** (the CPU the process last ran on, from `/proc/<pid>/stat`), and **allowed cores** (affinity list,
  e.g. `0-7`).
- **Sorting:** by default by CPU%, heaviest at the top. Can be switched to memory.
- **Detail view** (`Enter`): the full command line, and per thread its TID and the core it is currently running on.

| Key      | Action                                                     |
|----------|------------------------------------------------------------|
| `f`      | Toggle filter: show only my own processes (current UID)    |
| `/`      | Search by name. `Esc` clears the search                    |
| `c`      | Sort by CPU%                                               |
| `m`      | Sort by memory                                             |
| `Enter`  | Detail view                                                |
| `k`      | Send SIGTERM to the selected process (confirm `[o]`/`[c]`) |
| `K`      | Send SIGKILL to the selected process (confirm `[o]`/`[c]`) |

- Active filter and sort are shown in the status area, e.g. `Filter: own · Sort: CPU ↓`.
- Errors when sending signals (e.g. permission denied) are shown in the status area.

---

## 5. Feature 4 – REST client (OpenAPI based)

Inspired by [Slumber](https://slumber.lucaspickering.me/), but TUI only. It reads and writes **no files**: no config,
collections or history. The only exception is the explicit Markdown export. Everything shown comes from the OpenAPI
spec it discovers.

### 5.1 Discovery

- **Default target:** localhost.
  1. Find the listening TCP ports on localhost from `/proc/net/tcp` and `tcp6`. For any other host, use the default list
     80, 443, 3000, 5000, 8000–8090.
  2. On each port, try (HTTP, then HTTPS) the paths `/openapi.json`, `/openapi.yaml`, `/v3/api-docs`, `/swagger.json`,
     `/v2/api-docs`, `/docs/openapi.json`, `/api-docs`.
  3. Every spec found is listed as `host:port – <info.title> <info.version>`.
- `[h]` changes the target: enter any host or IP (optionally with port), or a full spec URL.
- **Supported specs:** Swagger 2.0, OpenAPI 3.0 and OpenAPI 3.1, each in **JSON and YAML**. Internal `$ref`s are
  resolved. External `$ref`s are not supported and are shown as unresolved.

### 5.2 Browsing and requests

Layout: the endpoint tree on the left (grouped by tag), the request editor in the middle/top, and the response at the
bottom.

- Endpoints are shown with a coloured method badge (`GET`, `POST`, …), the path and a summary.
- **Request editor:**
  - Path and query parameters, prefilled from the spec (defaults/examples) and marked if required
  - Headers (editable, with add and remove)
  - JSON body, prefilled from the schema example, or a skeleton generated from the schema
  - Auth: none / Bearer token / Basic (kept in memory only)
  - Base URL taken from `servers` (3.x) or `host` + `basePath` (2.0), editable
- **Response:** status code (coloured), duration, size, headers (collapsible), and the body (pretty-printed JSON, raw
  otherwise, scrollable).

| Key      | Action                                                       |
|----------|--------------------------------------------------------------|
| `Enter`  | Select endpoint / edit field                                 |
| `Ctrl+S` or `F9` | Send request                                         |
| `r`      | Refresh: re-run discovery and reload the spec                |
| `h`      | Change host / spec URL                                       |
| `s`      | Export the endpoints as Markdown                             |

### 5.3 Markdown export (`s`)

- Asks for a file name. The proposed default is `<slugified info.title>-api.md` (e.g. `petstore-api.md`), with the
  fallback `api-endpoints.md`.
- The file is written to the **current working directory**. If it exists already: `Overwrite? [o] OK  [c] Cancel`.
- Content: the title, version, description and base URL(s). Then the endpoints grouped by tag. Per endpoint: method,
  path, summary/description, a parameter table (name, in, type, required, description), the request body schema, and
  the responses (status, description, schema).
- On success, the status area shows the absolute path of the written file.

---

## 6. Technical setup

### 6.1 Platform and build

- **Build tool:** Mill 1.3.0, using the `./mill` launcher already in the repository.
- **Language/runtime:** Scala 3.9.0 (LTS) on **Scala Native** (latest stable 0.5.x that supports Scala 3.9). The build
  produces a single native executable `owl`.
- **Target:** Linux x86-64 (AMD64). Required runtime libraries: `libcurl` (for the sttp client on Native) and the
  standard libc.

### 6.2 Libraries

- **[Terminus](https://www.creativescala.org/terminus/)** for terminal access: raw mode, alternate screen, cursor,
  colours and key input. Terminus has no widgets, so owl has its own thin widget layer (list, table, bar, sparkline,
  dialog, text input, menu bar).
- **Scala Toolkit:** `sttp client4` for HTTP, `upickle`/`ujson` for JSON, `os-lib` for files, `munit` for tests.
- **YAML:** a YAML parser that is published for Scala Native (e.g. VirtusLab `scala-yaml`).
- **No Tapir.** owl has no HTTP server, and Tapir's apispec model covers only OpenAPI 3.x. owl uses its own small
  OpenAPI model and parser that handle 2.0, 3.0 and 3.1.
- Low-level Linux functions (`kill`, `getuid`, affinity) go through Scala Native `posixlib`/`extern` bindings.

### 6.3 Architecture

- An event loop that combines key input, resize events, timer ticks and background-task results. The UI state is
  immutable and changed through an `update(state, event)` function, and `render(state)` draws into a screen buffer. Only
  changed cells are written to the terminal.
- Each feature is a module with its own state, update and render functions, and its key bindings for the menu bar and
  help.
- Data sources (`/proc`, file system, network, HTTP) sit behind small interfaces so the logic can be tested with
  fixtures.

### 6.4 Quality

- **Tests:** munit unit tests for all pure logic, run with `./mill owl.test`:
  - Size formatting and sorting, `/proc` parsers (fixture files), CIDR and port-range parsing, service-name lookup
  - OpenAPI parsing (2.0, 3.0, 3.1 fixtures in JSON and YAML, `$ref` resolution) and Markdown export
  - Key decoding (escape sequences → keys) and rendering into an in-memory screen buffer (snapshot style)
  - Menu completeness: for every feature and context (list, dialog, text field, detail view), every active key binding
    appears in the rendered menu bar. The key bindings and the menu come from the same definition, so they can't
    drift apart.
  - Target: about 70% coverage of the non-IO code.
- **Formatting:** scalafmt with a committed `.scalafmt.conf`. A versioned git pre-commit hook in `.githooks/pre-commit`
  runs the scalafmt check through Mill and blocks the commit if files are not formatted. Enable it once with
  `git config core.hooksPath .githooks`, documented in the README.
- **`.gitignore`:** `out/`, `.bsp/`, `.metals/`, `.bloop/`, `.idea/`, `.vscode/`, `*.log`, native build artefacts,
  `*-api.md` exports in the repository root.
- **README:** build, run, key reference, required runtime libraries, and the hook setup.

### 6.5 Design principles

- Keyboard first and discoverable: every usable key is always visible in the context-sensitive menu bar, so nothing
  needs to be remembered. `F1` additionally explains everything.
- Consistent: the same navigation keys, the same confirm dialog (`[o]`/`[c]`) and the same colour scheme and semantics
  (section 1.4) in every feature.
- Responsive: no blocking I/O on the UI thread, and visible progress for anything that takes longer than about 200 ms.

---

## 7. Non-goals

- Features that need root (raw packets, ICMP, packet capture).
- Persisting REST requests, collections or history.
- Platforms other than Linux AMD64.
- Mouse support (may be added later).
