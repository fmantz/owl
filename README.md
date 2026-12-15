# owl – keeps an eye on your machine

<p align="center"><img src="assets/owl-logo.svg" alt="owl logo: an owl perched on a terminal prompt" width="220"></p>

A keyboard-driven terminal UI in the style of Midnight Commander. It bundles four system tools in one interface:

1. **Files**: a disk usage browser like `ncdu`. Entries are sorted by size, directory sizes are computed in the
   background. You can delete at once with a confirmation, or collect `rm` commands in a delete script to review
   and run later.
2. **Network**: a host and port scanner (TCP connect, no root needed), plus live traffic per interface and the open
   connections.
3. **Processes**: a process monitor like `htop`, with per-core meters, the last and allowed cores of each process, a
   thread view, and SIGTERM/SIGKILL.
4. **REST**: an OpenAPI client. It discovers Swagger 2.0 and OpenAPI 3.0/3.1 specs (JSON or YAML), lets you browse
   the endpoints, edit and send requests, and export the API as Markdown.

owl is written in Scala 3 and compiled to a single native binary with Scala Native. Every key that works in the
current situation is always shown in the menu bar at the bottom, and `F1` lists them all. The full specification is
in [spec.md](spec.md).

**ℹ️ Note:**
This is a pet project to explore AI, and it's the first time I've used AI agents (Claude Code) to build something. 
I've read through all the code to make sure it doesn't do any serious harm, though I can't take responsibility if 
I missed something.

## Prerequisites

Build:

- Mill: use the `./mill` launcher in the repository. On first run it downloads Mill and the JDK that Mill runs on,
  so you don't need to install a JDK yourself.
- clang/LLVM. Scala Native compiles and links the binary with it.
- The libcurl development package, e.g. `libcurl4-openssl-dev` on Debian/Ubuntu. It provides the curl headers and
  the `libcurl` and `libidn2` libraries for linking.

Runtime (Linux x86-64 with `/proc`):

- libc (glibc)
- libcurl ≥ 7.56, e.g. `libcurl4` on Debian/Ubuntu. The REST client sends HTTP through it. The binary also links
  `libidn2`, which libcurl depends on anyway.

## Build

```sh
./mill owl.nativeLink
```

The binary is written to `out/owl/nativeLink.dest/owl`. Copy it anywhere on your `PATH`.

## Run

```
owl [--feature files|net|proc|rest] [--path <dir>] [--subnet <cidr>] [--ports <spec>] [--host <host[:port]>]
```

All options are optional. They set the start feature and that feature's initial values. Each option also accepts
the `--option=value` form. `-h`/`--help` prints the usage.

| Option                 | Meaning                                                                                       |
|------------------------|-----------------------------------------------------------------------------------------------|
| `--feature <name>`     | Start feature: `files` (default), `net`, `proc` or `rest`                                     |
| `--path <dir>`         | Start directory of Files (default: the current directory)                                     |
| `--subnet <cidr>`      | Subnet to scan in Network, e.g. `192.168.1.0/24`, `/16` or smaller (default: auto-detected)   |
| `--ports <spec>`       | Ports to scan: e.g. `22,80,8000-8100`, `common` (default, about 100 ports) or `all` (1–65535) |
| `--host <host[:port]>` | Target of REST discovery: a host or IP, optionally with a port, or a full spec URL            |

```sh
owl                                                     # Files, in the current directory
owl --path /var/log                                     # Files, in /var/log
owl --feature net                                       # Network, auto-detected subnet, common ports
owl --feature net --subnet 192.168.1.0/24 --ports 22,80,8000-8100
owl --feature=net --ports=all
owl --feature proc                                      # Processes
owl --feature rest                                      # REST: discover specs on localhost
owl --feature rest --host 10.0.0.5:8080                 # REST: look for a spec on one port only
owl --feature rest --host http://localhost:8080/v3/api-docs
```

Invalid `--path`, `--subnet`, `--ports` or `--host` values don't stop owl. The feature starts with its defaults and
shows the error in its status area. An unknown option or feature name exits with code 2 and prints the usage.

- **Network** scans only when you press `[s]` (this host) or `[S]` (the network).
- **REST** starts discovery the first time you open the feature:
  - On localhost, it tries the listening TCP ports from `/proc/net/tcp` and `/proc/net/tcp6`.
  - On any other host, it tries ports 80, 443, 3000, 5000 and 8000–8090.
  - A host with a port is checked on that port only.
  - On each port, it tries `/openapi.json`, `/openapi.yaml`, `/v3/api-docs`, `/swagger.json`, `/v2/api-docs`,
    `/docs/openapi.json` and `/api-docs`, first over HTTP, then over HTTPS.

## Test

```sh
./mill owl.test                                    # all suites
./mill owl.test.testOnly owl.KeyReferenceSuite     # one suite
./mill __.compile                                  # compile only (no clang needed)
```

The tests link a native test binary, so they need clang and the libcurl development package as well.

## Format

```sh
./mill mill.scalalib.scalafmt.ScalafmtModule/reformatAll __.sources     # reformat
./mill mill.scalalib.scalafmt.ScalafmtModule/checkFormatAll __.sources  # check only
```

Enable the versioned pre-commit hook once per clone. It runs the format check and rejects commits with unformatted
sources:

```sh
git config core.hooksPath .githooks
```

## Screen

```
┌─ owl ─ [1] Files ──────────────────────────────────────────────────── 14:02 ─┐
│Name                                        Size    %                         │
│..                                                                            │
│build/                                 411.3 MiB 100% ████████████████████████│
│notes.txt                              293.0 KiB   0%                         │
│                                                                              │
│                                                                              │
├──────────────────────────────┬───────────────────────────────────────────────┤
│ Legend                       │ /data                                         │
│ → [Alt+1] Files              │ Total: 411.5 MiB · 3 items                    │
│   [Alt+2] Network            │ Free: 10.0 GiB                                │
│   [Alt+3] Processes          │                                               │
│   [Alt+4] REST               │                                               │
├──────────────────────────────┴───────────────────────────────────────────────┤
│ [Enter] Open  [Bksp/←] Up  [D] Delete  [d] Script  [r] Rescan                │
│ [↑↓]Move [PgUp/PgDn]Pg [Home/End]End [Alt+1-4]Feat [Tab]Next [F1]Help [q]Quit│
└──────────────────────────────────────────────────────────────────────────────┘
```

- **Menu row 1:** the actions of the current view.
- **Menu row 2:** navigation and the global keys.
- Actions that don't apply right now (e.g. `[D] Delete` on `..`) are shown dimmed and do nothing.
- When a row is too narrow, labels are abbreviated (`[D]Del`), never dropped.
- The legend marks the active feature with `→`.
- Each feature keeps its state when you switch away and back.
- The minimum terminal size is 80×24. Below that, owl shows a "terminal too small" message (`q`, `F10` and `Ctrl+C`
  still quit).

## Keys

`F1` (or `?`) opens the help overlay with every key of the active feature, as listed below. Two rules apply
everywhere:

- **Dialogs and text fields** (confirmations, the settings, prompt and header dialogs, the search field, a field or
  the body being edited) receive every key except `Ctrl+C`. The global keys (`q`, `F10`, `F1`, `?`, `Tab`, `Alt+1`…)
  don't work there: they are typed into the field, do what the tables below say, or nothing. `Esc` closes or cancels
  first.
- **Confirmations** always look the same: `[o] OK  [c] Cancel`. `Esc` cancels as well.

In every text field, typed characters are inserted at the cursor. `←` `→` move the cursor, `Home`/`End` jump to the
start or the end, and `Bksp`/`Del` delete.

### Global

| Key                                   | Action                                                       |
|---------------------------------------|--------------------------------------------------------------|
| `Alt+1` `Alt+2` `Alt+3` `Alt+4`       | Switch to Files, Network, Processes, REST                    |
| `F2` `F3` `F4` `F5`                   | Switch to Files, Network, Processes, REST (alternative)      |
| `Tab` / `Shift+Tab`                   | Next / previous feature                                      |
| `F1` or `?`                           | Show or hide the help                                        |
| `q` or `F10`                          | Quit (not while a dialog or text field has the focus)        |
| `Ctrl+C`                              | Quit immediately, also in dialogs and text fields            |
| `Esc`                                 | Close a dialog or the help, cancel input, go back            |
| `↑` `↓` `PgUp` `PgDn` `Home` `End`    | Move the selection in lists                                  |

While the help overlay is open:

| Key                  | Action                                     |
|----------------------|--------------------------------------------|
| `Esc`, `F1` or `?`   | Close the help                             |
| `↑` `↓`              | Scroll the help                            |
| `PgUp` `PgDn`        | Scroll the help by a page                  |
| `Home` `End`         | Go to the start or the end of the help     |
| `q` or `F10`         | Quit                                       |

`Ctrl+1`…`Ctrl+4` are not used, because most terminals send no distinct code for Ctrl+digit.

### Files

<img src="screenshots/files02.png" alt="screenshot files" width="600">

| Key                    | Action                                                                                      |
|------------------------|---------------------------------------------------------------------------------------------|
| `Enter`                | Open the directory (on `..` go to the parent)                                               |
| `Bksp` or `←`          | Go to the parent directory                                                                  |
| `D`                    | Delete the selected file or directory now, after a confirmation                             |
| `d`                    | Add an `rm` command for the selected entry to the session's delete script, deleting nothing |
| `r`                    | Rescan the current directory and compute its sizes again                                    |
| `↑` `↓`                | Move the selection up or down                                                               |
| `PgUp` `PgDn`          | Move the selection by a page                                                                |
| `Home` `End`           | Go to the first or the last entry                                                           |

Delete confirmation, e.g. `Delete "build/" (1 284 items, 412.3 MiB)?`:

| Key           | Action                         |
|---------------|--------------------------------|
| `o`           | Delete the entry (recursively) |
| `c` or `Esc`  | Keep the entry                 |

- `..` can't be deleted or put into the delete script, and neither can a directory whose size is still being
  computed.
- Symlinks are not followed. They are marked `→`.
- Unreadable entries are greyed out and marked `!`.
- A directory whose size is still being computed shows a spinner.
- Entries in the delete script are marked `×`, in yellow.

#### Delete script

`d` deletes nothing. It appends an `rm` command for the selected entry to the session's delete script,
`delete_files_<session start>.sh`, and shows the number of entries and its full path in the status area. The script is
created on the first `d`, in the directory owl was started from, or else in `$HOME`:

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

Review the script, and check for mounts below the listed directories, before you run it with `bash`: `rm -rf` would
empty a mount added after `d`. [spec.md](spec.md) §2 has the rules for the location, quoting, mount points and editing.

### Network

<img src="screenshots/network01.png" alt="screenshot network" width="600">

| Key           | Action                                                                          |
|---------------|---------------------------------------------------------------------------------|
| `s`           | Scan this host's ports, or stop the running scan                                |
| `S`           | Scan every device in the subnet, or stop the running scan                       |
| `r`           | Clear the results and repeat the last scan, or scan the network if none ran yet |
| `p`           | Edit the subnet and the ports to scan (not while a scan runs)                   |
| `↑` `↓`       | Select the previous or the next host, or scroll its ports if they don't fit     |
| `PgUp` `PgDn` | Move the host selection by a page, or scroll its ports if they don't fit        |
| `Home` `End`  | Select the first or the last host                                               |
| `[` `]`       | Scroll the traffic panel up or down by a page, if it is too long                |

Scan settings dialog (the *Subnet* field, and the *Ports* options `common`, `all` and `custom` with a field for the
custom ports, which can only be edited while `custom` is selected):

| Key                | Action                                                        |
|--------------------|---------------------------------------------------------------|
| `Enter`            | Check and apply the subnet and ports                          |
| `Esc`              | Close without changes                                         |
| `←` `→`            | Move the cursor in the field                                  |
| `←` `→`            | Select the previous or the next ports option, also with Space |
| `↑` or `Shift+Tab` | Go to the previous field                                      |
| `↓` or `Tab`       | Go to the next field                                          |

- `←` `→` move the cursor in the *Subnet* and the custom field, and select the ports option on the options.
- Selecting `custom` moves the focus into its field.
- Invalid input stays in the dialog with an error message, and the invalid field gets the focus.
- Changing the subnet clears the hosts of a network scan; those of a scan of this host stay.
- The scan probes up to 256 connections at once, each with a 500 ms connect timeout.
- The traffic panel refreshes every second.

#### Scanned ports

Both scan modes probe the same ports: `s` probes them on this machine only (its own address on the primary interface
and `127.0.0.1`), and `S` on every device found in the subnet, each listed with its own open ports.

`common`, the default for `--ports` and the *Ports* options, is a built-in list of these 100 TCP ports. Open ports
are shown with the service name from this table, e.g. `22/ssh`.

| Port | Service | Port | Service | Port | Service | Port | Service |
|-----:|---------|-----:|---------|-----:|---------|-----:|---------|
| 7 | `echo` | 427 | `svrloc` | 2049 | `nfs` | 6000 | `x11` |
| 9 | `discard` | 443 | `https` | 2222 | `ssh-alt` | 6379 | `redis` |
| 13 | `daytime` | 445 | `microsoft-ds` | 2375 | `docker` | 6443 | `kube-apiserver` |
| 20 | `ftp-data` | 465 | `smtps` | 2376 | `docker-tls` | 6667 | `irc` |
| 21 | `ftp` | 513 | `login` | 2379 | `etcd` | 7547 | `cwmp` |
| 22 | `ssh` | 514 | `shell` | 3000 | `http-dev` | 8000 | `http-alt` |
| 23 | `telnet` | 515 | `printer` | 3128 | `squid-http` | 8008 | `http` |
| 25 | `smtp` | 543 | `klogin` | 3260 | `iscsi` | 8009 | `ajp13` |
| 37 | `time` | 544 | `kshell` | 3268 | `globalcatldap` | 8080 | `http-alt` |
| 43 | `whois` | 548 | `afp` | 3306 | `mysql` | 8086 | `influxdb` |
| 53 | `domain` | 554 | `rtsp` | 3389 | `ms-wbt-server` | 8088 | `radan-http` |
| 79 | `finger` | 587 | `submission` | 3690 | `svn` | 8291 | `winbox` |
| 80 | `http` | 631 | `ipp` | 4369 | `epmd` | 8443 | `https-alt` |
| 88 | `kerberos` | 636 | `ldaps` | 5000 | `upnp` | 8888 | `http-alt` |
| 106 | `pop3pw` | 873 | `rsync` | 5060 | `sip` | 9000 | `cslistener` |
| 110 | `pop3` | 902 | `vmware-auth` | 5222 | `xmpp-client` | 9042 | `cassandra` |
| 111 | `rpcbind` | 990 | `ftps` | 5269 | `xmpp-server` | 9090 | `prometheus` |
| 113 | `ident` | 993 | `imaps` | 5432 | `postgresql` | 9092 | `kafka` |
| 119 | `nntp` | 995 | `pop3s` | 5601 | `kibana` | 9100 | `jetdirect` |
| 135 | `msrpc` | 1080 | `socks` | 5672 | `amqp` | 9200 | `elasticsearch` |
| 139 | `netbios-ssn` | 1194 | `openvpn` | 5900 | `vnc` | 9418 | `git` |
| 143 | `imap` | 1433 | `mssql` | 5938 | `teamviewer` | 10000 | `webmin` |
| 179 | `bgp` | 1521 | `oracle` | 5984 | `couchdb` | 11211 | `memcached` |
| 199 | `smux` | 1723 | `pptp` | 5985 | `wsman` | 15672 | `rabbitmq-mgmt` |
| 389 | `ldap` | 1883 | `mqtt` | 5986 | `wsmans` | 27017 | `mongodb` |

- **Choose other ports** without rebuilding: start with `--ports`, e.g. `--ports 22,80,8000-8100` or `--ports all`,
  or press `p` and select `all`, or `custom` and enter the ports.
- **Change the built-in list:** edit the `Services.tcp` map in `owl/src/owl/net/Services.scala` and rebuild. Its keys
  are the `common` ports, and its values are the service names.
- **Host discovery** uses its own ports. An address that is not in the ARP cache counts as alive when a TCP connect
  to port 80, 443, 22, 445 or 3389 is answered, in that order. These ports are set in `Scanner.SweepPorts`
  (`owl/src/owl/net/Scanner.scala`). If the first port gets no answer, the ARP cache is checked: an address on the
  link that the kernel could not resolve has no host, so the other ports are skipped.

### Processes

<img src="screenshots/processes01.png" alt="screenshot processes" width="600">

Process list:

| Key            | Action                                                          |
|----------------|-----------------------------------------------------------------|
| `f`            | Show only my own processes, or all again                        |
| `/`            | Search the names and command lines                              |
| `c`            | Sort by CPU%, the busiest first                                 |
| `m`            | Sort by memory (RSS), the largest first                         |
| `Enter`        | Show the command line and the threads of the selected process   |
| `k`            | Send SIGTERM to the process, after a confirmation               |
| `K`            | Send SIGKILL to the process, after a confirmation               |
| `↑` `↓`        | Move the selection up or down                                   |
| `PgUp` `PgDn`  | Move the selection by a page                                    |
| `Home` `End`   | Go to the first or the last entry                               |

Search field (the list is filtered as you type):

| Key       | Action                                     |
|-----------|--------------------------------------------|
| `Enter`   | Keep the search and close the field        |
| `Esc`     | Clear the search and close the field       |
| `←` `→`   | Move the cursor in the field               |

Detail view (command line, and each thread with its TID and current core):

| Key                                  | Action                                               |
|--------------------------------------|------------------------------------------------------|
| `Esc`                                | Back to the list                                     |
| `k` / `K`                            | Send SIGTERM / SIGKILL, after a confirmation         |
| `↑` `↓` `PgUp` `PgDn` `Home` `End`   | Scroll the threads                                   |
| `[` `]`                              | Scroll a long command line up or down by a page      |

Signal confirmation, e.g. `Send SIGTERM to 1234 (nginx)?`:

| Key           | Action           |
|---------------|------------------|
| `o`           | Send the signal  |
| `c` or `Esc`  | Send nothing     |

- The list refreshes every 2 s while the feature is shown.
- The status area shows the active filter and sort, e.g. `Filter: own · Sort: CPU ↓`, and any error from sending a
  signal.

### REST

<img src="screenshots/rest02.png" alt="screenshot rest" width="600">

Discovery, the endpoint tree, the request editor and the response pane all offer these keys:

| Key  | Action                                                                   |
|------|--------------------------------------------------------------------------|
| `r`  | Search the target for specs again and reload the open spec               |
| `h`  | Change the target: a host, host:port or the URL of a spec                |
| `s`  | Export the endpoints of the spec as Markdown, or stop the running export |

Spec list (`host:port – <title> <version>`):

| Key                                  | Action                                    |
|--------------------------------------|-------------------------------------------|
| `Enter`                              | Show the endpoints of the selected spec   |
| `↑` `↓` `PgUp` `PgDn` `Home` `End`   | Move the selection                        |

Endpoint tree (grouped by tag, with a method badge, the path and the summary):

| Key                                  | Action                                                 |
|--------------------------------------|--------------------------------------------------------|
| `Enter`                              | Choose the selected endpoint for the request editor    |
| `Ctrl+S` or `F9`                     | Send the request of the editor                         |
| `Esc`                                | Go back to the list of specs                           |
| `↑` `↓` `PgUp` `PgDn` `Home` `End`   | Move the selection                                     |

Request editor. Its rows are the base URL, the path and query parameters (`*` marks required ones), the headers, the
auth and the JSON body. A parameter whose `$ref` can't be resolved has a read-only `Unresolved` row with the `$ref`, and
an empty body whose `$ref` can't be resolved shows `unresolved: <ref>`:

| Key                                  | Action                                                   |
|--------------------------------------|----------------------------------------------------------|
| `Enter`                              | Edit the selected field; on Auth, change the kind        |
| `Ctrl+S` or `F9`                     | Send the request of the editor                           |
| `a`                                  | Add a header                                             |
| `x`                                  | Remove the selected header                               |
| `t`                                  | Change the auth: none, Bearer token or Basic             |
| `o`                                  | Go to the response, to scroll it                         |
| `Esc`                                | Go back to the endpoint tree                             |
| `↑` `↓` `PgUp` `PgDn` `Home` `End`   | Move between the fields                                  |

A field being edited in place (base URL, a parameter, the token, the user or the password):

| Key       | Action                          |
|-----------|---------------------------------|
| `Enter`   | Keep the new value              |
| `Esc`     | Close without changes           |
| `←` `→`   | Move the cursor in the field    |

The body being edited in place (a multi-line text area):

| Key                         | Action                                       |
|-----------------------------|----------------------------------------------|
| `Ctrl+S` or `F9`            | Keep the text and send the request           |
| `Ctrl+D`                    | Stop editing, keeping the text               |
| `Esc`                       | Close without changes                        |
| `Enter`                     | Start a new line                             |
| `←` `→` `↑` `↓`             | Move the cursor                              |
| `PgUp` `PgDn`               | Move the cursor by a page                    |
| `Home` `End`                | Go to the start or the end of the line       |
| `Tab`                       | Insert two spaces                            |

Header dialog (`a`, or `Enter` on a header; fields *Name* and *Value*):

| Key                                      | Action                                    |
|------------------------------------------|-------------------------------------------|
| `Enter`                                  | Add the header or keep the changes        |
| `Esc`                                    | Close without changes                     |
| `←` `→`                                  | Move the cursor in the field              |
| `↑` `Shift+Tab` / `↓` `Tab`              | Go to the name or the value               |

Response pane (status, duration, size, headers, then the body, pretty-printed if it is JSON):

| Key                  | Action                                    |
|----------------------|-------------------------------------------|
| `o` or `Esc`         | Go back to the request editor             |
| `v`                  | Show or hide the headers                  |
| `Ctrl+S` or `F9`     | Send the request again                    |
| `↑` `↓`              | Scroll by a line                          |
| `PgUp` `PgDn`        | Scroll by a page                          |
| `Home` `End`         | Go to the start or the end                |

Change target prompt (`h`) and Markdown export prompt (`s`):

| Key       | Action                                                                                    |
|-----------|-------------------------------------------------------------------------------------------|
| `Enter`   | Target: check the target and search it for specs. Export: write the file into the working directory |
| `Esc`     | Close without changes                                                                     |
| `←` `→`   | Move the cursor in the field                                                              |

The export proposes `<slugified title>-api.md`, or `api-endpoints.md` if the spec has no title. If the file already
exists, a confirmation `Overwrite "petstore-api.md"?` follows:

| Key           | Action                                |
|---------------|---------------------------------------|
| `o`           | Replace the file with the export      |
| `c` or `Esc`  | Keep the file, export nothing         |

The status area shows how many endpoints a running export has written. A document is cut at 256 MiB: it then ends with a
note saying so, and the status area warns about it. An export stopped with `s` leaves no file and keeps an existing one.

- Requests time out after 30 s.
- Auth values are kept in memory only.
- The REST feature reads and writes no files, except the explicit Markdown export.

## Colours

owl uses the classic Midnight Commander blue theme. It picks the colour depth from the environment:

| Environment                                  | Colours                      |
|----------------------------------------------|------------------------------|
| `COLORTERM=truecolor` or `COLORTERM=24bit`   | true colour (24-bit RGB)     |
| otherwise, `TERM` contains `256color`        | 256 colours                  |
| otherwise                                    | the 16 ANSI colours          |

Most modern terminals set `COLORTERM=truecolor` themselves. To force a mode, set the variables for one run:

```sh
COLORTERM=truecolor owl                    # true colour
COLORTERM= TERM=xterm-256color owl         # 256 colours
COLORTERM= TERM=xterm owl                  # 16 colours
```

The look stays recognisable in every mode. Colour never carries information on its own:

- Bars and meters have a length.
- Statuses carry a symbol: `✓` ok, `!` warning, `✗` error.
- Symlinks are marked `→`, unreadable entries `!`.
- HTTP methods and status codes are written out.

## Limitations

- **No root features.** No ICMP, raw packets or packet capture:
  - Host discovery reads the ARP cache and does a TCP connect sweep. A host that answers on none of the scanned ports
    and is not in the ARP cache is not found.
  - Subnets larger than a `/16` are rejected.
- **Traffic byte counts are per interface** (from `/proc/net/dev`), not per connection or protocol.
- **External `$ref`s are not supported.** Only references inside the spec are resolved; references to other files or
  URLs are shown as unresolved.
- REST requests, collections and history are not saved.
- Linux x86-64 only. No mouse support.

## Logo

The logo in [`assets/`](assets/) (`owl-logo.svg`, and `owl-logo.png` rendered from it) is original artwork made for
this project from basic shapes. It is covered by the project's MIT license, like the code.
