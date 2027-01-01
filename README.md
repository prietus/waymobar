# waymobar

A status bar for Wayland, written and configured in Haskell, in the spirit of
xmobar. It is the native bar for [rivermonad](https://github.com/prietus/rivermonad):
workspaces, layout and window title come straight from rivermonad's IPC
socket, and clicking them acts on rivermonad.

![waymobar with the pill theme: workspaces, layout, network, weather with its popover open, volume, CPU, memory, clock and log out](docs/bar.png)

![The bar in use: the popover of the media player with the cover, the one of the weather, blocks that unfold on a click, the drawer folding its widgets away and the power profile](docs/bar.webp)

*The pill theme from the [example dotfiles](https://github.com/prietus/rivermonad/tree/main/examples/dotfiles)
at scale 2: popovers with the details of the network and the weather, the
log out menu, hover highlights and layouts switched by clicking.
See it in a whole desktop in [rivermonad's demo](https://github.com/prietus/rivermonad#rivermonad).*

* pure-Haskell Wayland client (`Waymobar.Wayland.Wire`, bindings generated
  from the XML in `protocol/`); text is drawn with cairo + pango through a
  small FFI, no GTK
* wlr-layer-shell surface on every output (follows hotplug), with an
  exclusive zone so tiled windows avoid it
* HiDPI: fractional scaling (`wp_fractional_scale_v1` + `wp_viewporter`), or
  integer buffer scale on compositors without it
* mouse: clicks and the wheel, cursor via `wp_cursor_shape_v1`
* system tray (StatusNotifierItem: nm-applet, Telegram, Steam, Discord,
  KDE and Qt apps, Electron, libappindicator...), with their menus shown as
  native popups; a small pure-Haskell D-Bus client, no libdbus
* popup menus for your own widgets too (`clickMenu`)
* reconnects by itself when rivermonad restarts (`mod-q`)
* works on any compositor with layer-shell (the rivermonad widgets just stay
  empty elsewhere)

## Build

Arch Linux and Fedora: build the package from
[packaging/](packaging/README.md); it installs waymobar and the library
your configuration is compiled against.

```sh
cd packaging/arch && makepkg -si                 # Arch
```

From source:

```sh
sudo apt install libcairo2-dev libpango1.0-dev libgdk-pixbuf-2.0-dev libpulse-dev   # plus ghc and cabal-install
cd waymobar
cabal install --lib lib:waymobar  # so ghc can compile your config (--force-reinstalls when upgrading)
cabal install exe:waymobar
```

Start it from your rivermonad config:

```haskell
startupHook = spawnOnce "waymobar"
```

## Configuration

Without a configuration `waymobar` shows the default bar: workspaces and
layout on the left, window title in the middle, CPU, memory, battery and
tray and clock on the right. To change it, write `~/.config/waymobar/waymobar.hs`
(see [examples/waymobar.hs](examples/waymobar.hs)):

```haskell
import Waymobar

main :: IO ()
main = waymobar def
  { font = "JetBrains Mono 10"
  , position = Bottom
  , left = [ workspaces defaultWorkspaces { hideEmpty = True } ]
  , right = [ cpu (\p -> "cpu " ++ show p ++ "%"), clock "%H:%M" ]
  }
```

Like xmonad, `waymobar` rebuilds the file when it changes and runs the
result; `waymobar --recompile` checks it. An executable
`~/.config/waymobar/build` script, if present, is used instead of ghc, with
the output path as `$1` (same convention as rivermonad, e.g. to build with
`cabal exec` against a checkout).

### `Config`

| Field | Default | |
|---|---|---|
| `font` | `"monospace 10"` | pango font description |
| `barHeight` | `0` | logical pixels; 0 = fit the font |
| `position` | `Top` | or `Bottom` |
| `layer` | `TopLayer` | `BackgroundLayer`, `BottomLayer`, `OverlayLayer` |
| `exclusive` | `True` | reserve the bar's space |
| `margins` | `(0, 0, 0, 0)` | space around the bar (top, right, bottom, left); `(0, 1, 0, 1)` lines it up with rivermonad's `gapsWithEdge 1` |
| `bgColor`, `fgColor` | Nord | `#rgb`, `#rrggbb`, `#rrggbbaa` |
| `left`, `center`, `right` | | lists of widgets |
| `widgetSpacing`, `edgePadding` | `12`, `4` | pixels |
| `outputs` | `[]` | only these outputs (`["DP-1"]`); `[]` = all |
| `namespace` | `"waymobar"` | layer-shell namespace |
| `sidePanel` | `Nothing` | a panel hidden at an edge of the screen (see below) |
| `hotCorners` | `[]` | actions for the corners of the screen (see below) |
| `osd` | `Nothing` | an on-screen display for volume, brightness and keyboard layout (see below) |
| `hotCornerDelay` | `250` | milliseconds the pointer rests in a corner before its action runs |
| `hotCornerSize` | `1` | side of the corner's square, in pixels; bigger where the pointer does not stop at the edges (a virtual machine in a window) |

### Widgets

| Widget | |
|---|---|
| `workspaces cfg` | one clickable block per rivermonad workspace; the wheel cycles them |
| `layoutName fmt` | layout of the workspace on this output; click = next layout |
| `logoutButton label` | asks for confirmation, then logs out gracefully: windows are asked to close, and the session ends (back to GDM) once they have; cancelled if one refuses |
| `confirmOnClick label io w` | on left click, a menu asks before running `io` (`confirmOnClick "Reboot" (spawn "systemctl reboot")`) |
| `windowTitle n` | focused window's title, cut to `n` characters |
| `clock fmt` | `formatTime` format, updated on the second |
| `cpu f`, `memory f` | percentages, `f :: Int -> String` |
| `battery f` | `f :: Int -> String -> String` (capacity, status) |
| `command cmd secs` | first line of a shell command, every `secs` seconds |
| `commandReader cmd` | last line printed by a long-running command (markup) |
| `tray defaultTray` | system tray (see below) |
| `volume f` | volume of the default output, live (see below) |
| `taskbar cfg` | the open windows with their icons; click to focus (see below) |
| `notifications cfg` | mako's notifications: new ones, "do not disturb", the recent ones (see below) |
| `network secs f`, `networkHover secs f g`, `wifiMenu w` | connection, Wi-Fi network and signal, IP, traffic; Wi-Fi menu |
| `mpris f`, `mprisHover f g` | the current media player; the second with a popover: the cover and the markup of `g` |
| `weather cfg f` | the current weather, from Open-Meteo (see below) |
| `powerProfile f`, `powerProfileHover f g` | the power profile of power-profiles-daemon; click to switch (see below) |
| `appLauncher cfg label` | a grid of the installed applications, like GNOME's (see below) |
| `withCalendar cfg w`, `calendar cfg f` | the agenda of iCloud, Google, CalDAV and iCal calendars, in a popover under the clock or as a widget (see below) |
| `text markup` | fixed text |
| `periodic secs io` | any `IO String` (`readCommand` gives a command's first line) |

`WorkspacesConfig` (start from `defaultWorkspaces`) has `wsLabel`,
`focusedStyle`, `activeStyle` (shown on this bar's output), `visibleStyle`
(on another output), `hiddenStyle`, `emptyStyle`, `hideEmpty`, `wsPadding`,
`clickAction` (default `FocusWorkspace . wsName`; `ViewWorkspace` for
greedyView) and `scrollCycles`.

Combinators: `colored "#hex"`, `withStyle`, `padded n`, `markup f`,
`hoverMarkup f` (a popover with other markup while the pointer is on the
widget, see below), `spacingAfter n` (that many pixels between the widget
and the next one, in place of `widgetSpacing`), `onClick (\c -> ...)`,
`spawnOnClick "cmd"`. `restartWaymobar` rebuilds the configuration and
starts waymobar again with it (if it fails to build, a notification shows
the error and the bar goes on). Text is pango markup; use `escape` for untrusted
strings.

### Compact blocks

`expandOnHover` keeps a block short until the pointer is on it: what its
markup has after `more` is hidden, and under the pointer the block grows
to show it, pushing its neighbours (over `widgetFade` milliseconds).

```haskell
expandOnHover (cpu (\p -> "cpu" ++ more (" " ++ show p ++ "%")))
```

`expandOnClick` is the same with clicks: a left click opens the block and
it stays open until another one shuts it (the widget's own click handler,
if it has one, gets the other buttons). For a widget that already does
something on a left click, `expandOnButton RightButton` uses another
button, or `remapButton RightButton LeftButton` moves what it did to the
right button: `expandOnClick (remapButton RightButton LeftButton (volume ...))`.

A span of the markup cannot be open across the mark.

### Drawer

`drawer cfg widgets` gives those widgets followed by a handle: a click on
it folds them away, leaving their room to the rest of the bar, and another
brings them back (growing and shrinking over `widgetFade` milliseconds).
It is a list, to splice into a side of the bar:

```haskell
right = [ volume' ]
     ++ drawer defaultDrawer { drawerHandle = \open -> text (if open then "›" else "‹") }
          [ cpu (\p -> "cpu " ++ show p ++ "%"), memory (\p -> "mem " ++ show p ++ "%") ]
     ++ [ clock "%H:%M" ]
```

`drawerStartOpen = False` starts it folded, `drawerHandleFirst = True`
puts the handle before the widgets (for a drawer at the left), and
`drawerName` tells several drawers apart.

### Popovers

A block with hover markup (`hoverMarkup`, `weatherHover`, `networkHover`, `calendarHover`,
or `blockHoverMarkup` in your own widgets) opens a popover under it while
the pointer is on it: a rounded panel with a soft shadow that fades in,
for the details that don't fit in the bar. The markup may have several
lines, and tabs make columns: what follows the first tab of every line
starts at the same place (`"IP address\t192.168.1.115\nRouter\t192.168.1.1"`). The popover takes no input (the pointer stays on the bar), and
moving along the bar switches from one to the next at once.

```haskell
hoverMarkup (const "<b>Log out</b>\nends the rivermonad session") (logoutButton "⏻")
```

A popover can have a picture at the left of its markup, with rounded
corners: `blockHoverImage` (an image file) and `blockHoverImageSize` (64
by default). `mprisHover f g` uses it for the cover of what is playing,
with `g` giving the markup beside it:

```haskell
expandOnClick $ remapButton RightButton LeftButton $
  mprisHover (\m -> "♪" ++ more ("  " ++ escape (mediaTitle m)))
             (\m -> "<b>" ++ escape (mediaTitle m) ++ "</b>\n" ++ escape (mediaArtist m))
```

That one is a note in the bar: a click unfolds the title and another folds
it (the right button plays and pauses). The cover is the player's
`mpris:artUrl` (`mediaArtUrl`); one on the web is fetched once with `curl`
and kept in `~/.cache/waymobar/art`.

It uses `fgColor` and `menuBorder`, and these fields of the configuration:

| Field | |
|---|---|
| `popoverBg` | background; `Nothing` (the default) = `bgColor`. Give an opaque colour if the bar is see-through |
| `popoverRadius` | rounded corners (10) |
| `popoverFade` | milliseconds of the fade (140); 0 = no animation |
| `widgetFade` | milliseconds a widget takes to grow into the bar when it gets something to show, and to shrink out when it has nothing left (200); 0 = no animation |

The shadow and the fade are drawn by waymobar itself, so they look the
same in every compositor.

### Power profile

`powerProfile f` shows the profile of power-profiles-daemon (or
tuned-ppd), over D-Bus on the system bus, and follows changes made
elsewhere (`powerprofilesctl`, GNOME's settings) at once. A left click
moves to the next profile, the wheel goes up and down them, and a right
click opens a menu to pick one. `f` gets `Nothing` when there is no
daemon, or a `PowerState` with `powerActive` (`PowerSaver`, `Balanced`,
`Performance`), `powerAvailable` (performance needs a driver for it) and
`powerDegraded` (why performance is held back, `""` if it is not);
`profileName` says a profile in words. `powerProfileHover f g` adds a
popover with `g`'s markup.

```haskell
powerProfileHover
  (\case
     Nothing -> ""
     Just p -> case powerActive p of
       PowerSaver -> "eco"
       Balanced -> "bal"
       Performance -> "perf")
  (\p -> "<b>" ++ profileName (powerActive p) ++ "</b>")
```

### Application launcher

`appLauncher defaultLauncher label` is a block that opens a grid of the
installed applications on left click, like GNOME's: icon and name, the
one under the pointer lit up, a click starts it. They come from the
`.desktop` files of `~/.local/share/applications` and of every
`applications` directory in `$XDG_DATA_DIRS` (Flatpak's too), read again
every time it opens; those hidden or meant for another desktop
(`NoDisplay`, `OnlyShowIn`...) are left out. They are started with
`gtk-launch`, or from their `Exec` line without it.

```haskell
-- the Arch Linux logo, from the Symbols Nerd Font
appLauncher defaultLauncher { launcherColumns = 7, launcherRows = 6 }
  "<span font_family='Symbols Nerd Font' foreground='#1793d1'>\xf303</span>"
```

| Field | Default | |
|---|---|---|
| `launcherColumns` | `6` | |
| `launcherRows` | `5` | rows shown at once; the wheel scrolls the rest |
| `launcherIconSize` | `48` | logical pixels |
| `launcherTerminal` | `"foot"` | for applications that run in a terminal, when there is no `gtk-launch` |

The grid looks like the menus (`popoverBg`, `menuHighlight`...).
`listApps` and `launchApp` give the applications to other widgets, and
`clickGrid` (in a `Click`) opens any grid of icons under a block:
`IconGrid` with `gridColumns`, `gridRows`, `gridIconSize` and
`gridEntries`, each a `GridEntry` with a label, an optional
`IconSource` and an action.

### Side panel

`sidePanel = Just defaultSidePanel { panelWidgets = [...] }` hides a panel
at an edge of the screen: push the pointer against that edge and it
slides out; it goes away a moment after the pointer leaves it. Its widgets
are stacked like the entries of a menu, one row per block, and it looks
like the menus and popovers (`popoverBg`, `popoverRadius`, `menuBorder`,
`menuHighlight` for the row under the pointer). Menus opened from it
(`clickMenu`, `logoutButton`, `confirmOnClick`) open beside it, and so
does a row's hover markup, in a popover: a column of icons can say what
each one does.

```haskell
sidePanel = Just defaultSidePanel
  { panelWidgets =
      [ onClick (\c -> when (clickButton c == LeftButton) restartWaymobar) (text "Rebuild waymobar")
      , spawnOnClick "rivermonad --recompile && rivermonad --restart" (text "Rebuild rivermonad")
      , logoutButton "Log out"
      , confirmOnClick "Reboot" (spawn "systemctl reboot") (text "Reboot")
      ]
  }
```

| Field | Default | |
|---|---|---|
| `panelEdge` | `RightEdge` | or `LeftEdge` |
| `panelWidgets` | `[]` | its widgets |
| `panelDelay` | `150` | milliseconds the pointer rests at the edge before it opens |
| `panelHideDelay` | `400` | milliseconds after the pointer leaves it before it closes |
| `panelSlide` | `200` | milliseconds of the slide; 0 = no animation |
| `panelRowHeight` | `0` | height of every row in logical pixels (e.g. as wide as the icons' rows, for square buttons); 0 = fit its contents |
| `panelAttached` | `False` | joined to the edge instead of floating beside it: no gap, and where it meets the edge it flares out with inverted corners, as if it grew out of the screen's border; it comes out growing from the edge, too |

Only icons, each with what it does beside it:

```haskell
sidePanel = Just defaultSidePanel
  { panelRowHeight = 42
  , panelWidgets =
      [ hoverMarkup (const "Rebuild waymobar") (onClick (\c -> when (clickButton c == LeftButton) restartWaymobar) (text "\xf0b1"))
      , hoverMarkup (const "Power off") (confirmOnClick "Power off" (spawn "systemctl poweroff") (text "\xf011"))
      ]
  }
```

The edge takes the pointer through a 1 px transparent strip (layer-shell
namespace `waymobar-edge`, the panel is `waymobar-panel`); with
rivermonad's `gapsWithEdge` it covers no window.

### Hot corners

Push the pointer into a corner of the screen, leave it there a moment and
something happens, like macOS's hot corners:

```haskell
hotCorners =
  [ (TopLeftCorner, spawn "fuzzel")        -- the launcher
  , (BottomRightCorner, spawn "locklet")   -- lock the screen
  ]
```

Each corner is a transparent square above everything (1x1, `hotCornerSize`), so it works
over windows too. The action runs once each time the pointer arrives; any
`IO ()` works, e.g. `sendAction (FocusWorkspace "web")` for rivermonad.

### Task bar

`taskbar defaultTaskbar` shows the open windows, from rivermonad's IPC
(rivermonad 0.4.3 or newer), each with its application's icon (from its
desktop file, matched by the window's app id or `StartupWMClass`) and its
title. A click focuses the window (a minimised one comes back to the
current workspace), the middle button closes it, the right button opens a
menu to move it to another workspace or close it.

```haskell
taskbar defaultTaskbar
  { tbScope = ThisWorkspace          -- or AllWorkspaces
  , tbShowHidden = True              -- minimised windows too
  , tbLabel = escape . shorten 20 . winTitle   -- "" for icons only
  , tbFocusedStyle = noStyle { styleBg = Just "#45475a", styleRadius = Just 8 } }
```

### Notifications

`notifications defaultNotifications` follows mako through `makoctl`: a
bell with how many notifications arrived since you last looked (crossed
out in "do not disturb"). A click lists the recent ones, with "Do Not
Disturb", "Show the Last One Again" and "Dismiss All"; the right button
switches "do not disturb" at once; with the pointer on it, a popover lists
the recent ones.

```haskell
notifications defaultNotifications
  { notifLabel = \st -> (if nsDnd st then "🔕" else "🔔")
                         ++ (if nsUnseen st > 0 then " " ++ show (nsUnseen st) else "") }
```

"Do not disturb" is mako's mode `do-not-disturb`; mako's config has to hide
notifications in it (they still go to the history):

```ini
[mode=do-not-disturb]
invisible=1
```

### On-screen display

`osd = Just defaultOsd` shows a box at the bottom of the focused screen for
a moment when the volume, the backlight brightness or rivermonad's
keyboard layout changes, with a level bar for the first two. Nothing has
to call it: waymobar notices the changes itself (the volume through
PulseAudio/PipeWire, the brightness in `/sys/class/backlight`, the layout
from rivermonad's IPC), so the keys that change them stay where they are.

```haskell
  , osd = Just defaultOsd
      { osdBarColor = "#cba6f7"
      , osdVolumeLabel = \muted p -> if muted then "🔇  Muted" else "🔊  " ++ show p ++ "%"
      , osdTimeout = 1500 }
```

`osdVolumeMarkup = Just (\v -> ...)` takes the whole `Volume` instead, for a
label that depends on the output: `volBluetooth v` says whether it is a
Bluetooth device, `volDevice v` is its name.

It takes no clicks and draws like the popovers (`popoverBg`,
`popoverRadius`, `menuBorder`). A widget of your own can show anything in
it with `showOsd` from its `BarEnv`: `showOsd "markup" (Just 0.5)`.

### Icons

Two kinds, both sharp at any output scale:

* **Icon fonts.** Text is drawn with pango, so any glyph of an installed
  font works in any widget: emoji (`"🔊 "`) or [Nerd Fonts](https://www.nerdfonts.com)
  symbols (`"\xf028 "`). With the "Symbols Nerd Font" installed (the
  symbols-only package) fontconfig picks the glyphs from it automatically,
  whatever your text font is. They take the text colour.
  [Material Symbols](https://fonts.google.com/icons) are written by name
  in a span with that font: `<span font_desc='Material Symbols Rounded 14 @FILL=1' rise='-4620'>wifi</span>`
  (the `rise` lowers the icon, bigger than the text, to keep both centred).
  [examples/waymobar.hs](examples/waymobar.hs) has a helper for it that
  scales the icons with the size of the bar's font.
* **Images.** SVG, PNG… files or freedesktop theme icons, rasterized when
  the bar is drawn at the output's real pixel size (cached), so an SVG is
  not blurred on HiDPI outputs. SVG needs gdk-pixbuf's loader
  (`librsvg2-common` on Debian/Ubuntu).

| | |
|---|---|
| `icon "name-or-path"` | just an icon |
| `withIcon "name-or-path" w` | an icon before the widget's text |
| `iconColor "#hex" w` | recolour all its icons (monochrome SVGs) |
| `withIconSize px w` | icon size in logical pixels (default: bar height − 8) |

A path (anything with a `/`, `~/...`, or an image extension) is a file;
anything else is looked up in the icon theme, e.g.
`withIcon "audio-volume-high-symbolic" volume`. `-symbolic` icons take
the text colour. Tray icons from the theme use the same mechanism.

### Styling

Instead of CSS, a `Style` (every field optional) says how a block looks;
the waybar equivalents are in the comments:

```haskell
pill :: Style
pill = noStyle
  { styleFg      = Just "#d8dee9"            -- color
  , styleBg      = Just "#2e3440"            -- background
  , styleBorder  = Just (1, "#434c5e")       -- border: 1px solid
  , styleRadius  = Just 12                   -- border-radius
  , styleMargin  = Just (3, 0)               -- margin: 3px 0 (vertical, horizontal)
  , stylePadding = Just 10                   -- padding: 0 10px
  , styleHover   = Just noStyle { styleBg = Just "#3b4252" }   -- :hover
  }
```

`styleUnderline`/`styleOverline` draw a 2 px line at the bottom/top of the
box. Apply styles with:

| Combinator | |
|---|---|
| `withStyle s w` | `s` over the widget's blocks (its fields win) |
| `baseStyle s w` | `s` under them (the widget's own colours win, e.g. warnings) |
| `groupStyle s w` | one box behind all the blocks of a widget: a pill around the workspace buttons or the tray icons |
| `hoverStyle s w` | merged over a block while the pointer is on it |
| `colored c w`, `padded n w` | shortcuts for the text colour and padding |

The bar itself has `bgColor` (`#rrggbbaa` for transparency: `"#00000000"`
draws only the widgets), `barRadius`, `barBorder` and `margins` (space to
the screen edges, for a floating bar). Per-state styles of `workspaces`
(`focusedStyle`, `activeStyle`, ...) take the same fields, so each
workspace can be a small pill. `urgentStyle` is for a workspace with a
window that wants attention (it rang the bell or asked to be activated:
`wsUrgent`, from rivermonad 0.8.0 on river-fx), and `tbUrgentStyle` for
such a window in the task bar (`winUrgent`):

```haskell
myWorkspaces = groupStyle pill { stylePadding = Just 3 } $ workspaces defaultWorkspaces
  { focusedStyle = wsPill { styleBg = Just "#88c0d0", styleFg = Just "#2e3440" }
  , hiddenStyle  = wsPill { styleHover = Just noStyle { styleBg = Just "#3b4252" } } }
  where wsPill = noStyle { styleRadius = Just 9, styleMargin = Just (6, 1) }

main = waymobar def
  { bgColor = "#00000000", barHeight = 30, widgetSpacing = 6
  , left = [ myWorkspaces ]
  , right = map (baseStyle pill) [ cpu (\p -> show p ++ "%"), clock "%H:%M" ] }
```

Fonts: `font` for the bar, and pango markup for any part of a text
(`<span font='Iosevka 11' weight='bold'>`).

### Volume

`volume f` follows the default output through libpulse, so it is updated
the moment anything changes the volume (keys, pavucontrol, `wpctl`) without
polling. It talks to PipeWire through **pipewire-pulse** (installed by
default on Ubuntu, Fedora and Debian; `pacman -S pipewire-pulse` on Arch),
or to PulseAudio. Without either it falls back to asking WirePlumber with
`wpctl` every 2 seconds.

```haskell
volume $ \case
  Nothing -> ""                                  -- no output: hide
  Just v | volMuted v -> "muted"
         | otherwise  -> "vol " ++ show (volPercent v) ++ "%"
```

(`\case` needs `{-# LANGUAGE LambdaCase #-}` at the top of your config.)
Left click mutes, the wheel changes the volume (`volumeWith
defaultVolume { volStep = 2, volMax = 150 }` to change the step and the
limit). `toggleMute` and `changeVolume` are exported for your own handlers;
`volDevice` is the output's name, `volName` the sink's, and `volBluetooth`
says whether it is a Bluetooth device.

### Network

`network secs f` shows the interface of the default route; `f` gets
`Nothing` when offline, or a `NetInfo` with `netInterface`, `netKind`
(`Wifi`, `Ethernet`, `OtherNet`), `netName` (the Wi-Fi network or the
NetworkManager connection), `netSignal` (Wi-Fi, percent), `netAddress`
(IPv4), `netAddress6` (IPv6, not the link-local one), `netGateway` (the
router), `netFrequency` (Wi-Fi, MHz), `netBitrate` (Wi-Fi link speed,
Mbit/s) and `netRxRate`/`netTxRate` (bytes per second; `formatRate` prints
them). The name, signal, frequency and link speed come from NetworkManager
over the system bus when it runs; the rest from the kernel. On IPv6-only
networks the interface is the one of the IPv6 default route.

```haskell
network 3 $ \case
  Nothing -> "offline"
  Just n -> case netKind n of
    Wifi -> maybe "wifi" escape (netName n) ++ maybe "" (\s -> " " ++ show s ++ "%") (netSignal n)
    _    -> maybe (netInterface n) id (netAddress n)
```

`networkHover secs f g` is the same with a second function, for the markup
of the [popover](#popovers) shown while the pointer is on the widget.
`networkDetails` is a ready-made one: the network and its signal, the band
and channel, the addresses, the router, the link speed and the traffic.

`wifiMenu w` makes a left click on the widget open a menu like the Wi-Fi
one of macOS: the network in use (checked), the other known networks in
range, the rest under "Other Networks", and a switch for the Wi-Fi radio.
Choosing a network connects to it. It needs NetworkManager's `nmcli`; a
network with a password that NetworkManager does not know yet has to be
joined once by other means (`nmcli --ask device wifi connect NAME`).

```haskell
wifiMenu $ networkHover 3 label (maybe "" networkDetails)
  where
    label Nothing = "offline"
    label (Just n) = maybe (netInterface n) escape (netName n)
```

### Weather

`weather cfg f` shows the current weather from [Open-Meteo](https://open-meteo.com)
(free, no API key; fetched with `curl`). Start from `defaultWeather` and
set `weatherLocation`: `City "Madrid"` (Open-Meteo's geocoder),
`Coords 40.42 (-3.70)`, `AutoLocation` (the default: the place of your
public IP address, through ip-api.com), or `GeoClue` (the system's location
service: Wi-Fi, GPS or IP, whatever it has; asked again on every update, so
it follows a laptop around). GeoClue answers waymobar only while an agent runs
(GNOME's, KDE's, or `/usr/lib/geoclue-2.0/demos/agent` elsewhere) or when
`/etc/geoclue/geoclue.conf` has a `[waymobar]` section with `allowed=true`
and `system=true`. `geoclueFix` asks it directly for a `Fix` (latitude,
longitude, accuracy in metres). `weatherUnits` is `Metric` (°C,
km/h) or `Imperial` (°F, mph); `weatherFetch` is where the weather comes
from (`fetchWeather`, Open-Meteo, by default: another service fills a
`Weather` itself, with `httpJsonWith` to fetch its JSON with a header such as
a token); `weatherInterval` defaults to 900 seconds,
and a left click refreshes (`weatherClickRefreshes`). `weatherHover` gives
the markup of the [popover](#popovers) shown while the pointer is on the
widget, for the details that don't fit in the bar.

`f` gets `Nothing` until the first answer (and after a long outage; the
last reading survives short ones), or a `Weather` with `weatherPlace`,
`weatherTemp`, `weatherFeelsLike`, `weatherTempMin`/`weatherTempMax`
(today), `weatherHumidity`, `weatherWind`, `weatherCode` (WMO) and
`weatherIsDay`. `weatherIcon` picks a Nerd Font glyph for the code (day or
night), `weatherEmoji` a colour emoji, and `weatherDescription` says it in
words. `weatherMoon` is the phase of the moon (0 new, 0.5 full), for
`moonIcon` (a Nerd Font glyph, one of 28) or `moonEmoji`: on a clear
night, say, `moonIcon (weatherMoon w)` in place of the icon of the sky.

```haskell
weather defaultWeather
  { weatherLocation = City "Madrid"
  , weatherHover = \w -> "<b>" ++ escape (weatherPlace w) ++ "</b>  " ++ escape (weatherDescription w)
                        ++ "\nfeels like " ++ show (weatherFeelsLike w) ++ "°, "
                        ++ show (weatherTempMin w) ++ "–" ++ show (weatherTempMax w) ++ "°"
                        ++ "\nhumidity " ++ show (weatherHumidity w) ++ "%, wind " ++ show (weatherWind w) ++ " km/h"
  } $ \case
  Nothing -> ""
  Just w -> weatherIcon w ++ " " ++ show (weatherTemp w) ++ "°"
```

### Calendar

`withCalendar cfg w` turns another widget, usually the clock, into a
calendar: with the pointer on it, a popover lists today's events and the
next ones. `calendar cfg f` is a widget of its own, with
`f :: Agenda -> String` for the bar (`""` hides it).

```haskell
withCalendar defaultCalendar
  { calendarAccounts =
      [ ICloud "me@icloud.com" (PasswordFile "~/.config/waymobar/icloud-password")
      , IcsUrl "https://example.org/holidays.ics"
      ]
  }
  (clock "%a %d %b  %H:%M")
```

| Account | |
|---|---|
| `ICloud user secret` | every calendar of the account, with an [app-specific password](https://support.apple.com/102654) |
| `Google user secret` | the main calendar of the account, with an [app password](https://support.google.com/accounts/answer/185833); if Google rejects it, use the calendar's "secret address in iCal format" as an `IcsUrl` |
| `CalDav url user secret` | every calendar of an account on any CalDAV server (Nextcloud, Fastmail, Radicale...) |
| `IcsUrl url` | a read-only iCal address (`https://` or `webcal://`); no user or password |

The secret is `Password "..."` (in the configuration itself),
`PasswordFile "~/path"` (the first line of a file; `chmod 600` it) or
`PasswordCommand "secret-tool lookup service icloud"` (the first line a
command prints), so a configuration can be shared without its passwords.
They reach `curl` through its standard input, never on its command line.

`calendarDays` is how far ahead to look (14), `calendarInterval` the
seconds between updates (600); a left click refreshes
(`calendarClickRefreshes`). Repeating events are expanded and times are
shown in the system's time zone.

`calendarMarkup :: Agenda -> String -> String` rewrites the markup of the
widget wrapped by `withCalendar`, to mark in the bar that there are events:

```haskell
calendarMarkup = \a s -> if null (agendaToday a) then s else s ++ " <span foreground='#f9e2af'>•</span>"
```

`calendarHover :: Agenda -> String` is the popover; the default,
`agendaMarkup`, groups the next ten events under "Today", "Tomorrow" or
their day, each with a dot in its calendar's colour. An `Agenda` has
`agendaNow`, `agendaEvents` (the ones that are not over, soonest first;
`agendaToday` keeps today's), `agendaErrors` (accounts that could not be
read) and `agendaLoaded`; an `Event` has `eventStart`, `eventEnd`,
`eventAllDay`, `eventTitle` and `eventColor`.

### System tray

`tray defaultTray` shows StatusNotifierItem icons. Left click activates the
application (or opens its menu if it only has one), right click opens its
menu, middle click is the secondary action and the wheel scrolls. waymobar
becomes the `org.kde.StatusNotifierWatcher` on the session bus if nothing
else is, so no extra daemon is needed.

`TrayConfig` fields: `trayIconSize` (0 = bar height − 8), `trayPadding`,
`trayIconThemes` (default: the GTK icon theme from gsettings or
`gtk-3.0/settings.ini`, then Adwaita and hicolor), `trayShowPassive` and
`traySymbolicColor` (colour for monochrome `-symbolic` icons). Run with
`WAYMOBAR_DEBUG=1` to trace what the tray does. Old XEmbed-only tray icons
are not supported (that needs X11).

### Menus

A click handler can open a popup menu under its block:

```haskell
power :: Widget
power = onClick (\c -> clickMenu c
  [ menuItem "Lock" (spawn "swaylock")
  , MenuSeparator
  , Submenu "Power"
      [ menuItem "Suspend" (spawn "systemctl suspend")
      , menuItem "Power off" (spawn "systemctl poweroff") ] ])
  (text "⏻")
```

`MenuItem` also has `itemEnabled`, `itemToggle` (a check mark) and
`itemIcon`. Menus look like [popovers](#popovers) (the same rounded panel,
shadow and fade, with `popoverBg`, `popoverRadius` and `popoverFade`), and
use `fgColor`, `menuHighlight` and `menuBorder`. A menu closes when an entry is chosen, when the bar is clicked
or when the pointer leaves it for a moment.

### Writing a widget

A widget is started once and returns what to draw on each output:

```haskell
newtype Widget = Widget { startWidget :: BarEnv -> IO (Output -> IO [Block]) }
```

Fork a thread that updates an `IORef` and calls `redraw env`; the returned
function reads it (it runs on every redraw, so keep it quick). `BarEnv` also
gives `rivermonadState` and `rivermonadDo` (send an `Action`).

## Development

`tools/regen.sh` regenerates `src/Waymobar/Wayland/Protocol.hs` from
`protocol/*.xml`. To test without touching your session, run a headless
river (`WLR_BACKENDS=headless WLR_RENDERER=pixman river -c session.sh` with
a private `XDG_RUNTIME_DIR`) and take screenshots with `grim`.
