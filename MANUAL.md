# Trndi User Guide - Understanding Your Display

This guide explains the terms and features you'll see when using Trndi in everyday language.

## Table of Contents
- [The Basics](#the-basics)
- [Understanding Your Readings](#understanding-your-readings)
- [Arrows and What They Mean](#arrows-and-what-they-mean)
- [Display Features](#display-features)
- [Alerts and Notifications](#alerts-and-notifications)
- [Settings You Should Know](#settings-you-should-know)
- [Troubleshooting Common Questions](#troubleshooting-common-questions)

---

## The Basics

### What is Trndi?
Trndi is a desktop application that shows your blood sugar (glucose) readings on your computer screen. It connects to your existing glucose monitoring system and displays the information in an easy-to-read format.

**Important**: Trndi is NOT a medical device. Always verify important information with your official CGM device before making medical decisions.

### CGM (Continuous Glucose Monitor)
This is the sensor and system you wear that measures your blood sugar continuously. Examples include Dexcom, FreeStyle Libre, or Medtronic systems. Trndi doesn't replace these - it just shows their data on your computer.

### Where does Trndi get my data?
Trndi can connect to:
- **NightScout** - A website where your CGM data is uploaded (you or your caregiver sets this up)
- **Dexcom Share** - Dexcom's official data sharing service
- **xDrip** - An Android app that can share data over your local WiFi
- **Tandem Source** - Tandem Diabetes management app (_NOTE: Source has a lag! This is not Trndi's fault._)
- **CareLink** - Medtronic's official data sharing service (requires a one-time browser login)
- **FreeStyle Libre** - via LibreLinkUp, Abbott's follower service (sharing must be set up in the LibreLink app first)

---

## Understanding Your Readings

### Blood Sugar Units

#### mmol/L (millimoles per liter)
Used in most countries outside the USA. Typical numbers:
- **Low**: Below 4.0 mmol/L
- **Normal**: 4.0 - 7.8 mmol/L
- **High**: Above 10.0 mmol/L

#### mg/dL (milligrams per deciliter)
Used primarily in the United States. Typical numbers:
- **Low**: Below 70 mg/dL
- **Normal**: 70 - 140 mg/dL
- **High**: Above 180 mg/dL

**Tip**: You can switch between these units in Trndi's settings (right-click menu → Settings → Unit).

### The Number on Your Screen
This is your current blood sugar reading, shown in your preferred unit (mmol/L or mg/dL). The color tells you at a glance if it's in range:
- 🟢 **Green**: Normal range - you're good!
- 🔴 **Red**: High - above your target
- 🟡 **Orange/Yellow**: Low - below your target

The digits are typeset in equal-width cells, so the number does not shift
around as it ticks from `9.9` to `10.0` (see [Hacks](guides/Hacks.md) if you
prefer the font's own spacing).

### The Change Line
The small number in the pill just under the reading (e.g. `0.3` or `11`)
is how much your reading moved over the last five minutes. The little arrow
beside it points the way it went — ▲ rising, ▼ falling, a dash when steady —
so the number itself carries no sign. The
text stays in the quiet sub-text colour while the change is gentle, and takes
the high or low colour when you are rising or falling fast — the same speeds
that give the trend arrow a straight up or down glyph. `--` means there was
no usable previous reading to compare against.

### "Ago" Time
The badge in the top-left corner shows how old the reading is: `3 min` (or
the reading's clock time over a small `last reading` when the timestamp
display is on). Once the next reading is a couple of minutes late the number
turns amber, and hovering over it says so. If this number gets large (like 15 min), it might mean:
- Your sensor lost connection
- Your phone/uploader is offline
- Trndi can't reach the data source

**When to worry**: If it says more than 15-20 minutes ago, check your CGM system.
Once data is stale, this line is replaced by a status card along the bottom of
the window — see [Why is my reading dimmed](#why-is-my-reading-dimmed-with-a-card-at-the-bottom).

**Tip**: Click the "ago" text to see device details — which sensor/device sent the
reading, signal strength and noise (when reported), and how much sensor life is
left. Pump-connected sources (like Tandem or CareLink) also show reservoir
insulin, pump and transmitter battery, and whether insulin delivery is suspended.
Values a source doesn't report are simply left out.

---

## Arrows and What They Mean

### Basic Arrows (Simplified Mode)
When predictions are enabled in short mode, you'll see three basic arrows:

| Arrow | What It Means | What To Do |
|-------|---------------|------------|
| ↗ | **Rising** - Your sugar is going up | Watch it, might need to take action soon |
| → | **Steady** - Staying about the same | Keep doing what you're doing |
| ↘ | **Falling** - Your sugar is going down | Watch it, might need carbs soon |

### Detailed Arrows (Full Set)
If you enable "full arrow set" in settings, you get more precise information:

| Arrow | What It Means | Speed |
|-------|---------------|-------|
| ↑↑ | **Rising Very Fast** | Going up quickly (≥3 mg/dL per minute) |
| ↑ | **Rising Fast** | Going up steadily (≥2 mg/dL per minute) |
| ↗ | **Rising Slowly** | Going up gently (≥1 mg/dL per minute) |
| → | **Steady** | Not changing much (±1 mg/dL per minute) |
| ↘ | **Falling Slowly** | Going down gently (≤-1 mg/dL per minute) |
| ↓ | **Falling Fast** | Going down steadily (≤-2 mg/dL per minute) |
| ↓↓ | **Falling Very Fast** | Going down quickly (≤-3 mg/dL per minute) |

**Why this matters**: Double arrows (↑↑ or ↓↓) mean rapid changes - you should pay extra attention!

---

## Display Features

### The Dots (Trend Graph)
Those small dots you see across the screen show your recent readings over time.
The shaded band behind them is your high/low range, with the two limits written
in small figures at its left edge, so you can see at a glance which readings
fell inside it:
- **Rightmost dot** = Most recent reading (that's now!)
- **Dots to the left** = Your readings going back in time
- **Dot color** = The range that *that* reading fell in (green/red/yellow),
  darkened. Note that out of the box a dot is *not* adjusted to the background
  colour of the moment, so a high dot on a high (yellow) background is hard to
  pick out — if that bothers you, the setting below changes it

Every new reading steps the whole row one slot to the left. The dots slide
there instead of jumping, with the new reading arriving from the right, so you
can see the time pass. Older dots also fade toward the background and get a
little smaller, step by step, so the newest reading stands out and the row
reads as a direction at a glance (see [Hacks](guides/Hacks.md) to turn the
fade off).

**How to use them**: Hover over a dot to see its value and the time it was
measured in a small label above it. Click a dot to show every value beside its
dot, and click again to hide them. A forecast × gets an outlined label instead
of a filled one. (Both are disabled in privacy mode.)

**Connecting the dots**: If you prefer a continuous trace, *Settings → Trend graph →
Draw a line connecting the trend dots* joins the dots with a subtle curve drawn
underneath them. The curve bends smoothly through every dot but never
overshoots one, so it doesn't show a dip or a peak that was never measured. It
wears the dots' own colors, slightly softened: each
dot's color extends halfway toward its neighbors, so the trace switches color
midway between two dots of different ranges. The dropdown next to the option
picks the stroke weight — thin, normal or thick, relative to the dot size.
The second dropdown sets how the dots themselves look while the line is on:
normal, small (beads on the line) or none, for a plain line. With small or no
dots the line also keeps a minimum weight relative to the window height, so it
stays visible when many dots make them tiny. The newest reading always keeps
its full dot so you can see where the trace ends, and hovering or clicking
still works where a hidden dot would be. It turns dotted past a missing reading
(see below) at the height the trace would pass — in a quiet tone, since
a missing reading has no range — and never extends into the predicted ✕ marks:
a forecast is not a measurement.

**Missing readings**: If the sensor skipped a reading between two known ones,
that slot shows a small dotted ring at the height the trace would pass through —
so a sensor gap is visible instead of the dots just sitting further apart. The
ring does not fade or shrink with age like the dots do, so an old gap is as
easy to spot as a recent one. If the connecting line is on,
the line itself turns dotted past the missing reading instead. This
includes the oldest slots when an earlier reading exists beyond the left edge of
the window. Slots are only left truly empty when nothing proves a reading is
missing: before your history starts, or on the right while data is outdated
(the stale warning covers that case). Click or right-click the marker to see when
the missing reading would have been. The markers can be turned off under
*Settings → Trend graph → Mark missing readings*.

**Changing how the dots are coloured**: *Settings → Colors → Backgrounds → Trend
dot coloring*. A preview strip under the options shows how the selected mode
renders the dots on your own colours — on an in-range, a high and a low window —
so you can compare them before saving:
- **Classic** — the look Trndi has always had: a flat darkening of the
  range colour, with the background not taken into account. A dot in the same
  range as the current reading is hard to see. Every mode below fixes that in a
  different way. Existing installations stay on Classic so an upgrade changes
  nothing; new profiles start on *Adapt to background*
- **True colors, outlined** — every dot keeps the exact colour you gave its
  range, and gets a thin black or white rim to make it visible instead. This
  is the only mode where a high dot is still the orange you picked no matter what
  the window is showing: the others have to darken or swap the colour to get it
  clear of the background, and there is no such thing as a dark bright orange.
  The newest reading is marked with a heavier rim rather than by having one
- **Adapt to background** — each dot is lifted off the background only
  as far as it has to be to stay visible. Every range has two colours in your
  palette (its background and the text that sits on it), and the dot is drawn in
  whichever of the two keeps more colour after that lift — so on a high (yellow)
  window a high dot turns deep red-orange and an in-range dot green, instead of
  both fading to the same murky tone. Dots belonging to the range the window is
  *currently* showing get the palette colour untouched instead, because the
  lifted version lands on the big reading and disappears into the digits: on an
  in-range window the in-range dots are near-white, on a low window the low dots
  are near-white, on a high window the high dots are red-orange
- **Lighter** / **Darker** — a deliberate tint toward white or black, still with
  the visibility floor applied so a dot cannot disappear into the background
- **Black or white only** — no range colours at all: every dot is plain black on
  a light window and plain white on a dark one. You can still tell the ranges
  apart, from how high each dot sits and from the coloured bands behind them.
  Pick this if the coloured dots look busy to you, or if the colours aren't
  something you can rely on

**Colour presets**: the *Load color preset…* dropdown on the Colors page fills
the colour pickers with a ready-made palette — **Classic** (the default colours),
**Modern** (a flat-design alternative) or **Color-blind friendly**. The last one
uses colours chosen to stay distinguishable with red-green (and most other)
colour vision deficiencies: lows are blues, highs are yellow/orange, and
neighbouring ranges also differ in brightness so the bands remain readable even
if the hues don't. Loading a preset only fills the pickers — nothing is saved
until you close the dialog, and *Reset* still restores the Classic colours.

**In a narrow window**: If the window gets too small to fit every dot, Trndi thins
them out and draws only every second (or third, …) one, so they never smear
together. The time span shown does not change — you still see the same history you
picked under *Trend window*, just at a coarser resolution — and the most recent
reading is always among the dots kept. Widen the window and the rest come back.

**Mouse wheel**: scrolling anywhere over the window adds or removes dots, one
per notch, and saves the new count as your *Trend window*. A small readout in
the middle of the window says what you have landed on — `Trend: 24 readings ·
2 h` — so a stray touchpad flick never changes the history unnoticed.

### Predictions (Experimental)
When enabled, Trndi can show where your blood sugar might be heading in the next 5-15 minutes.

#### What you'll see:
- **Full mode**: a small strip in the lower-right corner with three cells,
  one each for 5, 10 and 15 minutes ahead. Each cell has a countdown header
  (`+5 min`, counting down between readings) over the arrow and predicted
  value (`↗ 145`). The value takes the high or low colour when the forecast
  leaves your range, so an incoming low stands out.

- **Short mode**: Just an arrow, or one cell with the countdown and value
  - Shows just the 10-minute prediction

- **Dot mode** (*Show predictions as dots on the trend*): Instead of text, three
  small **×** marks continue the trend graph to the right, at 5, 10 and 15
  minutes. Their opacity tells you how much to trust them: the marks fade as
  the forecast confidence drops, and the further-out marks are always drawn a
  little fainter than the 5-minute one. Click a mark to see the exact
  confidence percentage. A mark that predicts a **low** never fades — it's
  drawn at full strength with a heavier stroke, so an incoming low stands out.

**Important**: Predictions are estimates based on your current trend. They don't know about food you just ate, insulin you just took, or exercise. Use them as a guide, not a guarantee! While your data is outdated, predictions are hidden entirely — an old trend can't forecast anything.

### Refresh Countdown Bar
*Settings → Display → Display progress to next update on the left* (also offered
during first-run setup): a slim bar along the window's left edge that fills
from the bottom, drawn in the same ink as the reading on a faint light track,
so the window colour stays the only colour signal.

- The **fill** covers one refresh cycle. It is full exactly when Trndi fetches
  the next reading.
- If the reading runs late, a **warmer fill** rises over the first one from the
  bottom, across the retry window while Trndi keeps trying (it goes away again
  once a reading lands). Both fills only ever rise — nothing jumps back when a
  retry is rescheduled.
- Once the warm fill reaches the top the bar **breathes** until a reading
  arrives.
- When a fresh reading arrives the fill drains down with a short animation.
- While the bar is enabled, the floating window mirrors it as a thin strip along
  its left edge (the strip shows both stages end to end: its first half is the
  cycle, its second half the retry window).

### Night Dimming
*Settings → Colors → Backgrounds → Dim the window at night*: between the hours you
pick, the in-range window blends most of the way to black so a bedside screen
stops lighting the room. Highs, lows, drifting-range tints and the outdated-data
warning always keep their full daytime strength — the dimming only ever applies
while everything is calm, which is what makes it safe to sleep next to.

### Privacy Mode
Hides your actual numbers, showing only dots and arrows. Useful when:
- Screen sharing in a video call
- Someone's watching your screen
- You want less detail at a glance

Enable it by right-clicking → Privacy Mode.

### Hiding Trndi From Screen Sharing
*Settings → Window → Hide Trndi from screen sharing and screenshots* (Windows 10
version 2004 or later, and macOS). You keep seeing Trndi as usual, but when you
share your screen in Teams, Zoom, Meet and similar apps, or record or screenshot
it, the main and floating windows are left out — the others see whatever is
behind them. Nothing has to be switched on before a call.

Good to know:
- The Dock badge, taskbar icon, menu-bar reading and notifications are drawn by
  the system, not by Trndi's windows, so they can still show your reading in a
  full-screen share.
- Your own screenshots leave Trndi out too while this is on.
- On Linux the desktop offers no way to do this, so the setting isn't shown —
  use Privacy Mode instead.

### Time In Range (TIR)
The badge in the top-right corner shows what percentage of time your blood
sugar has been in your target range: the percentage with a small `in range`
caption under it. With *Show mean* on, the average over the same window sits
to its left as `avg 6.4`. The percentage turns green once you are above the
good threshold and red below the bad one; in between it stays in the quiet
sub-text colour. Hover over the badge and the `in range` caption shows where
the rest of the time went instead: `↓3%  ↑12%` means 3% below the range and
12% above it (the mean steps aside meanwhile). A tip names the window it all
covers; click the badge to see how the readings in that window split across
your limits, with the average, lowest and highest. In a
narrow window the `avg` word and then the mean give way so the percentage
always fits.
- **Good**: Above 70% in range
- **Needs work**: Below 70% in range

### Summary Report
*Views → Summary report...* in the right-click menu sums up the readings Trndi
currently holds, which is the last day once the background fetch has run. It opens with the period it covers, how many readings arrived
and how much of the period they actually cover, then a small chart of the shape
of the period, how the readings split across your bands, and the plain numbers:
average, median, spread, variability (CV), the Glucose Management Indicator,
your lowest and highest reading with the time each arrived, how many excursions
past your high and low thresholds there were, and the longest gap in the data.

**Save...** writes the same summary as a plain text file you can keep or send on.

These are descriptive statistics over whatever Trndi has loaded — nothing more.
They are not a medical assessment, the indicator is not a laboratory A1c, and
none of it should be acted on without your official device and your care team.

### History Graph
*Show history* in the right-click menu opens the readings Trndi holds as a
graph. Trndi keeps the last day of readings for this view, the summary report
and the web dashboard, fetched in the background shortly after it connects and
refreshed every half hour, on top of the handful the main window polls for its
dots. The graph shows one dot per reading in its colour, your high/low range
as a shaded band (with your custom range as a deeper band inside it), a line at
each threshold, and the forecast as a dashed line past the last reading. A key
above the plot names the colours; the line under it says how many readings are
in view and the span they cover.

The toolbar picks the time window — **All**, or the last **1h** to **24h**,
counted back from now — and, when your source provides them, switches the
**Basal**, **Insulin** and **Carbs** overlays on and off. Scroll over the plot
to zoom in around the pointer (hold Shift to slide instead), drag it or use the
arrow keys to move through time, and press **Home** or **0** to see everything
again. Hover anywhere over the plot to read the nearest reading's value, time,
change and arrow; click a dot for its full details. **PNG** saves the picture
and **CSV** the readings in view (Ctrl+S also saves the picture). The window
follows your system's light or dark appearance.

---

## Alerts and Notifications

### Visual Alerts
- **Red sidebar**: Your blood sugar is too high
- **Orange sidebar**: Your blood sugar is too low
- **Flashing**: Can be enabled for urgent situations

### Snoozing Alerts
Right-click → *Snooze alerts* pauses the high, low and urgent-low alerts for
15, 30 or 60 minutes; *Resume alerts* in the same menu ends the pause early.
On macOS the same submenu is in the Dock icon's menu, next to *Force Update*,
*Show Floating Window* and *Settings*, so you can snooze without bringing the
window forward. *Quit* in that menu asks the same close-or-minimize question
as the window's close button.
While a snooze is active a purple *Snoozed until hh:mm* chip sits at the top
of the window (beside the connection status if that is showing a problem), so
a silent window is never mistaken for a calm one. Urgent-low alerts can only
be snoozed for a few minutes at a time; the confirmation tells you when they
come back.

One alert type can be paused on its own: the same submenu has *Only outdated
readings*, *Only high* and *Only low*, each for 1, 2 or 4 hours. Changing
sensors is the typical case — the warm-up would otherwise raise *Outdated
readings* every quarter of an hour, and the only way to quiet it was to mute
high and low with it. The chip then reads *Some alerts snoozed until hh:mm*,
the submenu entry shows when its pause ends and offers *Resume these alerts*,
and the status card's expanded row says that outdated-readings alerts are
muted. *Only low* leaves the urgent-low alert running.

### Sound and System Notifications
Can be configured in settings to:
- Play a sound when you go high or low
- Show desktop notifications
- Pause your music (Spotify/Deezer) to get your attention. The player is
  looked for when an alert fires, so it does not need to be running when
  Trndi starts.

### Low Insulin Warnings
If your data source reports the reservoir (Tandem Source, CareLink, or a
Nightscout v3 site whose uploader publishes one), Trndi shows a desktop
notification as the cartridge runs down — once each as it passes 30, 25, 20, 15,
10 and 5 units. Filling the pump arms the warnings again for the new cartridge.

**Where to turn it off**: Right-click → Settings → Alerts page →
Notifications → "Alert me when the pump's insulin is running low"

Other backends do not report insulin at all, so nothing is shown for them. Trndi
is not a medical device — always verify the level on the pump itself.

### Sensor Expiry Warnings
On CareLink — and on a Nightscout v3 site whose uploader states when the session
ends — Trndi shows a desktop notification as the sensor session runs out, once
each at roughly 24, 8, 4, 2 and 1 hours of sensor life left, so a sensor change
lands when it suits you rather than when the sensor decides. Changing the sensor
arms the warnings again for the new session.

**Where to turn it off**: Right-click → Settings → Alerts page →
Notifications → "Alert me when the sensor is about to expire"

Tandem Source does not report sensor life — its CGM data carries no session age
— and neither do the other plain CGM sources (Dexcom, LibreLinkUp, xDrip), so
nothing is shown for those. A Nightscout site only qualifies if something writes
an actual expiry time to it, as xDrip+ does; a sensor *start* on its own is not
enough, since how long a session lasts depends on the sensor. The hours are the
backend's own estimate: treat them as a heads-up, and check the pump or CGM app
for the real figure.

### Pump Battery Warnings
If your data source reports a pump battery (Tandem Source, CareLink, or a
Nightscout v3 site whose uploader publishes one), Trndi shows a desktop
notification as it runs down — once each as it passes 20, 15, 10, 5 and 2
percent. Charging the pump, or fitting a fresh battery, arms the warnings again;
briefly topping it up does not, so a few minutes on the charger will not replay a
warning you have already seen.

**Where to turn it off**: Right-click → Settings → Alerts page →
Notifications → "Alert me when the pump battery is running low"

Other backends do not report a pump battery at all, so nothing is shown for them.
On Nightscout this is the pump's battery only — the phone battery your uploader
also publishes is ignored, since a flat phone is not a flat pump. The percentage
is the pump's own estimate — treat it as a heads-up and check the pump itself
before you rely on it.

---

## Settings You Should Know

### Finding Your Way Around Settings
- The list on the left groups every page; the search box above it narrows the list to pages that mention your word and marks the matching setting on the page.
- The band at the bottom explains whichever setting your mouse is over (or that has keyboard focus). When an explanation is longer than the band, a **More** link opens the full text.
- **OK** saves and closes, **Cancel** closes without saving.

### High and Low Thresholds
These are YOUR personal limits. Everyone's different!
- **Low threshold**: Below this, Trndi shows warnings (e.g., 4.0 mmol/L or 70 mg/dL)
- **High threshold**: Above this, Trndi shows warnings (e.g., 10.0 mmol/L or 180 mg/dL)

**Where to set them**: Right-click → Settings → Glucose & ranges page

### Custom Range (Optional)
Want tighter control? Set a "preferred range" within your safe range:
- Example: Safe range 4-10 mmol/L, preferred range 5-8 mmol/L
- Shows yellow when you're safe but outside preferred range
- To see it as a deeper band in the graph, turn on "Color the graph's background
  with your custom range" under Settings → Colors → Graph (off by default)

### Multi-User Mode
If you need to monitor multiple people (like family members), you can:
1. Set up multiple accounts in Settings → Accounts
2. Start Trndi multiple times - each window picks a different person
3. Each person can have different settings and data sources
> NOTE: On macOS, to start multiple instances of Trndi you need to run ```open -n -a "Trndi"```, in a Terminal. the _-n_ parameter allows for multiple instances.

### Kiosk Mode (dedicated displays)
Running Trndi on a wall display or bedside screen (like a Raspberry Pi)? Start
it with the `--kiosk` command-line flag. Trndi then goes fullscreen by itself,
keeps the computer and screen awake while it runs, and skips the update popup.
See the [display guide](guides/Display.md) for a full walkthrough.
> On macOS, run ```open -a Trndi --args --kiosk``` — the `--args` part passes the flag on to Trndi.

With the *Clock* setting enabled, the time and the reading trade places every
20 seconds: for 5 seconds the time fills the window while the reading moves to
the top. In fullscreen the time rests at the top in between; in a normal window
it only appears for the swap. While data is stale they do not trade places.

---

## Troubleshooting Common Questions

### Why is my reading dimmed, with a card at the bottom?
The reading is older than the freshness threshold (11 minutes by default). Trndi
checks this every few seconds, not only when it fetches, so the card goes up as
soon as the threshold passes. It keeps the last known value on screen but dims
it, and shows a status card along the bottom edge with how long data has been
missing, when the last reading came in, and when the next retry is due.

The card changes as the outage gets longer:
- **Slate** — just past the threshold. A missed reading or two is routine.
- **Amber** — over 30 minutes without data.
- **Red**, with a struck-through clock — over an hour; the card reads
  "Connection lost". At this point the sensor or the follower link is probably
  down rather than just slow.

The small badge at the top tells the two causes apart. When the data source
answers but simply has nothing newer, it reads **No new data** in the card's
colour: your server is fine, and it is the phone, receiver or sensor that has
stopped uploading (warm-up, out of Bluetooth range, app closed). It only turns
red — **Retrying**, **Auth expired**, **Rate-limited** — when Trndi cannot get
an answer from the server at all. Click the badge for the details.

Click the card to expand it for the data source's own message and the threshold
in use. Click again to collapse it.

- **Fix**: Check that your CGM, phone, or uploader is working

### It says "Can't reach the server" right after starting
The data source did not answer when Trndi started — typically Wi-Fi that was
still connecting when you logged in, a DNS hiccup, or a server mid-restart.
Trndi stays open and keeps trying on its own: the card counts down to the next
attempt (5 s, then 10, 20, 40 and finally once a minute), and the badge at the
top reads **Retrying**. Click the card for the data source's own message.
Choose *Refresh* from the menu to try again at once. Nothing to fix unless the
address or login is wrong, in which case open Settings.

A rejected login (wrong access code, API secret, password or token) or a bad
address is a different case: Trndi shows the error and opens Settings, and
quits if you close Settings without changing the data source.

### Why does it say "No data" or "?"
Trndi can't get readings from your data source.
- **Check**: Your internet connection
- **Check**: Your NightScout URL is correct
- **Check**: Your Dexcom/xDrip credentials are correct. For Dexcom, the wrong region is reported as a wrong password; see the [Dexcom guide](guides/Dexcom.md)
- **Check**: For CareLink, the stored token may have expired — accept Trndi's *Log in again* prompt, or click the *Auth expired* badge to bring it back (see the [CareLink guide](guides/CareLink.md))
- **Check**: For FreeStyle Libre, the sharing invitation must have been accepted in the LibreLinkUp app, and Abbott may be waiting for you to accept its terms (see the [LibreLinkUp guide](guides/LibreLinkUp.md))

### The colors don't match my preferences
You might need to set your own thresholds:
- Right-click → Settings → Customization
- Enable "Override official high/low" 
- Set your preferred limits

### Can I make the window bigger/smaller?
Yes! Just resize the window like any other app. Trndi will remember your size if you enable "Remember window size" in Settings.

### Can I move it to a specific screen corner?
Right-click → Position, then choose:
- Bottom Left
- Bottom Right  
- Top Right
- Center
- Custom (you pick)

### What's the difference between the main window and floating window?
- **Main window**: Full featured with all options
- **Floating window**: Smaller, simplified view you can position anywhere
- Both show the same data from your selected account
- Right-click the floating window to set its size, visibility (transparency), font color, an optional clock and whether the change since the previous reading is shown in the bottom-right corner — all choices are remembered between sessions, along with its position
- Click the floating window (without dragging it) to bring the main window back to the front — handy when it has ended up behind other apps

### The app disappeared from my screen!
Right-click the tray icon (near your clock) and select "Show Trndi" or try clicking Reset Position in settings. If the floating window is open, a click on it also brings the main window back.

### How do I know if Trndi is working correctly?
Look for:
- ✅ Current reading matches your CGM device
- ✅ "Ago" time is recent (under 5-10 minutes)
- ✅ Trend arrow makes sense based on recent changes
- ✅ Colors reflect your actual blood sugar level

---

## Quick Tips

### Getting Started
1. Right-click the window for the menu
2. Go to Settings to enter your data source (NightScout URL or Dexcom login)
3. Set your high/low thresholds if needed
4. That's it - readings should start appearing!

### Making It Yours
- **Change colors**: Settings → Colors page
- **Change fonts**: Settings → Display page. The miniature window at the top is
  a live mock of the main screen — it shows your current reading with the
  fonts, colors and dot mode you are picking (before you save), and the
  dropdown next to the font buttons switches it between the in-range, high
  and low looks. Click the reading, arrow or time in the miniature to change
  that item's font
- **Add JavaScript extensions**: See the Extensions guide for advanced features
- **Keyboard shortcuts**: press "i" for Settings, "s" to hear the current reading,
  "f" to toggle fullscreen and Esc to leave it

### Best Practices
- ✅ Keep Trndi running in the background
- ✅ Verify important readings with your official CGM
- ✅ Set alerts for high/low if you want them
- ✅ Update Trndi occasionally (check for new versions)
- ⚠️ Never rely solely on Trndi for medical decisions

---

## Need More Help?

- 💬 Join the [Discord community](https://discord.gg/zYHHDXPHsd)
- 📖 Check the [full documentation](README.md)
- 🐛 Report issues on [GitHub](https://github.com/slicke/trndi/issues)
- 🌍 Help translate Trndi into your language

---

**Remember**: Trndi is a tool to help you see your glucose data more easily. It works alongside your medical devices, not instead of them. Always consult with your healthcare provider about your diabetes management.
