(*
 * This file is part of Trndi (https://github.com/slicke/trndi).
 * Copyright (c) 2021-2026 Björn Lindh.
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, version 3.
 *
 * This program is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program. If not, see <http://www.gnu.org/licenses/>.
 * ---------
 *
 * GitHub: https://github.com/slicke/trndi
 *
 * MODIFICATION NOTICE (GPLv3 Section 5):
 * - 2026-11-04: Added SupportsCaptureExclusion and SetCaptureExcluded
 *   (keep a window out of screen capture); base is a no-op.
 * - 2026-09-27: Added the menu-bar status item contract (SupportsStatusItem,
 *   StatusItemDefault, SetStatusItemMenu, ShowStatusItem, HideStatusItem);
 *   base is a no-op.
 * - 2026-08-21: Structural refactor. SafeThreadJoin/Release moved to the new
 *   trndi.native.threading unit and the Windows-only settings cache into
 *   trndi.native.win, removing this unit's platform {$IFDEF}s (the Haiku
 *   branch inside RequestExWait became the virtual SupportsAsyncRequest).
 *   The contract gained virtual setDarkMode and DetectWSL (the WSL types
 *   are now unconditional) and start/done became virtual. ImportSettings
 *   is a concrete template with Begin/Key/End hooks. FindExecutableInPath
 *   (the shared POSIX PATH walker) is exported here. Dead DWMWA_* consts
 *   removed.
 * - 2026-08-16: The LCL Graphics dependency was replaced by the new
 *   trndi.native.colors unit, which owns the TColor definition (re-exported
 *   here) and the default isDarkMode heuristic. This unit keeps no build-mode
 *   conditionals of its own.
 * - 2026-08-20: Added WipeUserSettings, which deletes every stored key
 *   belonging to one multi-user account (found by prefix via ExportSettings).
 *)

{**
  This base unit defines platform-neutral contracts for native features and
  holds small, safe helpers that can work across platforms. The heavy lifting
  is done in platform units (win/linux/mac) to keep this unit almost free of
  ifdefs. Avoid adding platform-specific code here.
}

unit trndi.native.base;

{$I ../../inc/native.inc}// Depending on your project setup, this may define X_WIN, X_PC, X_MAC, etc.

interface

{**
  @abstract(Base, platform-agnostic contract for native integrations.)

  This unit contains @link(TTrndiNativeBase), an abstract class that defines
  platform-neutral contracts for native features. Concrete implementations live
  in @code(trndi.native.win), @code(trndi.native.linux), and
  @code(trndi.native.mac). Use the façade unit @code(trndi.native) which exposes
  the alias @code(TrndiNative) resolving to the right subclass at compile time.

  Design rules for contributors:
  - Keep this unit free from platform ifdefs as much as possible.
  - Add new cross-platform contracts here; implement per-platform logic in
    platform units.
  - Prefer virtual methods (instance or class) for behavior that varies by
    platform.
  - When porting to a new platform, consider subclassing
    @code(trndi.native.generic)'s TTrndiNativeGeneric (portable INI settings +
    TFPHTTPClient HTTP) instead of this class directly; see the Haiku unit.
}

uses
  Classes, SysUtils, IniFiles, trndi.native.colors, trndi.native.threading,
  SyncObjs, StrUtils;

type
  {** Re-export of @link(trndi.native.colors.TColor) so consumers of this unit
      resolve the colour APIs below without importing the colour unit — or the
      LCL — themselves. @code(TAlignment) needs no such treatment: it comes
      from @code(Classes), which is where the real LCL's own graphics unit
      leaves it too. }
TColor = trndi.native.colors.TColor;

type
  {** WSL version detection result. }
TWSLVersion = (wslNone, wslVersion1, wslVersion2, wslUnknown);
  {** Ternary-style boolean with Unset/Unknown states for user overrides. }
TTrndiBool = (tbUnset, tbTrue, tbFalse, tbUnknown);

  {** How insistent a notification should be. @code(tnuCritical) is for the
      conditions a user must see now — it asks the desktop to show the toast
      through Do Not Disturb and to leave it up until dismissed rather than
      expiring it. Platforms that have no such concept ignore it. }
TTrndiNoticeUrgency = (tnuNormal, tnuCritical);

  {** Callback fired when the OS signals a wake-from-sleep event. Always
      delivered on the main (UI) thread — platform units marshal as needed. }
TTrndiWakeCallback = procedure of object;

  {** Receiver for title-bar colors on platforms whose native decorations
      cannot be tinted: a registered sink (an application-drawn title bar)
      gets the same @code(bg)/@code(text) pair the DWM/Cocoa paths apply
      natively. See @link(TTrndiNativeBase.RegisterTitleColorSink). }
TTitleColorSink = procedure(bg, Text: TColor) of object;
  {** Returns the *current* window handle the sink stands in for. A callback
      rather than a stored handle because the LCL recreates window handles
      (e.g. on BorderStyle changes), which would silently orphan a stored
      value. }
TTitleColorHandleProvider = function: PtrUInt of object;

  {** Information about a WSL environment (Windows Subsystem for Linux). }
TWSLInfo = record
  IsWSL: boolean;       // True when running under WSL
  Version: TWSLVersion; // Detected version (1 or 2) when applicable
  DistroName: string;   // Optional distro name (if available)
  KernelVersion: string;// Kernel string as reported by /proc/version
end;

  {** Enhanced HTTP response with headers, cookies, and redirect information. }
THTTPResponse = record
  Body: string;                  // Response body content
  Headers: TStringList;          // Response headers (key=value)
  Cookies: TStringList;          // Cookies received (Set-Cookie headers)
  StatusCode: integer;           // HTTP status code (200, 302, etc.)
  FinalURL: string;              // Final URL after redirects
  RedirectCount: integer;        // Number of redirects followed
  Success: boolean;              // True if request succeeded
  ErrorMessage: string;          // Error description if failed
end;
  // TrndiNative base contracts
{**
  @abstract(Base class providing contracts for native features.)
  Note: Implement platform-specific behavior in subclasses. Keep the API
  stable; avoid leaking OS details into the base.
}
TTrndiNativeBase = class
private
  cfguser: string;  // User prefix for config

  procedure updateLocale(const l: TFormatSettings);
protected
  fsettings: TFormatSettings;
    // HTTP defaults
  useragent: string;
  baseurl: string;
    // Note: Platform-specific settings storage (e.g., INI on Linux) is managed
    // by each platform unit, not the base class.
  {** Build a storage key. If not @param(global), prepend the current
    @code(configUser) with an underscore. }
  function buildKey(const key: string; global: boolean): string;
protected
    // Stored wake callback; platform overrides invoke this when the OS
    // reports a resume-from-sleep event.
  FWakeCallback: TTrndiWakeCallback;
    // Stored notification-click callback; platform overrides invoke this
    // when the user activates one of Trndi's notifications.
  FNoticeClickCallback: TTrndiWakeCallback;
    // Trend arrow shown next to the badge value ('' = off). Set by the UI
    // before setBadge; platform units decide how to render it (Windows
    // composites it into the taskbar icon, macOS appends it to the dock
    // badge label).
  FBadgeTrend: string;
    {** Parse INI text into an in-memory ini (caller frees); nil for ''. }
  class function ParseImportIni(const iniData: string): TMemIniFile;
    {** Hook run once before the @link(ImportSettings) template walks the
        parsed keys. Default: nothing. }
  procedure ImportSettingsBegin; virtual;
    {** Hook run for each imported key. Default stores via
        @code(SetSetting(key, value, true)) — raw keys, no user scoping,
        which flattens sections (the flat-store platforms carry none). }
  procedure ImportSettingKey(const section, key, value: string); virtual;
    {** Hook run once after the walk. Default: nothing. }
  procedure ImportSettingsEnd; virtual;
public
    // Config
  noFree: boolean;
  noticeDuration: integer;
class var touchOverride: TTrndiBool;
    // Indicates if the user system is in a "dark mode" theme
  dark: boolean;
    // Track if we've shown a TTS error this session to avoid spam
  ttsErrorShown: boolean;

    // Core actions
    {** Speak text using native TTS on the current platform. }
  procedure Speak(const Text: string); virtual; abstract;
    {** Show a desktop notification or equivalent attention cue. }
  procedure attention(topic, message: string); virtual; overload;
    {** As above, but stating how urgent the notice is. Only the platforms
        whose notification system understands urgency act on it (Linux via the
        freedesktop hint); the base implementation drops it and shows a normal
        notification, so callers can always ask. }
  procedure attention(topic, message: string;
    urgency: TTrndiNoticeUrgency); virtual; overload;
    {** Take down the critical notice raised by @link(attention) once the
        condition behind it is over, so a desktop that keeps critical notices
        up until dismissed does not leave a stale alert on screen. No-op where
        notices expire by themselves. }
  procedure withdrawAttention; virtual;
  {**
    Send an HTTP request to the configured @code(baseurl).
    @param(post) True for POST, False for GET.
    @param(endpoint) Relative endpoint to append to baseurl.
    @param(params) Query string pairs like 'key=value' (GET or POST).
    @param(jsondata) Optional JSON payload for POST.
    @param(header) Optional single header string 'Key=Value'.
    @param(prefix) True to prefix endpoint with baseurl.
    @returns(Response body or error message.)
  }
  function request(const post: boolean; const endpoint: string;
    const params: array of string; const jsondata: string = '';
    const header: string = ''; prefix: boolean = true): string; virtual;
  
  {**
    Enhanced HTTP request with full OAuth2 support.
    @param(post) True for POST, False for GET.
    @param(endpoint) Full URL or relative endpoint.
    @param(params) Query string pairs like 'key=value'.
    @param(jsondata) Optional JSON payload for POST.
    @param(cookieJar) Cookies to send (will be updated with received cookies).
    @param(followRedirects) True to automatically follow 302/301 redirects.
    @param(maxRedirects) Maximum number of redirects to follow (default 10).
    @param(customHeaders) Additional headers as TStringList (key=value).
    @param(prefix) True to prefix endpoint with baseurl.
    @returns(THTTPResponse with body, headers, cookies, and redirect info.)
  }
  function requestEx(const post: boolean; const endpoint: string;
    const params: array of string; const jsondata: string = '';
    cookieJar: TStringList = nil; followRedirects: boolean = true;
    maxRedirects: integer = 10; customHeaders: TStringList = nil;
    prefix: boolean = true): THTTPResponse; virtual;
  {** Run the platform `requestEx` implementation on a background thread and
      wait for the result with a timeout. This preserves synchronous caller
      semantics without busy polling. Returns a THTTPResponse; on timeout the
      returned record has `Success = false` and `ErrorMessage = 'timeout'.`
      After a timeout the worker gets `GraceMs` more to finish before being
      abandoned (detached, self-freeing); that wait adds to the caller's
      worst-case latency, so latency-sensitive callers pass a small value. }
  function RequestExWait(const post: boolean; const endpoint: string;
    const params: array of string; const jsondata: string = '';
    cookieJar: TStringList = nil; followRedirects: boolean = true;
    maxRedirects: integer = 10; customHeaders: TStringList = nil;
    prefix: boolean = true; TimeoutMs: cardinal = 5000;
    GraceMs: cardinal = 5000): THTTPResponse;
    {** True when @link(RequestExWait) may run requestEx on a worker thread
        (the default). A platform that cannot host worker threads safely
        overrides this to return False, and RequestExWait then calls
        requestEx inline on the caller's thread — TimeoutMs and GraceMs are
        accepted but ignored on that path. }
  class function SupportsAsyncRequest: boolean; virtual;

    // Settings API
    {** Store a non-user-scoped key (global). }
  procedure SetRootSetting(keyname: string; const val: string);
    {** Store a string value under @param(keyname). @param(global) bypasses user scoping. }
  procedure SetSetting(const keyname: string; const val: string;
    global: boolean = false); virtual; abstract; overload;
    {** Store an integer value under @param(keyname). @param(global) bypasses user scoping. }
  procedure SetSetting(const keyname: string; const val: integer;
    global: boolean = false); overload;
    {** Store a bool value, represented by @param(a)/@param(b), under @param(keyname). @param(global) bypasses user scoping. }
  procedure SetSetting(const keyname: string; const val: boolean;
    global: boolean = false); overload;
    {** Store a float setting (using '.' decimal separator). }
  procedure SetFloatSetting(const keyname: string; const val: single; const global: boolean = false); overload;
    {** Store a boolean setting (serialized as a/b). }
  procedure SetBoolSetting(const keyname: string; const val: boolean; const a,b: string; const global: boolean = false);
    {** Store an alignment setting. }
  procedure SetAlignmentSetting(const keyname: string; val: TAlignment; const global: boolean = false);
    {** Store an array as CSV. }
  procedure SetCSVSetting(const keyname: string; const val: TStringArray; const global: boolean = false);
    {** Store a color value (TColor serialized as integer). }
  procedure SetColorSetting(const keyname: string; val: TColor);
    {** Store a WChar (WideChar serialized as string). }
  procedure SetWideCharSetting(const keyname: string; val: WChar);
    {** Retrieve a stored color or @param(def) if missing. }
  function GetColorSetting(const keyname: string; const def: TColor = $000000): TColor;
    {** Retrieve a stored WChar or @param(def) if missing. }
  function GetWideCharSetting(const keyname: string;
    const def: WChar = WChar($2B24)): WChar;
    {** Delete a key (optionally global) from storage. }
  procedure DeleteSetting(const keyname: string; global: boolean = false);
    virtual; abstract;
    {** Delete a non-user-scoped key. }
  procedure DeleteRootSetting(keyname: string);
    {** Delete every stored setting belonging to the multi-user account
      @param(username) — i.e. all keys written while @code(configUser) was that
      name. Does nothing for an empty name (the default account's keys carry no
      prefix, so they cannot be told apart from root keys). }
  procedure WipeUserSettings(const username: string);
    {** Read a non-user-scoped key or default. }
  function GetRootSetting(const keyname: string; def: string = ''): string;
    {** Read a string setting or default. Empty is a valid value, @link(GetSettingEx) handles empty values as default; honor @param(global) scoping. }
  function GetSetting(const keyname: string; def: string = '';
    global: boolean = false): string; virtual; abstract;
    {** Read a char setting (first character), or @param(def). }
  function GetCharSetting(const keyname: string; def: char = #0): char;
    {** Read an integer setting or @param(def). }
  function GetIntSetting(const keyname: string; def: integer = -1): integer;
    {** Read a single-precision float setting or @param(def). }
  function GetFloatSetting(const keyname: string; def: single = -1): single;
    {** Read an alignment setting or @param(def). }
  function GetAlignmentSetting(const keyname: string; def: TAlignment = taCenter): TAlignment;
    {** Read a boolean setting or @param(def). Accepts 'true'/'false'. }
  function GetBoolSetting(const keyname: string; def: boolean = false): boolean;
    {** Reload settings backend state (if any). }
  procedure ReloadSettings; virtual; abstract;
    {** Read setting, empty will return default. }
  function GetSettingEx(const keyname: string; def: string = '';
    global: boolean = false): string;
  {** Read setting, return true/false if it exists. }
  function TryGetSetting(const keyname: string; out res: string;
    global: boolean = false): boolean;
  {** Read settings list, return true/false if it exists. }
  function TryGetCSVSetting(const keyname: string; out res: TStringArray;
    global: boolean = false): boolean;
    {** Compare a setting to a value. }
  function CheckSetting(const keyname: string; def: string; match: string;
    global: boolean = false): boolean; virtual;

    {** Export all settings to INI format string. }
  function ExportSettings: string; virtual; abstract;
    {** Import settings from INI format string. The base implementation is a
        template: parse, then walk every section/key through the protected
        Import* hooks. Backends whose store keeps sections (the shared INI
        store) override the whole method instead. }
  procedure ImportSettings(const iniData: string); virtual;

    // Theme/Env
    {** Determine if the OS/theme uses a dark appearance. Platforms override. }
  class function isDarkMode: boolean; virtual;
    {** Forget any cached theme probe so the next @link(isDarkMode) asks the
        desktop again. Called on resume-from-sleep; a no-op on platforms whose
        detection is cheap enough not to cache. }
  class procedure InvalidateThemeCache; virtual;
    {** Ask the platform to apply a dark appearance. @param(winHandle) is the
        native window handle for platforms that theme per-window (Windows
        DWM); 0 targets nothing/the app default — the same PtrUInt
        convention as @link(SetTitleColor). Platforms without programmatic
        dark-mode switching ignore both parameters and return False.
        @returns(True when a change was applied.) }
  class function setDarkMode(winHandle: PtrUInt = 0;
    Enable: boolean = true): boolean; virtual;
  {** Check whether native text-to-speech is available on this platform. }
  class function SpeakAvailable: boolean; virtual;
  {** Returns the name of the software used for speech on this platform (e.g., 'spd-say', 'SAPI', 'say'). }
  class function SpeakSoftwareName: string; virtual;
  {** Return a best-effort window manager name for the current platform.
      Examples: 'openbox', 'WindowServer', 'Windows Desktop', or empty string when unknown. }
  class function GetWindowManagerName: string; virtual;
  {** Check if the window manager is a tiling WM/compositor (sway, i3,
      Hyprland, …) where minimize/maximize buttons have no meaning. }
  class function nobuttonsVM: boolean; virtual;
  class function DetectTouchScreen(out multi: boolean): boolean; virtual;
    {** Detect if the device has a touchscreen and whether it's multi-touch. }
  class function HasTouchScreen(out multi: boolean): boolean;
  class function HasTouchScreen: boolean;

    {** Fill a buffer with cryptographically secure random bytes.

        The base implementation reads /dev/urandom, which serves every POSIX
        target; Windows overrides with RtlGenRandom. Never falls back to a
        predictable generator: callers use this for security-sensitive values
        (the extension layer's WebCrypto getRandomValues shim), so silently
        weak randomness would be worse than none. Always check the result.

        @param(Buf)   Destination buffer, at least @code(Count) bytes.
        @param(Count) Number of bytes to write.
        @returns(True only when @code(Count) secure bytes were written.) }
  class function GetRandomBytes(Buf: PByte; Count: integer): boolean; virtual;

    {** Monotonic clock in microseconds, for elapsed-time measurement.

        The value has no meaning in absolute terms; only differences do. It
        never goes backwards across wall-clock changes. Platforms override
        with a real high-resolution counter; the base implementation falls
        back to the millisecond tick count scaled to microseconds. }
  class function MonotonicMicroseconds: int64; virtual;
    {** Simple HTTP GET helper; platform units implement. }
  class function getURL(const url: string; out res: string): boolean; virtual; abstract;
    {** Simple HTTP POST helper; platform units implement.
        @param(url) Full URL to POST to.
        @param(body) Request body (typically JSON).
        @param(contentType) Value for the Content-Type header (e.g. 'application/json').
                            Pass an empty string to omit.
        @param(res) Response body on success, error message on failure.
        @returns True on success. }
  class function postURL(const url: string; const body: string;
    const contentType: string; out res: string): boolean; virtual; abstract;
    {**
      Attempt an HTTP GET through an explicit proxy (no automatic fallback).
      
      This is intended for UI "Test proxy" actions where we want to know if
      the configured proxy itself works.

      @param(url) URL to request.
      @param(proxyHost) Proxy hostname (or host:port). Empty means "no proxy".
      @param(proxyPort) Optional proxy port (string, numeric).
      @param(proxyUser) Optional proxy username.
      @param(proxyPass) Optional proxy password.
      @param(res) Response body on success or error message on failure.
      @returns True on success, False on failure.
    }
  class function TestProxyURL(const url: string; const proxyHost: string;
    const proxyPort: string; const proxyUser: string; const proxyPass: string;
    out res: string): boolean; virtual;
  class function GetOSLanguage: string; virtual;
  class function HasDangerousChars(const FileName: string): boolean; virtual;
    {** Detect Windows Subsystem for Linux. Base: not WSL — only the Linux
        unit overrides with a real probe, so call sites need no platform
        conditionals. }
  class function DetectWSL: TWSLInfo; virtual;
    // Notifications
    {** True if a native notification system is available (override per platform). }
  class function isNotificationSystemAvailable: boolean; virtual;
  {** Identify the notification backend in use on this platform.
      Examples: 'notify-send', 'dbus', 'gdbus', 'WinRT-Toast', 'NSUserNotification',
      'none', 'unknown'.
      Platforms should override to provide a concrete value. }
  class function getNotificationSystem: string; virtual;
    {** Alias for readability: forwards to @link(isNotificationSystemAvailable). }
  class function HasNotifications: boolean;
    {** Detect if a global menu exists (top bar). }
  class function HasGlobalMenu: boolean; virtual;
    // Auto-start on login
    {** Whether the platform supports an OS-managed start-on-login mechanism.
        The settings UI uses this to hide/disable the toggle on platforms that
        cannot implement it. Default: False. }
  class function AutoStartAvailable: boolean; virtual;
    {** True when the application is currently registered to start at user
        login. Default: False (treated as "not registered"). }
  class function GetAutoStart: boolean; virtual;
    {** Register or unregister the application for start-on-login.
        @param(Enable) True to enable, False to disable.
        @returns True when the requested state has been applied. }
  class function SetAutoStart(Enable: boolean): boolean; virtual;
    {** Keep the system and display awake while enabled (kiosk mode): inhibit
        idle sleep, screen blanking and the screensaver as far as the platform
        allows. Best-effort — a platform that cannot inhibit simply stays a
        no-op, and callers must not rely on it having worked. Pass False to
        release; platform overrides also release on Destroy so an inhibition
        never outlives the process. }
  procedure SetKeepAwake(Enable: boolean); virtual;
    // Lifecycle and UI
  destructor Destroy; override;
    {** Optional startup hook; platform units may override. }
  procedure start; virtual;
    {** Optional shutdown hook; platform units may override. }
  procedure done; virtual;
    {** Register a callback to be fired on OS wake-from-sleep. Only one
        callback may be active at a time; a second call replaces the first.
        Pass @code(nil) (or call @link(UnregisterWakeCallback)) to stop
        listening. Platform units override to subscribe to the appropriate
        OS event (Windows: WM_POWERBROADCAST, macOS: NSWorkspaceDidWake,
        Linux: org.freedesktop.login1 PrepareForSleep). The base
        implementation just stores the callback so a no-op platform still
        compiles. }
  procedure RegisterWakeCallback(const Callback: TTrndiWakeCallback); virtual;
    {** Stop listening for wake events and clear the registered callback. }
  procedure UnregisterWakeCallback; virtual;
    {** Register a callback fired when the user clicks (activates) one of
        Trndi's notifications. Only one callback may be active at a time; a
        second call replaces the first, and @nil unregisters. Best-effort:
        the base implementation just stores the callback, and platforms whose
        notification path cannot report activation never fire it (Linux fires
        it on the freedesktop @code(ActionInvoked) signal when notifications
        go over D-Bus). }
  procedure RegisterNoticeClickCallback(const Callback: TTrndiWakeCallback); virtual;
    {** Signal the start of a long-running update operation; platform units may
        show a progress indicator (taskbar, dock, etc.). Default no-op. }
  procedure updateBegin; virtual;
    {** Signal completion of a previously started update operation. Default no-op. }
  procedure updateDone; virtual;
    // Badge: provide a convenience overload and a virtual full version
    {** Trend arrow to show alongside the badge value; '' disables it. }
  property badgeTrend: string read FBadgeTrend write FBadgeTrend;
    {** Convenience overload for drawing a badge on the app icon/tray. }
  procedure setBadge(const Value: string; badgeColor: TColor); overload;
    {** Platform override for badge rendering control. }
  procedure setBadge(const Value: string; badgeColor: TColor;
    badge_size_ratio: double; min_font_size: integer); virtual; overload;
    {** Start flashing the badge (platform may animate icon). Base no-op. }
  procedure StartBadgeFlash(const Value: string; badgeColor: TColor;
    DurationMS: integer = 10000; CycleMS: integer = 400); virtual;
    {** Stop any active badge flashing and restore a static badge. Base no-op. }
  procedure StopBadgeFlash; virtual;

    // Desktop-indicator cache helpers (GNOME/KDE)
    {**
      Write extra metadata for desktop indicators that read the cache file
      (e.g. GNOME top-bar / KDE plasmoid). Platforms may override.

      @param(Value) The display value (same as badge text).
      @param(ReadingTime) Timestamp of the underlying reading.
      @param(FreshMinutes) Max age (minutes) before data is considered stale.
    }
  procedure WriteCurrentIndicatorCache(const Value: string;
    const ReadingTime: TDateTime; FreshMinutes: integer); virtual;
    {** Set native window titlebar colors if supported. The base
        implementation consults the sink registry (see
        @link(RegisterTitleColorSink)): when a registered application-drawn
        title bar answers for @param(form) the colors are routed to it and
        @true is returned. Platforms with real native support (Windows/macOS)
        override this and never consult the registry. }
  class function SetTitleColor(form: PtrUInt; bg, Text: TColor): boolean; virtual;
    {** True when this platform can keep a window out of screen sharing and
        screenshots (see @link(SetCaptureExcluded)). Base: @false. }
  class function SupportsCaptureExclusion: boolean; virtual;
    {** Keep the window @param(form) (an LCL form handle) out of screen
        sharing, recordings and screenshots while it stays visible on the
        local screen, or let it be captured again when @param(exclude) is
        @false. The setting belongs to the native window, so call it again
        whenever the handle is recreated.
        @returns(@true if the request was applied; base: @false) }
  class function SetCaptureExcluded(form: PtrUInt; exclude: boolean): boolean; virtual;
    {** True when this platform cannot decorate/tint native title bars and the
        application should draw its own bar (Linux/BSD under Wayland, where the
        compositor owns the decorations — excluding tiling compositors, which
        intentionally draw no titlebar at all). Base: @false. }
  class function NeedsCustomTitleBar: boolean; virtual;
    {** True when running inside a Wayland session (Linux/BSD override) with
        the toolkit actually on the Wayland backend — an app forced onto
        XWayland gets X11 window management and answers @false. Wayland
        compositors ignore application requests such as stay-on-top, so UI
        that offers those can warn. Base: @false. }
  class function IsWaylandSession: boolean; virtual;
    {** Route future @link(SetTitleColor) calls for the window identified by
        @param(provider) to @param(sink) instead of the (unsupported) native
        path. Re-registering the same sink replaces its provider. }
  class procedure RegisterTitleColorSink(const provider: TTitleColorHandleProvider;
    const sink: TTitleColorSink);
    {** Remove a previously registered sink; safe to call when not registered. }
  class procedure UnregisterTitleColorSink(const sink: TTitleColorSink);
    {** True when the platform renders the active multi-user name as a native
        title-bar badge in place of the "[name] Trndi" caption prefix.
        Base: @false. }
  class function SupportsUserBadge: boolean; virtual;
    {** Show a clickable title-bar badge carrying @param(nick), painted in
        @param(bg)/@param(textColor); a @param(bg) of clNone means the account
        has no colour and leaves the look to the platform. @param(onClick) fires on the main thread
        when the badge is clicked. @returns(@true when the badge was shown.)
        Base: no-op returning @false. }
  function ShowUserBadge(const nick: string; bg, textColor: TColor;
    const onClick: TTrndiWakeCallback): boolean; virtual;
    {** Remove any active user badge. Base: no-op. }
  procedure HideUserBadge; virtual;
    {** True when the platform can show the current reading as a status item
        in the system menu bar, next to the clock. Base: @false. }
  class function SupportsStatusItem: boolean; virtual;
    {** Default for the status item setting while the user has not chosen:
        on when the platform's dock/taskbar is set to hide itself, so the
        reading has somewhere visible to live. Base: @false. }
  class function StatusItemDefault: boolean; virtual;
    {** Captions and click targets for the status item's menu. All callbacks
        fire on the main thread. Call before @link(ShowStatusItem); later
        calls relabel an existing menu. Base: no-op. }
  procedure SetStatusItemMenu(const showCaption, hideCaption, quitCaption: string;
    const onShow, onHide, onQuit: TTrndiWakeCallback); virtual;
    {** Show or refresh the menu-bar status item: @param(Value) (the reading)
        followed by the less prominent @param(Detail) (trend arrow and change,
        may be empty), in a pill painted @param(bg)/@param(textColor). An
        empty @param(Value) hides the item.
        @returns(@true when the item is shown.) Base: no-op returning @false. }
  function ShowStatusItem(const Value, Detail: string;
    bg, textColor: TColor): boolean; virtual;
    {** Remove the status item if present. Base: no-op. }
  procedure HideStatusItem; virtual;
    {** Play an audio file using native facilities (safe file check included).
        Default base implementation is a no-op; platform units override to spawn
        the appropriate player (mplay32/aplay/afplay). }
  class procedure PlaySound(const FileName: string); virtual;
    {** Returns True when @code(FileName) is an audio file with a safe extension
        (.wav/.mp3/.ogg/.flac/.aac/.wma/.m4a), exists on disk, and contains no
        shell-dangerous characters. Used by platform @link(PlaySound) overrides. }
  class function IsValidAudioFile(const FileName: string): boolean;

    // Constructors
    {** Create with custom user-agent and base URL. }
  constructor Create(ua, base: string); overload;
    {** Create with custom user-agent and default base URL. }
  constructor Create(ua: string); overload;
    {** Create with default user-agent and base URL. }
  constructor Create; overload;

    // Properties
  property configUser: string read cfguser write cfguser;
  property locale: TFormatSettings read fsettings write updateLocale;

end;

const
  // Default badge rendering parameters
DEFAULT_BADGE_SIZE_RATIO = 0.8;
DEFAULT_MIN_FONT_SIZE = 8;

  // (implementation continued)

{** Search the POSIX @code(PATH) (plus the common extra bins /usr/local/bin,
    /usr/pkg/bin, /usr/sbin and /sbin, useful on BSDs and restricted PATHs)
    for an executable name. @returns(The absolute path, or '' when absent.)
    Uses ':' as the PATH separator — Windows callers do not use it. }
function FindExecutableInPath(const FileName: string): string;

{** Split a stored @code(proxy.host) value into a bare host and a port.

    Users type the proxy in whatever shape their browser accepts —
    @code(http://proxy:3128), @code(proxy:3128/) or a plain hostname — but
    WinHTTP and libcurl both want the host on its own. Every code path that
    reads the @code(proxy.*) settings must run the value through here first,
    or the proxy is handed a host it cannot resolve and every request fails.

    An explicit @param(port) always wins; a port embedded in @param(host) is
    only used when @param(port) is empty. }
procedure NormalizeProxyHostPort(var host: string; var port: string);

implementation

{------------------------------------------------------------------------------
  FindExecutableInPath
  --------------------
  Walk the POSIX PATH, then a handful of common system bins, and return the
  first hit. Shared by the Unix-family platform units for tool probing.
 ------------------------------------------------------------------------------}
function FindExecutableInPath(const FileName: string): string;
var
  PathVar, Dir: string;
  Paths: TStringList;
  i: integer;
  ExtraDirs: array[0..3] of string = ('/usr/local/bin', '/usr/pkg/bin', '/usr/sbin', '/sbin');
  j: Integer;
begin
  Result := '';
  PathVar := GetEnvironmentVariable('PATH');
  if PathVar <> '' then
  begin
    Paths := TStringList.Create;
    try
      Paths.Delimiter := ':';
      Paths.StrictDelimiter := true;
      Paths.DelimitedText := PathVar;
      for i := 0 to Paths.Count - 1 do
      begin
        Dir := IncludeTrailingPathDelimiter(Paths[i]);
        if FileExists(Dir + FileName) then
          Exit(Dir + FileName);
      end;
    finally
      Paths.Free;
    end;
  end;

  // Fallback to common system/bin locations (useful on BSDs and restricted PATHs)
  for j := Low(ExtraDirs) to High(ExtraDirs) do
  begin
    Dir := IncludeTrailingPathDelimiter(ExtraDirs[j]);
    if FileExists(Dir + FileName) then
      Exit(Dir + FileName);
  end;
end;

{------------------------------------------------------------------------------
  NormalizeProxyHostPort
  ----------------------
  Turn whatever the user typed into the proxy host field into a bare host plus
  a port. Shared by every platform's HTTP paths so the settings dialog's
  "Test proxy" and the real requests can never disagree about what the stored
  value means.
 ------------------------------------------------------------------------------}
procedure NormalizeProxyHostPort(var host: string; var port: string);
var
  s: string;
  p, q: integer;
  hostPart, portPart: string;
begin
  s := Trim(host);

  // Strip scheme if provided (e.g. http://proxy:3128)
  p := Pos('://', s);
  if p > 0 then
    s := Copy(s, p + 3, MaxInt);

  // Strip any path
  p := Pos('/', s);
  if p > 0 then
    s := Copy(s, 1, p - 1);

  // If host contains an explicit port, split it out. A bare IPv6 literal
  // (::1, fe80::1) is all colons and no port, so only split where the value
  // says so unambiguously: a bracketed [v6]:port, or a single colon.
  p := 0;
  if (s <> '') and (s[1] = '[') then
  begin
    q := Pos(']', s);
    if (q > 0) and (q < Length(s)) and (s[q + 1] = ':') then
      p := q + 1;
  end
  else if Pos(':', s) = LastDelimiter(':', s) then
    p := LastDelimiter(':', s);

  if (p > 0) and (p < Length(s)) then
  begin
    hostPart := Copy(s, 1, p - 1);
    portPart := Copy(s, p + 1, MaxInt);
    if (hostPart <> '') and (StrToIntDef(portPart, -1) > 0) then
    begin
      s := hostPart;
      if port = '' then
        port := portPart;
    end;
  end;

  host := s;
  port := Trim(port);
end;

type
TRequestExWaitThread = class(TThread)
private
  FOwner: TTrndiNativeBase;
  FPost: boolean;
  FEndpoint: string;
  FJsonData: string;
  FParams: TStringList;
  FCookieJar: TStringList;
  FFollowRedirects: boolean;
  FMaxRedirects: integer;
  FCustomHeaders: TStringList;
  FPrefix: boolean;
  FResponse: THTTPResponse;
  FDone: TEvent;
  FCookieJarOwned: TStringList;
  FCustomHeadersOwned: TStringList;
protected
  procedure Execute; override;
public
  constructor Create(AOwner: TTrndiNativeBase; const APost: boolean;
    const AEndpoint: string; const AParams: array of string; const AJsonData: string;
    ACookieJar: TStringList; AFollowRedirects: boolean; AMaxRedirects: integer;
    ACustomHeaders: TStringList; APrefix: boolean);
  destructor Destroy; override;
  property Response: THTTPResponse read FResponse;
end;
{------------------------------------------------------------------------------
  TTrndiNativeBase.updateLocale
  -----------------------------
  Update decimal/thousand separators and other locale-driven formats.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.updateLocale(const l: TFormatSettings);
begin
  fsettings := l;
  DefaultFormatSettings := fsettings; // We need this for now
end;

{------------------------------------------------------------------------------
  TTrndiNativeBase.buildKey
  -------------------------
  Build a storage key. If not global, prepend user prefix when available.
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.buildKey(const key: string; global: boolean): string;
begin
  if global then
    Result := key
  else
  if Trim(cfguser) <> '' then // Prepend the username and _
    Result := Format('%s_%s', [cfguser, key])
  else
    Result := key;
end;

{------------------------------------------------------------------------------
  ImportSettings template
  -----------------------
  Shared scaffold: INI text -> in-memory ini -> walk sections/keys through
  the Import* hooks. The write step is what differs per platform, so that is
  all the hooks carry (macOS: raw defaults writes bracketed by migration and
  synchronize; the base default stores via SetSetting). Windows overrides the
  whole method for its single-transaction registry write; the INI-backed
  classes override it too, to preserve sections and flush once.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.ParseImportIni(const iniData: string): TMemIniFile;
var
  sl: TStringList;
  mem: TMemoryStream;
begin
  Result := nil;
  if iniData = '' then
    Exit;
  sl := TStringList.Create;
  mem := TMemoryStream.Create;
  try
    mem.WriteBuffer(iniData[1], Length(iniData));
    mem.Position := 0;
    sl.LoadFromStream(mem);
    Result := TMemIniFile.Create('');
    Result.SetStrings(sl);
  finally
    mem.Free;
    sl.Free;
  end;
end;

procedure TTrndiNativeBase.ImportSettingsBegin;
begin
  // Default: nothing to prepare.
end;

procedure TTrndiNativeBase.ImportSettingKey(const section, key, value: string);
begin
  // Raw key, no user scoping — matches what every backend's import does.
  SetSetting(key, value, true);
end;

procedure TTrndiNativeBase.ImportSettingsEnd;
begin
  // Default: nothing to flush.
end;

procedure TTrndiNativeBase.ImportSettings(const iniData: string);
var
  ini: TMemIniFile;
  sections, keys: TStringList;
  i, j: integer;
  section: string;
begin
  ini := ParseImportIni(iniData);
  if ini = nil then
    Exit;
  sections := TStringList.Create;
  keys := TStringList.Create;
  try
    ImportSettingsBegin;
    ini.ReadSections(sections);
    for i := 0 to sections.Count - 1 do
    begin
      section := sections[i];
      ini.ReadSection(section, keys);
      for j := 0 to keys.Count - 1 do
        ImportSettingKey(section, keys[j], ini.ReadString(section, keys[j], ''));
    end;
    ImportSettingsEnd;
  finally
    keys.Free;
    sections.Free;
    ini.Free;
  end;
end;

{------------------------------------------------------------------------------
  isNotificationSystemAvailable (class, virtual)
  ----------------------------------------------
  Platforms override; default returns True (assume available).
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.isNotificationSystemAvailable: boolean;
begin
  Result := true;
end;

{------------------------------------------------------------------------------
  getNotificationSystem (class, virtual)
  -------------------------------------
  Default returns 'unknown'; platform units should override with a concrete ID.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.getNotificationSystem: string;
begin
  Result := 'unknown';
end;

class function TTrndiNativeBase.HasNotifications: boolean;
begin
  // Forward to the virtual for platform-specific logic
  Result := isNotificationSystemAvailable;
end;

{------------------------------------------------------------------------------
  TTrndiNativeBase.RequestExWait
  --------------------------------
  Run the platform-specific `requestEx` on a background thread and wait for
  the result with a timeout. Returns a THTTPResponse; on timeout the returned
  record has `Success = false` and `ErrorMessage = 'timeout'.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.SupportsAsyncRequest: boolean;
begin
  Result := true; // platforms whose TThread cannot be joined safely override
end;

function TTrndiNativeBase.RequestExWait(const post: boolean; const endpoint: string;
const params: array of string; const jsondata: string = '';
cookieJar: TStringList = nil; followRedirects: boolean = true;
maxRedirects: integer = 10; customHeaders: TStringList = nil;
prefix: boolean = true; TimeoutMs: cardinal = 5000;
GraceMs: cardinal = 5000): THTTPResponse;
var
  worker: TRequestExWaitThread;
  completed: boolean;

  // Fold the response's cookies into the caller's jar, updating an existing
  // entry with the same name rather than appending a duplicate. Shared by the
  // threaded path and the inline fallback below. The counters live here
  // rather than in the enclosing function: FPC rejects a non-local variable as
  // a for-loop counter.
  procedure MergeCookiesIntoJar;
  var
    i, j: integer;
    cookieName: string;
    existingIndex: integer;
  begin
    if not Assigned(cookieJar) then
      Exit;
    for i := 0 to Result.Cookies.Count - 1 do
    begin
      cookieName := Copy(Result.Cookies[i], 1, Pos('=', Result.Cookies[i]) - 1);
      existingIndex := -1;
      for j := 0 to cookieJar.Count - 1 do
        if Copy(cookieJar[j], 1, Pos('=', cookieJar[j]) - 1) = cookieName then
        begin
          existingIndex := j;
          Break;
        end;
      if existingIndex >= 0 then
        cookieJar[existingIndex] := Result.Cookies[i]
      else
        cookieJar.Add(Result.Cookies[i]);
    end;
  end;

begin
  if not SupportsAsyncRequest then
  begin
    // A platform vetoed the worker thread (see SupportsAsyncRequest, and the
    // Haiku override for why): run requestEx inline on the caller's thread.
    // The thread only ever bought the timeout, so TimeoutMs and GraceMs are
    // accepted and ignored here.
    try
      Result := requestEx(post, endpoint, params, jsondata, cookieJar,
        followRedirects, maxRedirects, customHeaders, prefix);
    except
      on E: Exception do
      begin
        Result := Default(THTTPResponse);
        Result.StatusCode := -1;
        Result.Success := false;
        if Trim(E.Message) <> '' then
          Result.ErrorMessage := E.ClassName + ': ' + E.Message
        else
          Result.ErrorMessage := E.ClassName;
      end;
    end;
    // Callers free both lists unconditionally, so hand back the same non-nil
    // guarantee the threaded path gives them.
    if not Assigned(Result.Headers) then
      Result.Headers := TStringList.Create;
    if not Assigned(Result.Cookies) then
      Result.Cookies := TStringList.Create;
    MergeCookiesIntoJar;
    Exit;
  end;
  worker := TRequestExWaitThread.Create(Self, post, endpoint, params, jsondata,
    cookieJar, followRedirects, maxRedirects, customHeaders, prefix);
  worker.Start;
  // wait for the worker to signal completion or timeout
  if worker.FDone.WaitFor(TimeoutMs) = wrSignaled then
  begin
    // Copy response (deep copy lists) to avoid returning pointers owned
    // by the worker which will be freed when we destroy it.
    Result.Body := worker.Response.Body;
    Result.StatusCode := worker.Response.StatusCode;
    Result.FinalURL := worker.Response.FinalURL;
    Result.RedirectCount := worker.Response.RedirectCount;
    Result.Success := worker.Response.Success;
    Result.ErrorMessage := worker.Response.ErrorMessage;
    Result.Headers := TStringList.Create;
    if Assigned(worker.Response.Headers) then
      Result.Headers.Assign(worker.Response.Headers);
    Result.Cookies := TStringList.Create;
    if Assigned(worker.Response.Cookies) then
      Result.Cookies.Assign(worker.Response.Cookies);
    // Merge response cookies into caller's cookieJar, preserving existing cookies
    MergeCookiesIntoJar;
    SafeThreadJoin(worker);
    worker.Free;
  end
  else
  begin
    // timeout: return shaped timeout response and attempt cancellation
    Result.Body := '';
    Result.Headers := TStringList.Create;
    Result.Cookies := TStringList.Create;
    Result.StatusCode := -1;
    Result.FinalURL := '';
    Result.RedirectCount := 0;
    Result.Success := false;
    Result.ErrorMessage := 'timeout';
    try
      worker.Terminate;
      completed := worker.FDone.WaitFor(GraceMs) = wrSignaled;
      if completed then
      begin
        SafeThreadJoin(worker);
        worker.Free;
      end;
      if not completed then
      begin
        // Prevent worker from dereferencing Self after timeout
        worker.FOwner := nil;
        worker.FreeOnTerminate := true;
      end;
    except end;
  end;
end;

{------------------------------------------------------------------------------
  TRequestExWaitThread
  --------------------
  Worker thread that executes requestEx off the main thread and stores the
  resulting THTTPResponse for the caller to collect after WaitFor returns.
 ------------------------------------------------------------------------------}
constructor TRequestExWaitThread.Create(AOwner: TTrndiNativeBase;
const APost: boolean; const AEndpoint: string; const AParams: array of string;
const AJsonData: string; ACookieJar: TStringList; AFollowRedirects: boolean;
AMaxRedirects: integer; ACustomHeaders: TStringList; APrefix: boolean);
var
  i: integer;
begin
  inherited Create(true);
  FreeOnTerminate := false;
  FOwner := AOwner;
  FPost := APost;
  FEndpoint := AEndpoint;
  FJsonData := AJsonData;
  FParams := TStringList.Create;
  for i := Low(AParams) to High(AParams) do
    FParams.Add(AParams[i]);
  // make owned copies of incoming lists so the worker does not reference
  // caller-owned objects which may be freed while the worker runs
  if Assigned(ACookieJar) then
  begin
    FCookieJarOwned := TStringList.Create;
    FCookieJarOwned.Assign(ACookieJar);
    FCookieJar := FCookieJarOwned;
  end
  else
    FCookieJar := nil;
  FFollowRedirects := AFollowRedirects;
  FMaxRedirects := AMaxRedirects;
  if Assigned(ACustomHeaders) then
  begin
    FCustomHeadersOwned := TStringList.Create;
    FCustomHeadersOwned.Assign(ACustomHeaders);
    FCustomHeaders := FCustomHeadersOwned;
  end
  else
    FCustomHeaders := nil;
  FPrefix := APrefix;
  FResponse.Body := '';
  FResponse.Headers := nil;
  FResponse.Cookies := nil;
  FResponse.StatusCode := -1;
  FResponse.FinalURL := '';
  FResponse.RedirectCount := 0;
  FResponse.Success := false;
  FResponse.ErrorMessage := 'timeout';
  FDone := TEvent.Create(nil, true, false, '');
end;

destructor TRequestExWaitThread.Destroy;
begin
  FParams.Free;
  FCustomHeadersOwned.Free;
  FCookieJarOwned.Free;
  FDone.Free;
  // Free response lists that were created in Execute or timeout path
  FreeAndNil(FResponse.Headers);
  FreeAndNil(FResponse.Cookies);
  inherited Destroy;
end;

procedure TRequestExWaitThread.Execute;
var
  reqParams: array of string;
  i: integer;
begin
  SetLength(reqParams, FParams.Count);
  for i := 0 to FParams.Count - 1 do
    reqParams[i] := FParams[i];
  try
    try
      // Guard against FOwner being cleared during timeout
      if Assigned(FOwner) and not Terminated then
        FResponse := FOwner.requestEx(FPost, FEndpoint, reqParams, FJsonData,
          FCookieJar, FFollowRedirects, FMaxRedirects, FCustomHeaders, FPrefix)
      else
      begin
        // Timeout or early termination cleared FOwner; return failure
        FResponse.Success := false;
        FResponse.StatusCode := -1;
        FResponse.ErrorMessage := 'Cancelled';
      end;
    except
      on E: Exception do
      begin
        FResponse.Success := false;
        FResponse.StatusCode := -1;
        if Trim(E.Message) <> '' then
          FResponse.ErrorMessage := E.ClassName + ': ' + E.Message
        else
          FResponse.ErrorMessage := E.ClassName;
      end;
    end;
  finally
    FDone.SetEvent;
  end;
end;

{------------------------------------------------------------------------------
  TestProxyURL (class, virtual)
  ----------------------------
  Default implementation: unsupported.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.TestProxyURL(const url: string;
const proxyHost: string; const proxyPort: string; const proxyUser: string;
const proxyPass: string; out res: string): boolean;
begin
  res := 'Proxy testing is not supported on this platform.';
  Result := false;
end;

procedure TTrndiNativeBase.start;
begin
  // No-op default; platforms override.
end;

procedure TTrndiNativeBase.done;
begin
  // No-op default; platforms override.
end;

procedure TTrndiNativeBase.RegisterWakeCallback(const Callback: TTrndiWakeCallback);
begin
  // Base stores the callback; platform units override to also subscribe
  // to the native power-event source.
  FWakeCallback := Callback;
end;

procedure TTrndiNativeBase.UnregisterWakeCallback;
begin
  FWakeCallback := nil;
end;

procedure TTrndiNativeBase.RegisterNoticeClickCallback(const Callback: TTrndiWakeCallback);
begin
  // Base stores the callback; platform units override to also subscribe to
  // the native notification-activation source.
  FNoticeClickCallback := Callback;
end;

procedure TTrndiNativeBase.updateBegin;
begin
  // No-op default; platforms override.
end;

procedure TTrndiNativeBase.updateDone;
begin
  // No-op default; platforms override.
end;

{------------------------------------------------------------------------------
  setBadge
  --------
  Base convenience and default no-op; platform units override the 4-arg.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.SetBadge(const Value: string; badgeColor: TColor);
begin
  SetBadge(Value, badgeColor, DEFAULT_BADGE_SIZE_RATIO, DEFAULT_MIN_FONT_SIZE);
end;

procedure TTrndiNativeBase.SetBadge(const Value: string; BadgeColor: TColor;
badge_size_ratio: double; min_font_size: integer);
begin
  // No-op by default in base; platform classes override
end;

procedure TTrndiNativeBase.StartBadgeFlash(const Value: string;
badgeColor: TColor; DurationMS: integer; CycleMS: integer);
begin
  // Base: no animation. Platforms that support icon updates override.
  SetBadge(Value, badgeColor, DEFAULT_BADGE_SIZE_RATIO, DEFAULT_MIN_FONT_SIZE);
end;

procedure TTrndiNativeBase.StopBadgeFlash;
begin
  // Base: nothing to stop.
end;

procedure TTrndiNativeBase.WriteCurrentIndicatorCache(const Value: string;
const ReadingTime: TDateTime; FreshMinutes: integer);
begin
  // Base: no-op. Platforms that expose indicator cache files override.
end;

{------------------------------------------------------------------------------
  IsValidAudioFile
  ----------------
  Cross-platform validation: file exists, has an accepted audio extension, and
  contains no shell-dangerous characters. Shared helper for platform PlaySound.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.IsValidAudioFile(const FileName: string): boolean;
const
  ValidExtensions: array[0..6] of
    string = ('.wav', '.mp3', '.ogg', '.flac', '.aac', '.wma', '.m4a');
var
  Ext: string;
  i: integer;
begin
  Result := false;

  if not FileExists(FileName) then
    Exit;

  Ext := LowerCase(ExtractFileExt(FileName));
  for i := 0 to High(ValidExtensions) do
    if Ext = ValidExtensions[i] then
    begin
      Result := true;
      Break;
    end;

  if not Result then
    Exit;

  if HasDangerousChars(FileName) then
    Result := false;
end;

{------------------------------------------------------------------------------
  PlaySound (base)
  ----------------
  Default no-op. Platform units override to spawn the correct player.
 ------------------------------------------------------------------------------}
class procedure TTrndiNativeBase.PlaySound(const FileName: string);
begin
  // No-op default; platforms override.
end;

{------------------------------------------------------------------------------
  Destroy
  -------
  Cleans up any allocated resources.
 ------------------------------------------------------------------------------}
destructor TTrndiNativeBase.Destroy;
begin
  inherited Destroy;
end;

{------------------------------------------------------------------------------
  DetectTouchScreen
  --------------------------
  Overridable touch screen setting
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.HasTouchScreen(out multi: boolean): boolean;
begin
  Result := DetectTouchScreen(multi);
  case touchOverride of
  tbTrue:
    Result := true;
  tbFalse:
    begin
      Result := false;
      multi := false;
    end;
  end;
end;

{------------------------------------------------------------------------------
  HasTouchScreen
  --------------
  Detect if the system has a touchscreen. Honors the touchOverride flag first.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.HasTouchScreen: boolean;
var
  mt: boolean;
begin
  Result := HasTouchScreen(mt);
end;

{------------------------------------------------------------------------------
  SpeakAvailable
  --------------
  Default value: assume TTS is available. Platform units should override
  when they need to perform a runtime check (e.g., Linux checks for spd-say).
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.SpeakAvailable: boolean;
begin
  Result := true;
end;

{------------------------------------------------------------------------------
  SpeakSoftwareName
  -----------------
  Default implementation returns empty string. Platform units override to
  provide the name of the TTS tool used (e.g., 'spd-say' on Linux).
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.SpeakSoftwareName: string;
begin
  Result := '';
end;

{------------------------------------------------------------------------------
  GetWindowManagerName
  --------------------
  Default implementation returns empty string. Platform units override to
  provide a sensible value (Linux: env/DesktopHint, Windows/macOS: fixed
  names like 'Windows Desktop' / 'WindowServer').
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.GetWindowManagerName: string;
begin
  Result := '';
end;

{------------------------------------------------------------------------------
  nobuttonsVM (base)
  ------------------
  Default implementation returns false. Platform units override to detect
  tiling WMs/compositors (sway, i3, Hyprland, …).
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.nobuttonsVM: boolean;
begin
  Result := false;
end;

{------------------------------------------------------------------------------
  DetectTouchScreen (base)
  ------------------------
  Default: report no touchscreen. Platform units override (Win: SM_DIGITIZER,
  Linux: /proc/bus/input/devices).
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.DetectTouchScreen(out multi: boolean): boolean;
begin
  multi := false;
  Result := false;
end;

{------------------------------------------------------------------------------
  GetRandomBytes (default)
  ----------------------------
  Reads /dev/urandom, which covers every POSIX target Trndi builds for - Linux,
  BSD, macOS and Haiku - so those platforms need no override. This is a guarded
  file read rather than platform-conditional code: on Windows the device simply
  does not exist and the Windows unit overrides with RtlGenRandom anyway.

  Never substitutes a predictable generator on failure. Callers use this as a
  security primitive, so reporting "no entropy" is the only safe answer.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.GetRandomBytes(Buf: PByte; Count: integer): boolean;
const
  URANDOM = '/dev/urandom';
var
  fs: TFileStream;
begin
  Result := false;
  if (Buf = nil) or (Count <= 0) then
    Exit;
  if not FileExists(URANDOM) then
    Exit;
  try
    fs := TFileStream.Create(URANDOM, fmOpenRead or fmShareDenyNone);
    try
      // ReadBuffer raises if it cannot supply every requested byte, so a short
      // read can never be mistaken for success.
      fs.ReadBuffer(Buf^, Count);
      Result := true;
    finally
      fs.Free;
    end;
  except
    Result := false;
  end;
end;

{------------------------------------------------------------------------------
  MonotonicMicroseconds (default)
  ----------------------------
  Millisecond tick count scaled to microseconds. Platform units override with a
  genuine high-resolution counter; this keeps the units consistent so callers
  never have to know which they got.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.MonotonicMicroseconds: int64;
begin
  Result := int64(GetTickCount64) * 1000;
end;

{------------------------------------------------------------------------------
  create (default)
  ----------------------------
  An empty constructor that defaults useragent/baseurl to minimal placeholders.
 ------------------------------------------------------------------------------}
constructor TTrndiNativeBase.Create;
begin
  // Provide a default user-agent and empty base URL
  Create('Mozilla/5.0 (compatible; trndi) TrndiAPI', '');
end;

{------------------------------------------------------------------------------
  create (overload)
  ----------------------------
  Allow a custom user-agent.
 ------------------------------------------------------------------------------}
constructor TTrndiNativeBase.Create(ua: string);
begin
  // Provide a default user-agent and empty base URL
  Create(ua, '');
end;

{------------------------------------------------------------------------------
  create (overload)
  -----------------------------
  Allows specifying a custom user-agent and a base URL.
 -------------------------------------------------------
 -----------------------}
constructor TTrndiNativeBase.Create(ua, base: string);
begin
  useragent := ua;
  baseurl := base;
  // Check if we're in dark mode on creation
  dark := isDarkMode;
  fsettings := DefaultFormatSettings;
  if touchOverride = tbUnset then
    touchOverride := tbUnknown;
  cfguser := '';
  nofree := true;
  noticeDuration := 5000;
end;

{------------------------------------------------------------------------------
  GetOSLanguage (base)
  --------------------
  Default implementation: derive the language code from the LANG environment
  variable (covers Linux/BSD/Haiku and any platform without a richer locale API).
  Windows and macOS override with native locale APIs.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.GetOSLanguage: string;
var
  v: string;
  p: SizeInt;
begin
  v := Trim(SysUtils.GetEnvironmentVariable('LANG'));
  v := StringReplace(v, '-', '_', [rfReplaceAll]);

  // Strip encoding / modifiers if present (e.g. sv_SE.UTF-8, sv_SE@euro)
  p := Pos('.', v);
  if p > 0 then
    v := Copy(v, 1, p - 1);
  p := Pos('@', v);
  if p > 0 then
    v := Copy(v, 1, p - 1);

  // Prefer just the language code for Lazarus translations (e.g. sv_SE -> sv)
  p := Pos('_', v);
  if p > 0 then
    v := Copy(v, 1, p - 1);

  Result := LowerCase(Trim(v));
end;


{------------------------------------------------------------------------------
  attention
  -------------------
  Surface a visual/sound notification depending on the platform.
  Platform units may override; base provides simple cross-platform attempts.
 ------------------------------------------------------------------------------}

procedure TTrndiNativeBase.attention(topic, message: string);
begin
  // Default no-op. Platform units override (Windows: WinRT toast,
  // Linux: D-Bus/notify-send, macOS: UNUserNotificationCenter/osascript,
  // Haiku: BNotification).
end;

{------------------------------------------------------------------------------
  attention (urgency)
  -------------------
  Fall back to the plain notification. A platform that can express urgency
  overrides this one instead; going through the virtual two-argument call
  means it still reaches that platform's own notification code.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.attention(topic, message: string;
{%H-}urgency: TTrndiNoticeUrgency);
begin
  attention(topic, message);
end;

{------------------------------------------------------------------------------
  withdrawAttention
  -----------------
  Default no-op: only Linux keeps critical notices up until dismissed.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.withdrawAttention;
begin
end;

{------------------------------------------------------------------------------
  request (base)
  --------------
  Default: report that no platform implementation is wired in. Platform units
  override (Win: WinHTTPClient, Linux: libcurl, mac: TNSHTTPSendAndReceive,
  Haiku: TFPHTTPClient).
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.request(const post: boolean; const endpoint: string;
const params: array of string; const jsondata: string = '';
const header: string = ''; prefix: boolean = true): string;
begin
  Result := 'request: no native HTTP implementation for this platform';
end;

{------------------------------------------------------------------------------
  requestEx (base)
  --------------
  Default: report that no platform implementation is wired in. Platform units
  override (Win: WinHTTP, Linux: libcurl, mac: TNSHTTPSendAndReceive, Haiku:
  TFPHTTPClient).
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.requestEx(const post: boolean; const endpoint: string;
const params: array of string; const jsondata: string = '';
cookieJar: TStringList = nil; followRedirects: boolean = true;
maxRedirects: integer = 10; customHeaders: TStringList = nil;
prefix: boolean = true): THTTPResponse;
begin
  Result.Body := '';
  Result.Headers := TStringList.Create;
  Result.Cookies := TStringList.Create;
  Result.Success := false;
  Result.StatusCode := 0;
  Result.RedirectCount := 0;
  Result.FinalURL := '';
  Result.ErrorMessage := 'requestEx: no native HTTP implementation for this platform';
end;

{------------------------------------------------------------------------------
  GetCharSetting
  -------------------
  Returns a char from settings if parseable, else returns `def`.
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.GetCharSetting(const keyname: string; def: char = #0): char;
var
  res: string;
begin
  res := GetSetting(keyname, '');
  if res = '' then
    Result := def
  else
    Result := res[1];
end;

{------------------------------------------------------------------------------
  GetRootSetting
  -------------------
  Returns a bool from settings if parseable, else returns `def`.
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.GetRootSetting(const keyname: string;
def: string = ''): string;
begin
  Result := GetSetting(keyname, def, true);
end;

{ Settings API implementations are now platform-specific and moved to
  trndi.native.win/mac/linux units. }

{------------------------------------------------------------------------------
  GetIntSetting
  -------------------------
  Returns an integer from settings if parseable, else returns `def`.
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.GetIntSetting(const keyname: string;
def: integer = -1): integer;
var
  r: string;
begin
  r := GetSetting(keyname, 'fail');

  if not TryStrToInt(r, Result) then
    Result := def;
end;

{------------------------------------------------------------------------------
  GetAlignmentSetting
  -------------------------
  Returns an alignment from settings if parseable, else returns `def`.
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.GetAlignmentSetting(const keyname: string; def: TAlignment = taCenter): TAlignment;
var
  r: string;
begin
  r := GetSetting(keyname);

  case r of
  'left':
    result := taLeftJustify;
  'right':
    result := taRightJustify;
  'center':
    result := taCenter;
  else
    result := def;
  end;

end;

{------------------------------------------------------------------------------
  GetFloatSetting
  -------------------------
  Returns a single from settings if parseable, else returns `def`.
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.GetFloatSetting(const keyname: string;
def: single = -1): single;
var
  r: string;
  f: TFormatSettings;
begin
  r := GetSetting(keyname, 'fail');

  f := DefaultFormatSettings;
  f.DecimalSeparator := '.';
  Result := StrToFloatDef(r, def, f);
end;

{------------------------------------------------------------------------------
  GetSettingEx
  -------------------------
  Gets a setting, but if empty returns default value
  -----------------------------------------------------------------------------}
function TTrndiNativeBase.GetSettingEx(const keyname: string;
def: string = ''; global: boolean = false): string;
var
  res: string;
begin
  res := GetSetting(keyname, def, global);
  if res = '' then
    Result := def
  else
    Result := res;
end;

{------------------------------------------------------------------------------
  TryGetSetting
  -------------------------
  Gets a setting, returns true if the reading is non-empty and the value in def
  -----------------------------------------------------------------------------}
function TTrndiNativeBase.TryGetSetting(const keyname: string; out res: string;
global: boolean = false): boolean;
begin
  res := GetSetting(keyname, '', global);
  if res = '' then
    Result := false
  else
    Result := true;
end;

{------------------------------------------------------------------------------
  TryGetCSVSetting
  -------------------------
  Gets a list of settings, returns true if the reading is non-empty and the value in def

  The split is strictly on commas, mirroring SetCSVSetting's plain comma join.
  TStringList.CommaText cannot be used here: it also breaks on whitespace, so a
  stored entry such as a multi-user account named "dexcom gammal" came back as
  two entries.
  -----------------------------------------------------------------------------}
function TTrndiNativeBase.TryGetCSVSetting(const keyname: string; out res: TStringArray;
global: boolean = false): boolean;
var
  val: string;
  i, segStart, count: integer;
begin
  res := [];
  Result := self.TryGetSetting(keyname, val, global);
  if not Result then
    exit;

  count := 1;
  for i := 1 to Length(val) do
    if val[i] = ',' then
      Inc(count);

  SetLength(res, count);
  count := 0;
  segStart := 1;
  for i := 1 to Length(val) do
    if val[i] = ',' then
    begin
      res[count] := Copy(val, segStart, i - segStart);
      Inc(count);
      segStart := i + 1;
    end;
  res[count] := Copy(val, segStart, Length(val) - segStart + 1);
end;

{------------------------------------------------------------------------------
  CheckSetting
  -------------------------
  Compares a setting result to an expected value
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.CheckSetting(const keyname: string; def: string; match: string;
global: boolean = false): boolean;
var
  val: string;
begin
  val := GetSetting(keyname, def, global);
  val := Trim(val);
  val := LowerCase(val);
  result := SameText(val, LowerCase(match));
end;

{------------------------------------------------------------------------------
  GetBoolSetting
  -------------------------
  Returns a bool from settings if parseable, else returns `def`.
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.GetBoolSetting(const keyname: string;
def: boolean = false): boolean;
var
  r: string;
begin
  r := GetSetting(keyname, '-');
  case r of
  'true':
    Result := true;
  '1':
    Result := true;
  '0':
    Result := false;
  'false':
    Result := false;
  else
    Result := def;
  end;
end;

{------------------------------------------------------------------------------
  SetColorSetting
  ----------------------
  Stores a TColor value to platform-specific storage.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.SetColorSetting(const keyname: string; val: TColor);
begin
  SetSetting(keyname, IntToStr(integer(val)));
end;

{------------------------------------------------------------------------------
  SetColorSetting
  ----------------------
  Overloaded function to save integers
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.SetSetting(const keyname: string; const val: integer;
global: boolean = false);
begin
  SetSetting(keyname, inttostr(val), global);
end;

{------------------------------------------------------------------------------
  SetColorSetting
  ----------------------
  Overloaded function to save integers
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.SetSetting(const keyname: string; const val: boolean;
global: boolean = false); overload;
begin
  if val then
    SetSetting(keyname, 'true', global)
  else
    SetSetting(keyname, 'false', global);
end;

{------------------------------------------------------------------------------
  SetWideCharSetting
  ----------------------
  Stores a WChar value to platform-specific storage.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.SetWideCharSetting(const keyname: string; val: WChar);
var
  code: string;
begin
  code := IntToHex(Ord(val), 4);
  SetSetting(keyname, code);
end;

{------------------------------------------------------------------------------
  GetWideCharSetting
  -------------------------
  Returns a WChar from settings if parseable, else returns `def`.
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.GetWideCharSetting(const keyname: string;
const def: WChar = WChar($2B24)): WChar;
var
  code: integer;
  s: string;
begin
  s := GetSetting(keyname, '');

  if s.IsEmpty then
    Exit(def);

  code := StrToInt('$' + s);

  Result := WChar(code);
end;

{------------------------------------------------------------------------------
  GetColorSetting
  -------------------------
  Returns a TColor from settings if parseable, else returns `def`.
 ------------------------------------------------------------------------------}
function TTrndiNativeBase.GetColorSetting(const keyname: string;
const def: TColor): TColor;
var
  i: integer;
  s: string;
begin
  s := GetSetting(keyname, IntToStr(integer(def)));

  if s.IsEmpty then
    Exit(def);

  if TryStrToInt(s, i) then
    Exit(TColor(i));

  Result := def;
end;

{------------------------------------------------------------------------------
  SetBoolSetting
  ----------------------
  Stores a bool value to platform-specific storage, with custom values.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.SetBoolSetting(const keyname: string; const val: boolean; const a,b: string; const global: boolean = false);
begin
  if val then
    SetSetting(keyname, a, global)
  else
    SetSetting(keyname, b, global);
end;

{------------------------------------------------------------------------------
  SetAlignmentSetting
  -------------------------
  Stores an alignment to platofm-specific storage.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.SetAlignmentSetting(const keyname: string; val: TAlignment; const global: boolean = false);
begin
  case val of
  taLeftJustify:
    SetSetting(keyname, 'left', global);
  taRightJustify:
    SetSetting(keyname, 'right', global);
  taCenter:
    SetSetting(keyname, 'center', global);
  end;
end;

{------------------------------------------------------------------------------
  SetCSVSetting
  ----------------------
  Stores a bool value to platform-specific storage.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.SetCSVSetting(const keyname: string; const val: TStringArray; const global: boolean = false);
var
  s, res: string;
  i, totalLen: integer;
  p: pansichar;
begin
  if Length(val) = 0 then
  begin
    SetSetting(keyname, '', global);
    exit;
  end;

  totalLen := 0;
  for s in val do
    totalLen := totalLen + Length(s) + 1; // +1 for comma
  Dec(totalLen); // remove last comma

  SetLength(res, totalLen);
  p := pansichar(res);
  for i := 0 to High(val) do
  begin
    if i > 0 then
    begin
      p^ := ',';
      Inc(p);
    end;
    if Length(val[i]) > 0 then
    begin
      Move(pansichar(val[i])^, p^, Length(val[i]));
      Inc(p, Length(val[i]));
    end;
  end;

  SetSetting(keyname, res, global);
end;

{------------------------------------------------------------------------------
  SetFloatSetting
  ----------------------
  Store a float value to platform-specific storage using '.' decimal separator.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.SetFloatSetting(const keyname: string; const val: single; const global: boolean = false);
var
  f: TFormatSettings;
begin
  f := DefaultFormatSettings;
  f.DecimalSeparator := '.';
  SetSetting(keyname, FormatFloat('0.00', val, f), global);
end;

{------------------------------------------------------------------------------
  SetRootSetting
  ----------------------
  Stores a non-user specific string value to platform-specific storage.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.SetRootSetting(keyname: string; const val: string);
begin
  SetSetting(keyname, val, true);
end;

{------------------------------------------------------------------------------
  DeleteRootSetting
  ----------------------
  Delete a non-user-scoped key from platform-specific storage.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.DeleteRootSetting(keyname: string);
begin
  DeleteSetting(keyname, true);
end;

{------------------------------------------------------------------------------
  WipeUserSettings
  ----------------
  Delete every stored key that belongs to one multi-user account. There is no
  cross-platform key enumeration, but ExportSettings already renders the whole
  store as "key=value" lines, so the account's keys are found by their
  "<username>_" prefix (see buildKey) and deleted one by one. Account names are
  restricted to letters, digits and spaces (never '_'), so a name can not
  prefix-collide with another account's keys.
 ------------------------------------------------------------------------------}
procedure TTrndiNativeBase.WipeUserSettings(const username: string);
var
  lines: TStringList;
  line, prefix, key: string;
  eq: integer;
begin
  if Trim(username) = '' then
    Exit; // The default account's keys are unprefixed; refuse to guess

  prefix := username + '_';
  lines := TStringList.Create;
  try
    lines.Text := ExportSettings;
    for line in lines do
    begin
      eq := Pos('=', line);
      if eq < 2 then
        Continue; // Section header or blank line
      key := Copy(line, 1, eq - 1);
      if Copy(key, 1, Length(prefix)) = prefix then
        DeleteSetting(key, true); // The exported key already carries the prefix
    end;
  finally
    lines.Free;
  end;
end;

{------------------------------------------------------------------------------
  DeleteSetting
  -------------------------
  Deletes a stored key/value from platform-specific storage completely.
  - X_MAC sets key to blank
 ------------------------------------------------------------------------------}
{ Settings API implementations are now platform-specific and moved to
  trndi.native.win/mac/linux units. }


{------------------------------------------------------------------------------
  SetSetting
  ----------------------
  Stores a string value to platform-specific storage.
 ------------------------------------------------------------------------------}
{ Settings API implementations are now platform-specific and moved to
  trndi.native.win/mac/linux units. }

{------------------------------------------------------------------------------
  isDarkMode (class, virtual)
  ----------------------
  Default cross-platform heuristic, implemented by trndi.native.colors: compare
  luminance of clWindow and clWindowText where there is a widgetset to ask.
  Platform units may override for more accurate detection.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.isDarkMode: boolean;
begin
  Result := DefaultIsDarkMode;
end;

{------------------------------------------------------------------------------
  InvalidateThemeCache (class, virtual)
  -------------------------------------
  Base: nothing is cached, so nothing to drop.
 ------------------------------------------------------------------------------}
class procedure TTrndiNativeBase.InvalidateThemeCache;
begin
end;

{------------------------------------------------------------------------------
  DetectWSL (class, virtual)
  --------------------------
  Base: not running under WSL. The Linux unit overrides with a real probe.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.DetectWSL: TWSLInfo;
begin
  Result := Default(TWSLInfo); // IsWSL = false, Version = wslNone
end;

{------------------------------------------------------------------------------
  setDarkMode (class, virtual)
  ----------------------------
  Base: no programmatic dark-mode switching; returns False (no change made).
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.setDarkMode(winHandle: PtrUInt;
Enable: boolean): boolean;
begin
  Result := false;
end;

{------------------------------------------------------------------------------
  HasGlobalMenu (class, virtual)
  ------------------------------
  Default: platform implementations can override to indicate whether a
  global/appmenu service is available; base returns False.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.HasGlobalMenu: boolean;
begin
  Result := false;
end;

{------------------------------------------------------------------------------
  AutoStart contract (base no-ops)
  --------------------------------
  Platforms override with native registration. The base treats the feature as
  unsupported so callers can rely on AutoStartAvailable to gate the UI.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.AutoStartAvailable: boolean;
begin
  Result := false;
end;

class function TTrndiNativeBase.GetAutoStart: boolean;
begin
  Result := false;
end;

class function TTrndiNativeBase.SetAutoStart(Enable: boolean): boolean;
begin
  Result := false;
end;

{------------------------------------------------------------------------------
  SetKeepAwake (base)
  -------------------
  Default: cannot inhibit sleep on this platform; deliberately a no-op rather
  than an error so kiosk mode still runs (the display just follows the OS
  power settings).
------------------------------------------------------------------------------}
procedure TTrndiNativeBase.SetKeepAwake({%H-}Enable: boolean);
begin
  // No platform inhibition available in the base implementation.
end;

{------------------------------------------------------------------------------
  HasDangerousChars (base)
  ------------------------
  Default chars-the-shell-hates check. The base set includes a backslash since
  most shells treat it as an escape; Windows overrides to drop the backslash
  because it is the path separator there.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.HasDangerousChars(const FileName: string): boolean;
const
  DangerousChars: TSysCharSet =
    ['&', '|', ';', '`', '$', '(', ')', '<', '>', '"', '''', '\'];
var
  i: integer;
begin
  Result := false;
  for i := 1 to Length(FileName) do
    if FileName[i] in DangerousChars then
    begin
      Result := true;
      Exit;
    end;
end;

// Title-color sink registry. Deliberately tiny: in practice one entry (the
// main window's drawn title bar). Providers are compared by current handle at
// call time, so LCL handle recreation cannot orphan an entry.
var
TitleSinks: array of record
  Provider: TTitleColorHandleProvider;
  Sink: TTitleColorSink;
end;

class procedure TTrndiNativeBase.RegisterTitleColorSink(
  const provider: TTitleColorHandleProvider; const sink: TTitleColorSink);
var
  i: integer;
begin
  for i := 0 to High(TitleSinks) do
    if TitleSinks[i].Sink = sink then
    begin
      TitleSinks[i].Provider := provider;
      Exit;
    end;
  SetLength(TitleSinks, Length(TitleSinks) + 1);
  TitleSinks[High(TitleSinks)].Provider := provider;
  TitleSinks[High(TitleSinks)].Sink := sink;
end;

class procedure TTrndiNativeBase.UnregisterTitleColorSink(const sink: TTitleColorSink);
var
  i, j: integer;
begin
  for i := 0 to High(TitleSinks) do
    if TitleSinks[i].Sink = sink then
    begin
      for j := i to High(TitleSinks) - 1 do
        TitleSinks[j] := TitleSinks[j + 1];
      SetLength(TitleSinks, Length(TitleSinks) - 1);
      Exit;
    end;
end;

class function TTrndiNativeBase.SetTitleColor(form: PtrUInt; bg, Text: TColor): boolean;
var
  i: integer;
begin
  for i := 0 to High(TitleSinks) do
    if TitleSinks[i].Provider() = form then
    begin
      TitleSinks[i].Sink(bg, Text);
      Exit(true);
    end;
  Result := false;
end;

{------------------------------------------------------------------------------
  SupportsCaptureExclusion / SetCaptureExcluded
  ---------------------------------------------
  No portable way to keep a window out of screen capture (X11 and the Wayland
  screencast portal have none), so the base answers no; Windows and macOS
  override both.
 ------------------------------------------------------------------------------}
class function TTrndiNativeBase.SupportsCaptureExclusion: boolean;
begin
  Result := false;
end;

class function TTrndiNativeBase.SetCaptureExcluded(form: PtrUInt;
  exclude: boolean): boolean;
begin
  Result := false;
end;

class function TTrndiNativeBase.NeedsCustomTitleBar: boolean;
begin
  Result := false;
end;

class function TTrndiNativeBase.IsWaylandSession: boolean;
begin
  Result := false;
end;

class function TTrndiNativeBase.SupportsUserBadge: boolean;
begin
  Result := false;
end;

function TTrndiNativeBase.ShowUserBadge(const nick: string; bg, textColor: TColor;
const onClick: TTrndiWakeCallback): boolean;
begin
  Result := false;
end;

procedure TTrndiNativeBase.HideUserBadge;
begin
  // No title-bar badge support on the base class.
end;

class function TTrndiNativeBase.SupportsStatusItem: boolean;
begin
  Result := false;
end;

class function TTrndiNativeBase.StatusItemDefault: boolean;
begin
  Result := false;
end;

procedure TTrndiNativeBase.SetStatusItemMenu(const showCaption, hideCaption,
  quitCaption: string; const onShow, onHide, onQuit: TTrndiWakeCallback);
begin
  // No menu-bar status item on the base class.
end;

function TTrndiNativeBase.ShowStatusItem(const Value, Detail: string;
bg, textColor: TColor): boolean;
begin
  Result := false;
end;

procedure TTrndiNativeBase.HideStatusItem;
begin
  // No menu-bar status item on the base class.
end;

end.
