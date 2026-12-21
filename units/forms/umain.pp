(*
 * Trndi
 * Medical and Non-Medical Usage Alert
 *
 * Copyright (c) Björn Lindh
 * GitHub: https://github.com/slicke/trndi
 *
 * This program is distributed under the terms of the GNU General Public License,
 * Version 3, as published by the Free Software Foundation. You may redistribute
 * and/or modify the software under the terms of this license.
 *
 * A copy of the GNU General Public License should have been provided with this
 * program. If not, see <http://www.gnu.org/licenses/gpl.html>.
 *
 * ================================== IMPORTANT ==================================
 * MEDICAL DISCLAIMER:
 * - This software is NOT a medical device and must NOT replace official continuous
 *   glucose monitoring (CGM) systems or any healthcare decision-making process.
 * - The data provided may be delayed, inaccurate, or unavailable.
 * - DO NOT make medical decisions based on this software.
 * - VERIFY all data using official devices and consult a healthcare professional for
 *   medical concerns or emergencies.
 *
 * LIABILITY LIMITATION:
 * - The software is provided "AS IS" and without any warranty—expressed or implied.
 * - Users assume all risks associated with its use. The developers disclaim all
 *   liability for any damage, injury, or harm, direct or incidental, arising
 *   from its use.
 *
 * INSTRUCTIONS TO DEVELOPERS & USERS:
 * - Any modifications to this file must include a prominent notice outlining what was
 *   changed and the date of modification (as per GNU GPL Section 5).
 * - Distribution of a modified version must include this header and comply with the
 *   license terms.
 *
 * BY USING THIS SOFTWARE, YOU AGREE TO THE TERMS AND DISCLAIMERS STATED HERE.
 *
 * MODIFICATION NOTICE (GPLv3 Section 5):
 * - 2026-12-19: On Wayland the compositor move starts once the pointer leaves
 *   the drag slop instead of on the press, so a long press opens the touch
 *   menu; a fullscreen window is no longer draggable. Added SetTouchOverride.
 *   The delta, the arrow and the trend dots answer a long press too
 *   (StartLongPress/StopLongPress), and the unused TTouchDetector is gone.
 * - 2026-12-13: Added FApiSetupKey, the remote.type and remote.target the
 *   live api was created from.
 * - 2026-12-08: PaintDotLabels: a click shows every reading's value beside
 *   its dot instead of swapping the dots for text. PaintHoverDot draws the
 *   hovered mark ringed, with a label carrying value and time.
 * - 2026-11-24: ToggleFullscreenMac no longer crashes in the background.
 * - 2026-11-24: The clock trades places with the reading, in a window and in
 *   fullscreen alike (SetClockSwap); lVal.Caption is never the time any more.
 * - 2026-11-04: CreateWnd override and ApplyCaptureExclusion keep the
 *   windows out of screen capture when main.hide_from_capture is on.
 * - 2026-10-29: FHoverPredictIx and ActivePredictHover: a prediction mark
 *   under the mouse grows into a hollow ring showing its value; PaintHoverDot
 *   takes the slot and box so it draws both kinds.
 * - 2026-10-28: FHoverDotIx, PaintHoverDot and TrendSurfaceMouseLeave: the
 *   history dot under the mouse grows into a disc showing its value,
 *   replacing the tooltip for readings.
 * - 2026-09-27: UpdateStatusItem and the status item's menu handlers
 *   (macOS menu-bar reading), including "Hide from menu bar".
 * - 2026-09-27: PaintDeltaPill and DeltaChevronShown documentation follow the
 *   pill onto the trend surface and drop the chevron for a flat rate.
 * - 2026-08-27: Trend/prediction dot state moved into a proper model
 *   (TDotKind/TTrendSlot, TrendSlots/PredictionSlots, FDotsExpanded). The
 *   old encoding — sentinel control chars in Caption, the value as a locale
 *   string in Hint, the time as H*100+M in Tag, the range color in
 *   Font.Color, FPredictionLow — is retired.
 * - 2026-08-27 (second pass): The per-dot TPaintBox controls, the lDot1..10
 *   aliases, TTrendProc/actOnTrend and the control-based layout helpers are
 *   gone. The whole trend renders on one client-sized TTrendSurface that is
 *   mouse-transparent outside the dots (CM_HITTEST); UpdateTrendDots computes
 *   the layout (FTrendLayout/FPredictLayout) in one pass and interaction goes
 *   through DotHitAt. The surface's Hint carries the hover tooltip.
 * - 2026-08-27: ShutdownBackgroundThreads no longer sets FreeOnTerminate on
 *   a worker that outlived its shutdown wait: the RTL latches that flag
 *   before publishing Finished, so the write could miss the latch. The
 *   detached worker object is now leaked deliberately (the process is
 *   exiting), matching how FormDestroy already leaks api/native on detach.
 * - 2026-08-27: FApiCallInFlight's comment now documents that the prediction
 *   worker runs outside the flag and is guarded separately in the Request*
 *   methods (see umain_glucose).
 * - 2026-08-27: AppExceptionHandler is no longer a silent no-op; TfBG gains
 *   FLastExceptionMsg/FExceptionDialogActive so the handler can log every
 *   unhandled exception and show each distinct one once (see umain_helpers).
 * - 2026-08-21: isWSL is declared unconditionally (default false) now that
 *   DetectWSL is part of the native base contract - Qt6 builds outside
 *   Linux/BSD (Haiku) reference it in umain_timers.
 * - 2026-08-16: The form unit now also uses trndi.funcs.core, which took over
 *   the shared reading/trend helpers and the DEBUG_LOG_ALERT switch from
 *   trndi.funcs.
 * - 2026-09-20: A reading arrival slides the trend row into its new slots
 *   (tTrendSlide and the FTrendSlide fields) instead of snapping it one
 *   column left.
 * - 2026-09-18: FormClose writes size.last.width/height when size.main is on;
 *   placeForm had read the keys since forever but nothing ever wrote them.
 *   Esc leaves fullscreen instead of toggling it. Added FLastConnectionColor,
 *   FSnoozeBadgeShown and RefreshConnectionBadge for the snooze chip.
 * - 2026-10-08: Added MacQueryEndSession, registered as an end-session
 *   handler on macOS: the Dock menu's Quit arrives as an Apple Event that
 *   LCL answered with a bare Application.Terminate, skipping FormClose and
 *   its minimize-or-close prompt.
 * - 2026-09-17: FormClose re-arms the boot connect (ResumeBootAfterCancelledClose)
 *   when the quit prompt is declined, since the prompt runs with FShuttingDown
 *   raised and a boot worker finishing meanwhile aborted for good.
 * - 2026-08-18: ShouldUpdateUI/CacheUIState compare the time-in-range hint
 *   instead of lTir's never-assigned Color, so FLastTirColor became
 *   FLastTirHint; added FTitleTintedFromBanner so setColorMode can take back a
 *   title-bar tint it lent from the off-range banner.
 *
 * MODIFICATION NOTICE (GPLv3 Section 5):
 * - 2026-09-20: Declared the extension broadcasts for alerts, snooze,
 *   connection status and device notices, with the fields that keep the
 *   last state sent.
 * - 2026-09-29: Declared WebCommand and its helpers, the web dashboard's
 *   settings/snooze entry point.
 * - 2026-10-06: Declared FCachedPredictions, the forecast /predict serves.
 * - 2026-10-06: Declared FWebGraph, WebReportToJSON and WebHistoryPNG behind
 *   the web API's /report and /history.png; the overlay helpers take the
 *   graph they fill, and BuildGlucoseReport takes a window.
 * - 2026-10-07: Declared FHistoryCache and the helpers around it
 *   (HeldReadings, RefreshHistoryCache, StoreHistoryCache), the day-long
 *   reading cache the history graph, the summary report and the web API
 *   read, and the hfmCache fetch mode that fills it. The "Show last-day
 *   readings" item (mi24h) is gone: "Show history" fetches the day itself
 *   when the cache has not loaded yet.
 *)

unit umain;

{$I ../../inc/native.inc}

{$ifdef Darwin}
{$modeswitch objectivec1}
{$endif}


interface

uses
trndi.strings, LCLTranslator, Types, Classes, Menus, SysUtils, Forms, Controls,
Graphics, Dialogs, StdCtrls, ExtCtrls, LCLProc,
trndi.types,
Math, DateUtils, FileUtil, LclIntf, TypInfo, LResources,
slicke.ux.alert, slicke.ux.native, slicke.ux.titlebar, usplash, Generics.Collections, trndi.funcs, trndi.funcs.core, trndi.log, trndi.raster, utrendarrow, upredictionstrip, ustatbadge,
// After StdCtrls on purpose: utabularlabel's TLabel interposer must win the
// name, so every TLabel on the form (lVal above all) can typeset tabular digits.
utabularlabel,
Trndi.native.base, trndi.shared, trndi.theme, trndi.report, buildinfo, fpjson, jsonparser, base64,
slicke.systemmediacontroller,
{$ifdef TrndiExt}
trndi.Ext.Engine, trndi.Ext.jsfuncs, trndi.ext.promise, trndi.ext.perm,
trndi.ext.grant, trndi.ext.quickjs, trndi.ext.modules,
{$endif}
{$ifdef Darwin}
CocoaAll, MacOSAll,
BaseUnix,
Sockets,
netdb,
{$endif}
{$ifdef LINUX}
linutils.kdebadge,
Sockets,
netdb,
BaseUnix,
{$endif}
{$if defined(BSD) and not defined(DARWIN)}
linutils.kdebadge,
Sockets,
netdb,
BaseUnix,
{$endif}
{$ifdef HAIKU}
Sockets,
netdb,
BaseUnix,
{$endif}
{$ifdef Windows}
winsock,
{$endif}
LazFileUtils, uconf, uwizard, trndi.native, Trndi.API, trndi.api.registry,
{$ifdef DEBUG} trndi.api.debug_custom, trndi.api.debug, trndi.api.debug_edge, trndi.api.debug_lowsoon, trndi.api.debug_sensorexpiry, trndi.api.debug_missing, trndi.api.debug_firstXmissing, trndi.api.debug_intermittentmissing, trndi.api.debug_perfect, trndi.api.debug_firstmissing, trndi.api.debug_secondmissing, trndi.api.debug_slow, trndi.api.debug_faultysensor, trndi.api.debug_latemissing,{$endif}
{$ifdef LCLQt6}Qt6, QtWidgets,{$endif}
StrUtils, ufloat, uhistorygraph, LCLType, trndi.webserver.threaded, razer.chroma.factory, razer.chroma,
trndi.alert.engine,
IntfGraphics, FPImage, GraphType;


{$I ../../inc/defines.inc}
{** Main application unit exposing the primary UI and helpers for the
  Trndi application. This unit defines the `TfBG` form which handles
  presentation of CGM readings, predictions, alerts, and integrations
  with backends and the built-in web server.

  Keep PasDoc blocks in the interface section to ensure they are
  included in generated documentation.
}
type
TFloatIntDictionary = specialize TDictionary<single, integer>;
  // Specialized TDictionary
  {** Wording and colour for each band of the summary report, built once in
      ReportBandLabels and shared by the on-screen and the saveable form so the
      two can never describe the same band differently. }
TReportBandLabels = array[TTrndiReportBand] of string;
TReportBandColors = array[TTrndiReportBand] of TColor;
TfBG = class;
TConnectivityCheckThread = class(TThread)
private
  FOwner: TfBG;
  FIsDNSRequest: boolean;
  FOnline: boolean;
  procedure ApplyResult;
protected
  procedure Execute; override;
public
  constructor Create(AOwner: TfBG; IsDNSRequest: boolean);
end;

TPredictionThread = class(TThread)
private
  FOwner: TfBG;
  FNumPredictions: integer;
  FPredictionLastReadingTime: TDateTime;
  FSuccess: boolean;
  FPreds: BGResults;
  FConfidence: double;
  procedure ApplyResult;
protected
  procedure Execute; override;
public
  constructor Create(AOwner: TfBG; NumPredictions: integer);
end;

{**
  Background fetch of CGM readings. Moves the synchronous @code(api.getReadings)
  call off the main thread so the UI (splash on boot, form on refresh) stays
  responsive while the network round-trip is in flight.

  @code(Boot=True) preserves the legacy "two quick attempts" semantics that
  used to live in @code(FormCreate): if the first fetch returns empty, the
  thread retries once immediately before reporting failure.

  When @code(Execute) finishes, @code(ApplyResult) is dispatched to the main
  thread to copy the readings into @code(bgs) and run the existing post-fetch
  UI sequence (@code(ApplyFetchedReadings), @code(ProcessCurrentReading),
  @code(FinalizeReadingUpdate)).
}
TGlucoseFetchThread = class(TThread)
private
  FOwner: TfBG;
  FBoot: boolean;
  FForce: boolean;
  FConnectFirst: boolean; // Run api.Connect before the fetch (boot only)
  FConnectOK: boolean;
  FConnectErr: string;
  FConnectNeedsUser: boolean;
  FAbortFetch: boolean;   // Set on the main thread inside ApplyConnectResult;
                          // api may be replaced afterwards, so the worker
                          // must unwind without touching it again
  FResults: BGResults;
  FErrorMsg: string;
  {$ifdef DEBUG}
  FDiag: string;
  {$endif}
  procedure ApplyConnectResult;
  procedure ApplyResult;
protected
  procedure Execute; override;
public
  constructor Create(AOwner: TfBG; Boot: boolean; Force: boolean;
    ConnectFirst: boolean = false);
end;

{**
  Which menu opened the history-graph fetch. Drives the empty-data messages
  and whether the prediction overlay is auto-added once the graph is shown.
}
THistoryFetchMode = (hfm24h, hfmDatePicker, hfmCache);

{**
  Background fetch of a custom-window glucose history for the history graph.
  Mirrors TGlucoseFetchThread but takes its window (minutes, max readings)
  by value and feeds @code(ShowHistoryGraph) on the main thread instead of
  the live UI's @code(bgs) slot.
}
THistoryFetchThread = class(TThread)
private
  FOwner: TfBG;
  FMinutes: integer;
  FMaxReadings: integer;
  FMode: THistoryFetchMode;
  FResults: BGResults;
  FErrorMsg: string;
  procedure ApplyResult;
protected
  procedure Execute; override;
public
  constructor Create(AOwner: TfBG; Minutes, MaxReadings: integer;
    Mode: THistoryFetchMode);
end;

{**
  Background GitHub releases check. Owns the synchronous TrndiNative.getURL
  call and the JSON parsing so the UI stays responsive while the request is
  in flight. ApplyResult runs on the main thread and is the only place that
  touches dialogs or persisted settings.
}
TUpdateCheckThread = class(TThread)
private
  FOwner: TfBG;
  FShowUpToDate: boolean;
  FFetchOK: boolean;
  FResponse: string;
  FHasNewer: boolean;
  FReleaseName: string;
  FDownloadURL: string;
  FLatestRelease: string;
  procedure ApplyResult;
protected
  procedure Execute; override;
public
  constructor Create(AOwner: TfBG; ShowUpToDateMessage: boolean);
end;
  // Single paint surface for the whole trend: every history/prediction dot is
  // drawn onto this one client-sized control instead of one TPaintBox per dot.
  // It sits above the labels (so the trace overlays the digits, as the per-dot
  // controls did) but is transparent to the mouse everywhere except over a
  // dot: LCL's ControlAtPos consults CM_HITTEST per control, so returning
  // "miss" outside the dots leaves every label/form handler (window drag on
  // lVal, the explain-clicks, the popup menu) untouched.
TSurfaceHitTest = function(const P: TPoint): boolean of object;
  // Dynamic point/colour lists for the trend trace helpers (SmoothTrace):
  // an open array cannot be returned, so the curve comes back in these.
TPointArray = array of TPoint;
TColorArray = array of TColor;
TTrendSurface = class(TPaintBox)
private
  FOnHitTest: TSurfaceHitTest;
protected
  procedure CMHitTest(var Message: TCMHitTest); message CM_HITTEST;
public
  property OnHitTest: TSurfaceHitTest read FOnHitTest write FOnHitTest;
end;
  // Severity of an active warning. Drives panel layout, colors, and opacity.
  // wsInfo:     soft prediction (look-ahead, > 3 min)        — slim amber banner
  // wsSoon:     imminent prediction (≤ 3 min)                — slim orange banner with pulse
  // wsCritical: no recent data / backend failure              — stale status card
TWarnSeverity = (wsInfo, wsSoon, wsCritical);
  // Panel geometry that goes with a severity. Kept separate from the severity
  // itself because wsCritical no longer implies "cover the whole window" — the
  // stale card is a compact bottom-anchored surface that leaves the (dimmed)
  // last reading and the trend dots on screen.
  // wlBanner:     slim strip pinned to the top of the form
  // wlStatusCard: rounded card pinned to the bottom of the form
TWarnLayout = (wlBanner, wlStatusCard);
  // How long data has been missing. Drives the stale card's tint and wording so
  // a two-minute hiccup doesn't look like a lost sensor. Boundaries are
  // STALE_LATE_MINUTES / STALE_LOST_MINUTES, measured from the last reading.
  // stDelayed: past the freshness threshold — neutral slate, "no data for N"
  // stLate:    past STALE_LATE_MINUTES      — amber
  // stLost:    past STALE_LOST_MINUTES      — red, "connection lost"
TStaleStage = (stDelayed, stLate, stLost);
TrndiPos = (tpoCenter = 0, tpoBottomLeft = 1, tpoBottomRight = 2,
  tpoCustom = 3, tpoTopRight = 4);
TPONames = array[TrndiPos] of string;

var
TrndiPosNames: TPONames = (RS_tpoCenter, RS_tpoBottomLeft,
  RS_tpoBottomRight, RS_tpoCustom, RS_tpoTopRight);
const
  // Public timing constants used across the unit/interface
CLOCK_INTERVAL_MS = 20000; // Default clock interval used for the clock tick
  // Escalation boundaries for the stale-data card, in minutes since the last
  // reading. Below the first one the card stays neutral (a missed reading or
  // two is routine); the red "connection lost" state is reserved for outages
  // long enough that the sensor or the follower link is probably down.
STALE_LATE_MINUTES = 30;
STALE_LOST_MINUTES = 60;
  // Background used while data is stale. Near-black, but not pure black — the
  // status card has to sit on it and still read as a raised surface. Written as
  // a TColor literal ($00BBGGRR) because RGBToColor isn't a constant expression.
STALE_BG_COLOR = TColor($001F1916); // RGB(22, 25, 31)
  // How much of a trend dot's own range color survives while data is stale;
  // the remainder is STALE_BG_COLOR. Faded rather than flattened to grey so the
  // hi/lo banding is still readable, but a red history dot can no longer be
  // mistaken for a live hypo/hyper at a glance.
STALE_DOT_BLEND = 0.42;
  // Contrast a trend dot has to keep against the window background. The dots
  // are colored from the same palette that colors the background, so a reading
  // in the same band as the current one comes out all but invisible on its own
  // — a high dot on the high background measured 1.2:1. WCAG 1.4.11 (non-text
  // contrast) asks for 3:1; going higher drives every dot toward a muddy dark
  // tone and costs the color separation *between* the bands.
DOT_MIN_CONTRAST = 3.0;
  // Floor for the reading a dot shows when it is clicked open. Higher than the
  // one above: that buys a *shape* enough separation to be picked out, this is
  // a number the user has to read, and WCAG 1.4.3 asks 4.5:1 for text. What
  // argued against 4.5 for the dots — every band driven into the same muddy
  // tone — does not apply here, since only one dot is expanded at a time and
  // the background still carries the band.
DOT_TEXT_MIN_CONTRAST = 4.5;
  // How far the Lighter and Darker dot modes move a dot off its range color
  // before the contrast floor above is applied. Large enough to read as a
  // deliberate tint rather than a rendering artefact, small enough that the
  // band's hue is still recognisable. Expressed as the fraction of the way to
  // white; the darker side retains (1 - this) of each channel, which lands the
  // two roughly the same visual distance from the untouched color.
DOT_TONE_SHIFT = 0.55;
  // How much more colour the other half of a range's palette pair has to keep,
  // after both have been lifted clear of the background, before dcmAuto draws
  // the dot in it instead. A margin rather than a plain comparison: swapping
  // the colour a reading was given is only worth it when the gain is something
  // the eye can actually see, and on a dark window the two halves often come
  // out within a few percent of each other.
DOT_PAIR_CHROMA_MARGIN = 1.15;
  // How far apart, as a straight-line RGB distance, a dot has to be from the
  // color of the big reading before dcmAuto accepts it. The reading is
  // DarkenColor(background, 0.5) and DOT_MIN_CONTRAST lands a lifted dot at
  // almost exactly that lightness, so a dot whose range is the one the window
  // is currently showing arrives on top of the reading in both lightness *and*
  // hue and disappears into the digits. Measured cases: a dot that vanished sat
  // 2-27 away, one that read cleanly 66-116. 40 separates them with room on
  // both sides.
DOT_VALUE_SEPARATION = 40;
  // Background floor dcmAuto falls back to when nothing clears DOT_MIN_CONTRAST
  // without landing on the reading. Below the WCAG 3:1 the dots normally hold,
  // and deliberately so: a dot that is only just distinct from the window but
  // unmistakably distinct from the digits drawn across it is easier to find
  // than one that scores 3:1 and is the same color as the reading it overlaps.
  // Anything fainter than this is genuinely hard to see, so it is not taken.
DOT_FAINT_CONTRAST = 1.6;
  // The blanket darkening every dot got before the per-dot contrast pass
  // existed. Kept only so dcmClassic reproduces it exactly — see the note in
  // DotDisplayColor about why it cannot separate a dot from its background.
DOT_CLASSIC_DARKEN = -0.8;

type
  { TfBG }

{$ifdef DARWIN}
{$I ../../inc/mac/ns_app.inc}
{$endif}


{** Application main form.
  The `TfBG` class is responsible for the primary user interface: displaying
  current glucose readings, managing alerts, trends/dots, and exposing
  small helpers used by the application web server for remote clients.
  Important UI lifecycle methods (e.g., FormCreate, FormShow, FormDestroy)
  are documented to clarify their role during initialization and shutdown.
}
TDotInfo = record
  Top: integer;
  Height: integer;
  Visible: boolean;
end;

  // What a trend/prediction slot holds. Everything the trend surface's paint,
  // the popup menu, the click handlers and the JS bridge need to know about a
  // slot lives in a TTrendSlot; where it renders is the layout pass's business
  // (FTrendLayout/FPredictLayout). Replaces the old encoding that smeared this
  // state over per-dot control properties: sentinel control chars in Caption,
  // the value as a locale string in Hint, the time as H*100+M in Tag and the
  // range color in Font.Color.
TDotKind = (
  dkEmpty,   // no reading in this slot — nothing is drawn
  dkReading, // a real reading (solid disc; ringed while fresh)
  dkGap,     // provably missing reading between two known ones (faint hollow ring)
  dkPredict);// forecast value (× mark)

TTrendSlot = record
  kind: TDotKind;
  value: single;       // mmol/L (SetPointHeight's unit); interpolated for gaps
  text: string;        // reading formatted in the display unit; '' for gaps
  time: TDateTime;     // reading/forecast timestamp; nominal slot time for gaps
  ident: TColor;       // range identity color (DetermineColorForReading)
  lowPredict: boolean; // forecast at/below the low threshold (dkPredict only)
end;
PTrendSlot = ^TTrendSlot;

// TDotColorMode and DOT_COLOR_MODE_DEFAULT live in trndi.types, where uconf can
// see them too. The modes themselves are implemented in DotDisplayColor.

TfBG = class(TForm)
  apMain: TApplicationProperties;
  bSettings: TButton;
  bTouchMenu: TButton;
  bTouchSettings: TButton;
  bMenuPanelClose: TButton;
  bTouchFull: TButton;
  bTouchRefresh: TButton;
  bTouchHistory: TButton;
  bTouchExit: TButton;
  miGuidelines: TMenuItem;
  miBasalRate: TMenuItem;
  miReadingsSince: TMenuItem;
  miReport: TMenuItem;
  miReportSplit: TMenuItem;
  miExtLog: TMenuItem;
  miSep1: TMenuItem;
  miDNS: TMenuItem;
  miPredict: TMenuItem;
  pnTouchContents: TPanel;
  pnTouchRow1: TPanel;
  pnTouchRow2: TPanel;
  pnTouchMenu: TPanel;
  pnWarnlast: TLabel;
  lRef: TLabel;
  lMissing: TLabel;
  lInternet: TLabel;
  miADotAdjust: TMenuItem;
  miADotCount: TMenuItem;
  miDotsInView: TMenuItem;
  miExit: TMenuItem;
  miDebugBackend: TMenuItem;
  miDotVal: TMenuItem;
  miATouchAuto: TMenuItem;
  miATouchNo: TMenuItem;
  miATouchYes: TMenuItem;
  miASystemInfo: TMenuItem;
  miADots: TMenuItem;
  miATouch: TMenuItem;
  miAdvanced: TMenuItem;
  miSplit6: TMenuItem;
  miSplit5: TMenuItem;
  miHistory: TMenuItem;
  miPref: TMenuItem;
  miFloatOn: TMenuItem;
  pnOffReading: TPanel;
  pbNextProgress: TPaintBox;
  pnWarning: TPanel;
  pnMultiUser: TPanel;
  pnOffRangeBar: TPanel;
  Separator1: TMenuItem;
  miFullScreen: TMenuItem;
  miRefresh: TMenuItem;
  miSplit4: TMenuItem;
  miLimitExplain: TMenuItem;
  miSplit3: TMenuItem;
  miRangeLo: TMenuItem;
  miRangeHi: TMenuItem;
  miSplit2: TMenuItem;
  miLO: TMenuItem;
  miHi: TMenuItem;
  miInfo: TMenuItem;
  miSplit1: TMenuItem;
  miForce: TMenuItem;
  pnOffRange: TPanel;
  lArrow: TLabel;
  lDiff: TLabel;
  lVal: TLabel;
  miSettings: TMenuItem;
  pmSettings: TPopupMenu;
  mSplit5: TMenuItem;
  Separator2: TMenuItem;
  Separator4: TMenuItem;
  tAgo: TTimer;
  tProgress: TTimer;
  tClock: TTimer;
  tPing: TTimer;
  tSetup: TTimer;
  tInit: TTimer;
  tSwap: TTimer;
  tResize: TTimer;
  tMissed: TTimer;
  tTouch: TTimer;
  tMain: TTimer;
  miAlertSnooze: TMenuItem;
  miAlertSnooze15: TMenuItem;
  miAlertSnooze30: TMenuItem;
  miAlertSnooze60: TMenuItem;
  miAlertSnoozeOff: TMenuItem;
  miSnoozeMissing: TMenuItem;   // "Only outdated readings" submenu
  miSnoozeHigh: TMenuItem;      // "Only high" submenu
  miSnoozeLow: TMenuItem;       // "Only low" submenu
  procedure APIReceiver(const msg: string; etype: TrndiAPIMsg);
  procedure APICredentialsChanged(const newCreds: string);
  procedure bSettingsClick({%H-}Sender: TObject);
  procedure pnTouchButtonClick({%H-}Sender: TObject);
  procedure pnTouchButtonMouseDown({%H-}Sender: TObject; {%H-}Button: TMouseButton;
    {%H-}Shift: TShiftState; {%H-}X, {%H-}Y: Integer);
  procedure fbReadingsDblClick({%H-}Sender: TObject);
  procedure FormActivate({%H-}Sender: TObject);
  procedure FormWindowStateChange({%H-}Sender: TObject);
  procedure FormClick({%H-}Sender: TObject);
  procedure FormCloseQuery({%H-}Sender: TObject; var CanClose: boolean);
  procedure FormClose({%H-}Sender: TObject; var {%H-}CloseAction: TCloseAction);
  {** Initialize UI state, load configuration, start any required services,
      and prepare connections to backends and extensions.
      Called by the framework when the form instance is created.
   }
  procedure FormCreate({%H-}Sender: TObject);
  procedure FormDblClick({%H-}Sender: TObject);
  {** Shutdown and cleanup all resources, including timers, web server, and
      persistent connections. Called when the form is destroyed.
   }
  procedure FormDestroy({%H-}Sender: TObject);
  procedure FormKeyDown({%H-}Sender: TObject; var {%H-}Key: word;
    {%H-}Shift: TShiftState);
  procedure FormKeyPress({%H-}Sender: TObject; var Key: char);
  procedure lDiffClick({%H-}Sender: TObject);
  procedure lPredictClick({%H-}Sender: TObject);
  procedure miBasalRateClick({%H-}Sender: TObject);
  {** Hand @code(AGraph) the backend's basal profile, when it has one. }
  procedure AutoEnableBasalOverlay(AGraph: TfHistoryGraph);
  {** Hand @code(AGraph) the insulin deliveries cached by the last fetch, or
      clear the overlay when the setting or the backend rules them out. }
  procedure AutoEnableBolusOverlay(AGraph: TfHistoryGraph);
  {** Carbohydrates, on the same terms as the insulin overlay. }
  procedure AutoEnableCarbOverlay(AGraph: TfHistoryGraph);
  {** Draw the forecast past the last reading on @code(AGraph). }
  procedure AutoAddPredictionOverlay(AGraph: TfHistoryGraph);
  procedure miDNSClick({%H-}Sender: TObject);
  procedure miDotsInViewClick({%H-}Sender: TObject);
  procedure miExitClick({%H-}Sender: TObject);
  procedure miDotWindowClick(Sender: TObject);
  procedure BuildDotWindowMenu;
  procedure miATouchAutoClick({%H-}Sender: TObject);
  procedure miADotAdjustClick({%H-}Sender: TObject);
  procedure miADotCountClick({%H-}Sender: TObject);
  procedure miADotScaleClick({%H-}Sender: TObject);
  procedure miADotsClick({%H-}Sender: TObject);
  procedure miASystemInfoClick({%H-}Sender: TObject);
  procedure miATouchClick({%H-}Sender: TObject);
  procedure miATouchNoClick({%H-}Sender: TObject);
  procedure miATouchYesClick({%H-}Sender: TObject);
  {** Apply a choice from the Force Touchscreen menu: set the native override,
      check the chosen item and re-read HasTouch/HasMultiTouch, which the
      window's own gestures go by. }
  procedure SetTouchOverride(AItem: TMenuItem; AValue: TTrndiBool);
  procedure miDebugBackendClick({%H-}Sender: TObject);
  procedure miExtLogClick({%H-}Sender: TObject);
  procedure miGuidelinesClick({%H-}Sender: TObject);
  procedure miPredictClick({%H-}Sender: TObject);
  procedure miReadingsSinceClick({%H-}Sender: TObject);
  procedure miReportClick({%H-}Sender: TObject);
  {** Summarise the readings currently loaded, or only the last
      @code(sinceMinutes) of them when that is above 0. @code(valid) is false
      when there are none. }
  function BuildGlucoseReport(const sinceMinutes: integer = 0): TTrndiReportStats;
  {** The report as the dialog shows it. }
  function ReportAsHTML(const st: TTrndiReportStats): string;
  {** The report as it is written to a file: fixed-width, no markup. }
  function ReportAsText(const st: TTrndiReportStats): string;
  {** Ask for a path and write @code(body) there, reporting either outcome. }
  procedure SaveGlucoseReport(const body: string);
  procedure pmSettingsClose({%H-}Sender: TObject);
  procedure pnWarningClick({%H-}Sender: TObject);
  procedure pnWarningPaint({%H-}Sender: TObject);
  procedure pbNextProgressPaint({%H-}Sender: TObject);
  procedure speakReading;
  procedure FormMouseLeave({%H-}Sender: TObject);
  procedure FormMouseMove(Sender: TObject;{%H-}Shift: TShiftState; X, Y: integer);
  procedure FormMouseWheel({%H-}Sender: TObject; {%H-}Shift: TShiftState;
    WheelDelta: integer; {%H-}MousePos: TPoint; var Handled: boolean);
  procedure FormResize({%H-}Sender: TObject);
  {** Called when the form becomes visible after creation; performs final
      placement operations and triggers initial UI refreshes once all controls
      are initialized and loaded.
   }
  procedure FormShow({%H-}Sender: TObject);
  procedure FormPaint({%H-}Sender: TObject);
  procedure lAgoClick({%H-}Sender: TObject);
  procedure lArrowClick({%H-}Sender: TObject);
  procedure lDiffDblClick({%H-}Sender: TObject);
  procedure lgMainClick({%H-}Sender: TObject);
  procedure lTirClick({%H-}Sender: TObject);
  procedure lValClick({%H-}Sender: TObject);
  procedure lValDblClick({%H-}Sender: TObject);
  procedure lValMouseDown({%H-}Sender: TObject; Button: TMouseButton;
    {%H-}Shift: TShiftState; X, Y: integer);
  procedure lValMouseUp({%H-}Sender: TObject; {%H-}Button: TMouseButton;
    {%H-}Shift: TShiftState; {%H-}X, {%H-}Y: integer);
  procedure lValStartDrag({%H-}Sender: TObject; var {%H-}DragObject: TDragObject);
  procedure miAnnounceClick({%H-}Sender: TObject);
  procedure miFloatOnClick({%H-}Sender: TObject);
  procedure miAlertSnooze15Click({%H-}Sender: TObject);
  procedure miAlertSnooze30Click({%H-}Sender: TObject);
  procedure miAlertSnooze60Click({%H-}Sender: TObject);
  procedure miAlertSnoozeOffClick({%H-}Sender: TObject);
  {** Shared handler for the per-kind snooze submenus: the parent's Tag is
      the TAlertKind, the item's Tag the minutes (0 = resume that kind). }
  procedure miSnoozeKindClick(Sender: TObject);
  procedure lInternetClick({%H-}Sender: TObject);
  procedure miHistoryClick({%H-}Sender: TObject);
  procedure miForceClick({%H-}Sender: TObject);
  procedure miLimitExplainClick({%H-}Sender: TObject);
  procedure miSettingsClick({%H-}Sender: TObject);
  {$ifdef DARWIN}
  procedure ShowAboutDialog({%H-}Sender: TObject);
  procedure CheckForUpdatesMenuClick({%H-}Sender: TObject);
  {** Quit requests that arrive as an Apple Event (the Dock menu's Quit, a
      quit sent by another app) go through Close here, so the user gets the
      minimize-or-close prompt; Cancel is raised when they decline. }
  procedure MacQueryEndSession(var Cancel: boolean);
  {$endif}
  procedure pnOffReadingPaint({%H-}Sender: TObject);
  procedure pmSettingsMeasureItem({%H-}Sender: TObject; ACanvas: TCanvas;
    var AWidth, AHeight: integer);
  {$ifdef Windows}
  procedure pmSettingsDrawItem(Sender: TObject; ACanvas: TCanvas;
    ARect: TRect; AState: TOwnerDrawState);
  {$endif}
  procedure pmSettingsPopup({%H-}Sender: TObject);
  procedure pnMultiUserClick({%H-}Sender: TObject);
  procedure pnOffRangeClick({%H-}Sender: TObject);
  procedure tAgoTimer({%H-}Sender: TObject);
  procedure tProgressTimer({%H-}Sender: TObject);
  procedure tClockTimer({%H-}Sender: TObject);
  procedure tEdgesTimer({%H-}Sender: TObject);
  procedure tInitTimer({%H-}Sender: TObject);
  procedure tPingTimer({%H-}Sender: TObject);
  procedure tResizeTimer({%H-}Sender: TObject);
  procedure tMainTimer({%H-}Sender: TObject);
  procedure tMissedTimer({%H-}Sender: TObject);
  procedure tSetupTimer({%H-}Sender: TObject);
  procedure tSwapTimer({%H-}Sender: TObject);
  procedure tTouchTimer({%H-}Sender: TObject);
  procedure UpdateConnectionBadgeBackgroundBounds;
  procedure TfFloatOnHide(Sender: TObject);
  {** Long press on the labels that, unlike lVal, do not drag the window. }
  procedure LongPressMouseDown({%H-}Sender: TObject; Button: TMouseButton;
    {%H-}Shift: TShiftState; X, Y: integer);
  procedure LongPressMouseUp({%H-}Sender: TObject; {%H-}Button: TMouseButton;
    {%H-}Shift: TShiftState; {%H-}X, {%H-}Y: integer);
  {$ifdef DEBUG}
  procedure miDebugUXMsgClick(Sender: TObject);
  procedure miDebugLogClick(Sender: TObject);
  procedure miDebugLoadTextClick(Sender: TObject);
  procedure miDebugLogAPIClick(Sender: TObject);
  {$endif}
  {$ifdef TEST}
  // Test accessors
{$I ../../tests/inc/umain_fbg.inc}
  {$endif}
private
  procedure LayoutTouchMenu;
  {** Arm the long-press timer for a press at X, Y (in the pressed control's
      coordinates). Only remembers the point when there is no touch screen. }
  procedure StartLongPress(X, Y: integer);
  {** The press ended or turned into something else: no menu for it. }
  procedure StopLongPress;
  {** Whether the pointer has left the drag slop around the press point. }
  function PastDragSlop(X, Y: integer): boolean;
  procedure TouchMenuAction(Sender: TObject);
  function AlertsSnoozed: boolean;
  function GetSensorBadgeText: string;
  procedure HideConnectionBadge;
  procedure EnsureConnectionBadgeControls;
  procedure ApplyConnectionBadgeLayout(const DisplayStatus: string;
    const DisplayColor: TColor; const IsCentered: boolean);
  procedure SetAlertSnoozeMinutes(const Minutes: integer);
  procedure UpdateAlertSnoozeMenu;
  {** Build one "Only …" submenu (1 h / 2 h / 4 h / resume) for a kind. }
  function AddKindSnoozeMenu(const AKind: TAlertKind; const ACaption: string): TMenuItem;
  {** Menu caption for a per-kind snooze submenu. }
  function SnoozeKindName(const AKind: TAlertKind): string;
  {** "Snoozed until hh:mm" when the whole set is paused, "Some alerts snoozed
      until hh:mm" when only some kinds are, '' when nothing is. }
  function SnoozeStatusText: string;
  function SnoozeIsPartial: boolean;
  function ClassifyConnectionStatus(const ErrorText: string): string;
  procedure SetConnectionBadge(const StatusText: string; const BadgeColor: TColor);
  procedure RefreshConnectionBadge;
  procedure ShutdownBackgroundThreads;
private
  FStoredWindowInfo: record // Saved geometry and window state for restore/toggle
    Left, Top, Width, Height: integer;
    WindowState: TWindowState;
    BorderStyle: TFormBorderStyle;
    FormStyle: TFormStyle;
    Initialized: boolean;
    end;
  titlecolor: boolean;
  FShuttingDown: boolean; // Flag to prevent recursive shutdown calls
  FLastExceptionMsg: string; // Unhandled-exception text already shown once; repeats go to the log only
  FExceptionDialogActive: boolean; // An unhandled-exception dialog is up; faults raised meanwhile are dropped
  FShutdownScreen: boolean; // Shutdown screen is up: skip normal paint/resize work
  FCloseAfterFormCreate: boolean; // Flag to close form after initialization completes

    // Performance optimization fields
  FLastReadingsHash: cardinal; // Hash of last readings for change detection
  FLastDotTimeBucket: int64; // 5-min wall-clock bucket of the last dot placement
  FLatestIsFresh: boolean; // Latest reading within the freshness threshold (draws the newest dot ringed)
  FTrendDataStale: boolean; // Latest fetch was not fresh — fades the trend dots
                            // (DetermineColorForReading) so the frozen trace
                            // doesn't read as a live plot. Set by
                            // ApplyFetchedReadings, which owns the verdict.
  FLastAPICall: TDateTime; // Timestamp of the last successful API call
  FCachedReadings: array of BGReading; // Readings saved from last fetch
  FCachedPredictions: BGResults; // Forecast last published to the web API; guarded by FReadingsLock
  FLastUIColor: TColor;
  FLastUICaption: string;
  FLastTir: string;
  FLastTirHint: string; // TIR percentage behind the caption — drives the tint
  FNightDimmed: boolean; // last night-dim window state CheckNightDim saw, so a
                         // boundary crossing repaints exactly once
  FTitleTintedFromBanner: boolean; // setColorMode lent the off-range banner's
                                   // colour to the title bar. Both DWM's
                                   // caption colour and the drawn bar keep
                                   // whatever they were last given, so the
                                   // tint has to be taken back explicitly
                                   // once the banner stops carrying it.
  FLastConnectionStatus: string;
  FLastConnectionColor: TColor; // Colour that came with FLastConnectionStatus,
                                // so the badge can be re-laid-out without
                                // reading back a colour the snooze chip set
  FLastConnectionDetail: string;
  FSnoozeBadgeShown: boolean;   // The connection badge currently carries the
                                // alert-snooze text; tAgoTimer drops it once
                                // the pause lapses
  FConnectivityThread: TConnectivityCheckThread;
  FPingThread: TConnectivityCheckThread;
  FPredictionThread: TPredictionThread;
  FGlucoseFetchThread: TGlucoseFetchThread;
  FBootFetchPending: boolean; // True while the splash-time first fetch is in
                              // flight; gates the boot-failure warning panel.
  FBootConnectPending: boolean; // True from FormCreate until api.Connect has
                                // succeeded on the boot worker; only the boot
                                // fetch may use the backend until then.
  FBootConnectError: string;    // Connect failure text handed from the worker
                                // to DeferredBootConnectFailure.
  FBootConnectNeedsUser: boolean; // ..and whether the backend called it the
                                // user's to fix (TrndiAPI.errorNeedsUser)
  FBootFetchAttempts: integer;  // tBootFetch ticks since the last ArmBootFetch
  FReloginOffered: boolean;     // The re-login prompt was shown for the
                                // current expired-login episode; cleared
                                // once the connection is OK again.
  FReloginBusy: boolean;        // The re-login prompt or helper is running
  FApiSetupKey: string;         // remote.type|remote.target the live api was created from
  FBootRetryPending: boolean;   // A transient boot Connect failure is counting
                                // down to its next attempt (card on screen).
  FBootRetryAt: TDateTime;      // When that attempt is due.
  FBootRetryAttempts: integer;  // Transient Connect failures in a row; drives
                                // the backoff and is reset once Connect works.
  FSafeModeRequested: boolean;  // Ctrl held at launch: skip extension loading.
  FPendingApiMsg: string;       // APIReceiver marshal slot for a worker-thread
  FPendingApiMsgType: TrndiAPIMsg; // emit, delivered via Synchronize.
  FHistoryFetchThread: THistoryFetchThread;
  FHistoryCache: BGResults;    // The last day of readings, newest first; see HeldReadings
  FHistoryCacheAt: TDateTime;  // When FHistoryCache was fetched; 0 = never
  // Shared guard: true while EITHER a TGlucoseFetchThread or
  // THistoryFetchThread is interacting with the TrndiAPI. Both backends
  // mutate api.lastErr (exposed as api.errormsg), so concurrent workers
  // would cross-wire error state. Reads/writes happen on the main thread
  // only (Request* sets it, Apply*Result clears it via Synchronize), which
  // serializes worker creation and keeps only one worker on api at a time.
  // TPredictionThread also calls into api but cannot take this flag - it is
  // spawned from the glucose worker's ApplyResult while that fetch still
  // holds it - so both Request* methods check FPredictionThread separately.
  FApiCallInFlight: boolean;
  FFetchThreadDetached: boolean; // Set when shutdown gave up waiting on the
                                 // fetch worker and detached it; gates the
                                 // api/native free in FormDestroy so the
                                 // still-running worker doesn't UAF.
  tUpdateCheck: TTimer;       // One-shot deferred CheckForUpdates trigger so
                              // the first network attempt doesn't compete
                              // with the form's first WM_PAINT.
  FUpdateCheckScheduled: boolean;
  FNoMultiMode: boolean;      // --no-multi on the command line: skip the account picker, run single-user on the default settings
  FKioskMode: boolean;        // --kiosk on the command line: start fullscreen,
                              // keep the system awake, skip the update popup
  FKioskApplied: boolean;     // Fullscreen/keep-awake done (FormShow can rerun)
  tKioskApply: TTimer;        // One-shot deferred kiosk activation — entering
                              // fullscreen inside FormShow itself fights the
                              // WM's initial map/placement on some platforms
  tDotScroll: TTimer;         // Debounce for wheel-driven dot-count changes —
                              // ApplyTrendDotCount rebuilds every dot control,
                              // far too heavy to run once per wheel notch.
                              // Runtime-created on first wheel event.
  FDotScrollAccum: integer;   // Wheel delta accumulated toward a full ±120
                              // notch (touchpads send many sub-notch deltas)
  FDotScrollTarget: integer;  // Pending dot count while the debounce runs
                              // (0 = nothing pending)
  FInlineNotice: TPanel;      // Transient in-window notice ("Trend: 24 readings
                              // · 2 h", a click explanation); hides itself.
                              // Runtime-created on first use.
  FInlineNoticeText: TLabel;  // The notice's wrapped text
  tInlineNotice: TTimer;      // One-shot: hides FInlineNotice
  FAgoOverdue: boolean;       // The newest reading is older than one interval:
                              // tAgoTimer tints the age badge amber until the
                              // next reading lands or the stale card takes over
  lClock: TLabel;             // The clock's slot at the top of the window.
                              // Shown while fullscreen with main.clock on;
                              // in a window it only marks where the clock
                              // swap starts and ends. Runtime-created.
  tClockOverlay: TTimer;      // 1 s caption refresh; runs only while lClock
                              // is visible so it costs nothing otherwise
  FClockOverlayMinute: integer; // Minute last rendered — gates the JS/relayout
                                // work to actual minute flips
  tClockSwap: TTimer;         // Frame tick of the clock/reading swap
  FClockSwapOn: boolean;      // The clock is, or is moving to, the hero place
  FClockSwapFrom: double;     // Swap position when the running move began
  FClockSwapStart: QWord;     // GetTickCount64 at that moment
  FUpdateCheckThread: TUpdateCheckThread;
  FUpdateCheckInFlight: boolean; // True while a TUpdateCheckThread is running.
                                 // Main-thread-only; gates the menu/keyboard
                                 // triggers so repeated clicks don't queue a
                                 // duplicate network request.
  tBootFetch: TTimer;         // One-shot trigger for the first async fetch;
                              // fires only after Application.Run is pumping
                              // the message loop so the form has painted.
  tBootRetry: TTimer;         // 1 Hz countdown to the next boot Connect attempt
  tBootSpinner: TTimer;       // Animates the braille spinner glyph in lVal
                              // while FBootFetchPending is true; self-stops
                              // on the first tick after the flag clears.
  FBootSpinnerFrame: integer;
  FInternetBadgeBg: TShape;
  FInternetBadgeShadow: TShape;
  FTrendArrow: TTrendArrow; // Rotating trend arrow overlay (created when RotatingArrow is on)
  FPredictStrip: TPredictionStrip; // Text rendering of the forecast, lower right (created in FormCreate)
  FTirBadge: TStatBadge;           // Time-in-range readout, top right (created in FormCreate)
  FAgoBadge: TStatBadge;           // Reading-age readout, top left; its Font is the top band's face
  FPredictAnchor: TDateTime;   // Time the strip's countdown headers were last measured from
  FPredictAnchorMin: integer;  // Minimum minutes past that anchor a prediction had to lie
  FLastArrowAngle: single;  // Last computed trend-arrow angle (shared with the float window)
  FDiffRateMgdl: double;    // The change lDiff shows, as mg/dL per interval (drives its tint)
  FDiffRateKnown: boolean;  // False while lDiff shows the '--' placeholder or is cleared
  FDiffText: string;        // The delta with its sign, for surfaces without a chevron (the float)
  FWarnSeverity: TWarnSeverity; // Current warning level — drives layout in fixWarningPanel
  FWarnExpanded: boolean;       // Inline-expand toggle (set by pnWarningClick)
  FWarnBannerBaseH: integer;    // Collapsed banner height (px) — read by pnWarningPaint
  FWarnPulseSecond: integer;    // Second the wsSoon pulse last repainted on
  FProgressPulsing: boolean;    // Set by pbNextProgressPaint while both fills are full
  FProgressDrainFrom: double;   // Combined progress (0..2) the arrival drain animates down from (0 = no drain running)
  FProgressDrainStart: QWord;   // GetTickCount64 when the arrival drain started
  FProgressPaintedFrac: double; // Combined progress (0..2) of the last frame actually painted
  FProgressPaintedLvl1: integer;   // Quantised primary-line fill (px) of the last painted frame
  FProgressPaintedLvl2: integer;   // Quantised overtime-line fill (px) of the last painted frame
  FProgressPaintedColor: TColor;   // Primary-line colour of the last painted frame
  FProgressPaintedW: integer;      // Box size the last frame was painted at — a
  FProgressPaintedH: integer;      // resize means the frame on screen may be partial
  FResizePending: boolean;      // A relayout was requested while minimized; replayed on restore
  FStaleStage: TStaleStage;     // Escalation step of the active stale card
  FNextFetchAt: TDateTime;      // When tMain will fire next; drives the retry countdown
  FForceRefresh: boolean; // Force bypass of cached API reads on wake
  FLastFetchHadData: boolean; // true when last API call returned ≥1 readings (used to avoid reusing cache after an empty fetch)
  FCachedReadingsValid: boolean; // Fast-path flag to avoid lock when cache is empty (volatile-like)

  FReadingsLock: TRTLCriticalSection; // Protect cached readings shared with web server thread

    // History-slot data. Dynamic array; allocated 1-based (index 0 unused),
    // size ACTIVE_DOTS+1. TrendSlots[ACTIVE_DOTS] is the newest slot.
  TrendSlots: array of TTrendSlot;
    // Forecast-slot data (drawn as ×) shown to the right of the trend when
    // dot mode is enabled. 0-based, fixed length PREDICTION_DOT_COUNT.
  PredictionSlots: array of TTrendSlot;
    // The one control the whole trend paints on (see TTrendSurface).
  FTrendSurface: TTrendSurface;
    // Where each slot renders, recomputed by UpdateTrendDots: the marker's
    // square box (or the expanded value-text box) in surface/client
    // coordinates, and whether the slot draws at all (data present + narrow-
    // window stride). Parallel to TrendSlots (1-based) / PredictionSlots.
  FTrendLayout: array of TRect;
  FTrendVisible: array of boolean;
  FPredictLayout: array of TRect;
  FPredictVisible: array of boolean;
    // Uniform history-dot diameter of the last layout pass; FormPaint anchors
    // the threshold lines against it.
  FTrendDotDiameter: integer;
    // The range bands FormPaint composited in its last pass (empty when it
    // drew none), in client rows. TrendBackdropColorAt reads them so a dot's
    // knockout halo takes the exact tone under the dot, band tint included.
  FPaintedBands: array of TRangeBand;
    // Reading-arrival slide (see StartTrendSlide). FTrendAnchor is the slot
    // anchor of the last placement (0 before the first); FTrendSlideBy is how
    // many slots the anchor advanced in the placement UpdateTrendDots is about
    // to lay out (0 = no slide). While a slide runs, FTrendLayout holds the
    // eased in-between boxes; From/To are where each slot started and rests.
  FTrendAnchor: TDateTime;
  FTrendSlideBy: integer;
  FTrendSlideFrom: array of TRect;
  FTrendSlideTo: array of TRect;
  FTrendSlideStart: QWord;
  tTrendSlide: TTimer;        // Frame tick of the slide; runtime-created on
                              // the first slide, disabled between slides.
    // Background fade (FadeBackgroundTo): on a range change the window colour
    // eases from the tone on screen to the new one instead of snapping.
  FBgTarget: TColor;          // Colour the window is heading for; fBG.Color once the fade lands. The title bar follows this, not the frames
  FBgFadeFrom: TColor;        // Tone the running fade started from
  FBgFadeStart: QWord;        // GetTickCount64 when it started
  FBgColorSet: boolean;       // A reading colour has been shown; the first is applied without a fade
  tBgFade: TTimer;            // Frame tick of the fade; runtime-created on the first fade
    // Which dot the last surface mouse-press landed on, so release-on-the-
    // same-dot can be required before acting (mirrors per-control Click).
  FDownIsPredict: boolean;
  FDownDotIx: integer;
    // A click on a reading dot shows every reading's value beside its dot
    // (PaintDotLabels); this is that shared state. Relayouts clear it (see
    // tResizeTimer).
  FDotsExpanded: boolean;
    // History slot the mouse is over (1-based like TrendSlots; 0 = none).
    // TrendSurfacePaint draws that reading ringed, with a label carrying
    // its value and time (PaintHoverDot).
  FHoverDotIx: integer;
    // Prediction slot the mouse is over, as its PredictionSlots index + 1
    // (0 = none). Drawn ringed, with a hollow label (PaintHoverDot).
  FHoverPredictIx: integer;
  FDotWindowMenu: TMenuItem; // Trend window submenu (built once on first popup)
  multi: boolean; // Multi user
  multinick: string;
  MediaController: TSystemMediaController;
  FWebServer: TObject; // TTrndiWebServer - using TObject to avoid circular dependency
  FWebGraph: TfHistoryGraph; // Never-shown graph the web API renders /history.png from
  tWebServerStart: TTimer;

  Chroma: TRazerChromaBase;
  FExtLastLevel: string; // Last level name broadcast to extensions ('' = none yet)
  FExtLastConnection: string; // Last connection status id broadcast to extensions ('' = none yet)
  FExtLastSnooze: string; // Last snooze state broadcast to extensions (active|until key)
  FAlertEngine: TAlertEngine;
  FReservoirStep: integer; // Lowest reservoir step already notified (0 = none); persisted in alerts.reservoir.step
  FSensorExpiryStep: integer; // Lowest sensor-expiry step already notified (0 = none); persisted in alerts.sensor.step
  FPumpBatteryStep: integer; // Lowest pump-battery step already notified (0 = none); persisted in alerts.battery.step
  procedure PersistAlertState(Sender: TObject);
  {** Notify once per reservoir step (30/25/20/15/10/5 U) as a pump backend's
      cartridge runs down. No-op for backends that report no reservoir. }
  procedure CheckPumpReservoir;
  {** Notify once per sensor-expiry step (24/8/4/2/1 h) as a session runs out.
      No-op for backends that report no sensor life. }
  procedure CheckSensorExpiry;
  {** Notify once per pump-battery step (20/15/10/5/2 %) as the battery runs
      down. No-op for backends that report no pump battery. }
  procedure CheckPumpBattery;
  procedure tUpdateCheckTimer(Sender: TObject);
  procedure tKioskApplyTimer(Sender: TObject);
  procedure tDotScrollTimer({%H-}Sender: TObject);
  procedure tTrendSlideTimer({%H-}Sender: TObject);
  procedure tBgFadeTimer({%H-}Sender: TObject);
  procedure tClockOverlayTimer(Sender: TObject);
  {** Show/hide/refresh the persistent fullscreen clock. Cheap to call often:
      it only re-renders on a minute flip, on first show, or when ForceLayout
      says geometry changed (resize, fullscreen toggle). }
  procedure UpdateClockOverlay(const ForceLayout: boolean = false);
  procedure tClockSwapTimer({%H-}Sender: TObject);
  {** Start moving the clock to the hero place (AOn) or back to its slot. }
  procedure SetClockSwap(AOn: boolean);
  {** Put the reading back at once, without the move. }
  procedure StopClockSwap;
  {** True from the first frame of the move out to the last of the move back. }
  function ClockSwapActive: boolean;
  {** 0 with the reading in the hero place, 1 with the clock there. }
  function ClockSwapPosition: double;
  {** Keep the trend arrow hidden behind the clock; layout re-shows it. }
  procedure HideArrowForClockSwap;
  {** lVal's painting while the swap is active: both texts on their way. }
  procedure PaintClockSwap({%H-}Sender: TObject);
  {** True when the form is effectively fullscreen — the same multi-condition
      test DoFullScreen toggles on, extracted so kiosk activation and the
      clock overlay agree with it about what "fullscreen" means. }
  function IsFullscreenNow: boolean;
  procedure tBootFetchTimer(Sender: TObject);
  procedure tBootSpinnerTimer(Sender: TObject);
  procedure StopBootSpinner;
  {** (Re)arm the one-shot boot-fetch timer. FormCreate arms it last; the
      connect-failure path arms it again after the backend was replaced. }
  procedure ArmBootFetch(const DelayMs: integer);
  {** Called by FormClose when the user declines the quit prompt. The prompt
      runs with FShuttingDown raised, which makes a boot worker finishing its
      Connect meanwhile (or a tBootFetch tick) abort without clearing
      FBootConnectPending; re-arm the boot fetch so the connect is retried. }
  procedure ResumeBootAfterCancelledClose;
  {** Runs on the main thread, from the boot worker's Synchronize, once
      api.Connect succeeded: settles the thresholds (wizard fallback, user
      overrides), seeds the level alerts and queues extension loading. Must
      complete before the worker's getReadings, which stamps levels. }
  procedure ApplyConnectedApi;
  {** Queued by ApplyConnectResult when the boot Connect failed: error dialog,
      Settings, then retry with the new backend or quit if nothing changed.
      Runs after the worker has left Synchronize so a quit from the dialog
      does not wait on a parked thread. }
  procedure DeferredBootConnectFailure(Data: PtrInt);
  {** True when the running backend offers an assisted browser login
      (TrndiAPI.supportsWebLogin), i.e. an expired login can be renewed
      straight from the main window. }
  function ApiSupportsWebLogin: boolean;
  {** Ask whether to log in again, explaining AReason, then run the backend's
      login helper, store the captured credential and reconnect with it.
      Returns @true once the reconnect is under way; @false when the user
      declined, the helper failed (already explained), or a prompt is
      already open. }
  function OfferWebRelogin(const AReason: string): boolean;
  {** Called with each fetch error: when the backend rejected its saved
      login and can renew it in a browser, queue the re-login prompt once
      per episode. }
  procedure MaybeOfferRelogin(const ErrorText: string);
  {** Queued by MaybeOfferRelogin so the prompt runs from the message loop,
      not from inside a worker's Synchronize. }
  procedure DeferredOfferRelogin(Data: PtrInt);
  {** Replace api with a fresh instance built from the stored settings and
      run the boot connect again. Waits for workers still using the old
      instance. Falls back to the setup screen when the backend cannot be
      created. ANewCreds, when not empty, is stored as the credential first. }
  procedure ReconnectApi(const ANewCreds: string);
  {** True when a boot Connect error reads as transient (network down, DNS,
      timeout, empty answer) rather than something only the user can fix
      (wrong address, rejected login, unreadable token). }
  function IsRetryableBootError(const ErrorText: string): boolean;
  {** Transient boot Connect failure: keep the window up, show the error on
      the status card with a countdown, and try again with backoff. }
  procedure BeginBootRetry(const ErrorText: string);
  {** Stop the countdown and run the boot Connect again right away. }
  procedure RetryBootNow;
  {** Called once Connect succeeded: stand the countdown and its card down. }
  procedure ClearBootRetry;
  procedure tBootRetryTimer(Sender: TObject);
  {** Queued by ApplyConnectedApi: extension loading raises modal permission
      prompts, which must not run while the worker is parked in Synchronize. }
  procedure DeferredLoadExtensions(Data: PtrInt);
  {** Drop to the "Setup" screen: no usable backend, the reading area becomes
      a button into Settings. Safe both during FormCreate and afterwards. }
  procedure EnterSetupScreen;
  {** Main-thread half of APIReceiver: shows/logs the message. }
  procedure DeliverApiMessage(const msg: string; etype: TrndiAPIMsg);
  procedure DeliverPendingApiMessage;
  {** Disable a fired one-shot timer and drop the reference to it, without
      freeing it. Every caller runs from inside the timer's own OnTimer, where
      a free would tear down the widgetset timer whose callback is still on the
      stack. The timers are owned by the form, so the object goes with it. }
  procedure RetireOneShotTimer(var ATimer: TTimer);
  {** Show a short message inside the window for a couple of seconds — the
      wheel's trend-window readout, or the explanation behind a click on a
      label that used to open a modal. Replaces whatever notice is up. }
  procedure ShowInlineNotice(const AText: string);
  procedure tInlineNoticeTimer(Sender: TObject);
  procedure InlineNoticeClick(Sender: TObject);
  {** A window length as "50 min", "2 h" or "24 h" — FormatStaleAge's
      vocabulary, but whole hours never become "1 d 0 h". }
  function FormatSpan(const Minutes: int64): string;
  {** "Trend: N readings · span" for the wheel/menu readout. }
  function TrendWindowNotice(const Count: integer): string;
  {** The sentence pnMultiUserClick shows: which account this window follows. }
  function MultiUserDescription: string;
  {** Everything that happens when the data on screen stops being fresh:
      the stale card, the connection badge, the hidden forecast, the faded
      trace and the missing-data alert. Called by ApplyFetchedReadings for a
      stale fetch and by CheckFreshnessTick when the threshold passes between
      fetches. ErrorMsg is the backend's error, empty when the fetch worked. }
  procedure EnterStaleState(const ErrorMsg: string; const Boot: boolean);
  {** tAgo's 15 s freshness watch: flips the window to the stale state as
      soon as the newest reading crosses the threshold, instead of waiting for
      the next fetch to notice. }
  procedure CheckFreshnessTick;
  {** The connection badge's colour while the server answers but has no new
      reading: the stale card's stage tint, so the two escalate together. }
  function StaleBadgeColor: TColor;
  procedure OnSystemWake;
  procedure OnNoticeClick;
  procedure DeferredPostFetchResize(Data: PtrInt);

  function setColorMode: boolean;
  function setColorMode(bg: tColor; const nocolor: boolean = false): boolean;
  {** True while the night-dim window (ux.night_dim + from/to hours) covers the
      current wall-clock time. Says nothing about whether dimming is actually
      painted — setColorMode only dims the calm in-range color. }
  function NightDimActive: boolean;
  {** Once-a-minute-ish boundary watch (driven from tAgo): when the night-dim
      window opens or closes with no reading arriving to repaint the UI, re-run
      the color pipeline so the change shows up on time. }
  procedure CheckNightDim;
  function setSingleColorMode: boolean;
  procedure SetLang;
  procedure fixWarningPanel;
  procedure showWarningPanel(const message: string;
    severity: TWarnSeverity = wsCritical;
    clearDisplayValues: boolean = false; showDetails: boolean = true);
  procedure hideWarningPanel;
  procedure GetWarnSeverityVisual(severity: TWarnSeverity;
    out tintColor: TColor; out opacity: byte; out layout: TWarnLayout);
  {** Escalation step for the currently displayed outage, derived from the age
      of @code(lastDataReading) against @link(STALE_LATE_MINUTES) /
      @link(STALE_LOST_MINUTES). Returns @code(stDelayed) when no reading has
      ever arrived, so a cold boot doesn't open on a red panel. }
  function CurrentStaleStage: TStaleStage;
  {** Render a minute count as a compact human duration ("7 min", "1 h 12 min",
      "2 d 3 h") for the stale card headline. }
  function FormatStaleAge(const Minutes: int64): string;
  {** Compose the three text rows of the stale card: @code(Headline) (live age),
      @code(Detail) (last reading and retry countdown) and @code(Extra) (the
      backend message and freshness threshold, shown only when expanded). }
  procedure BuildStaleCardText(out Headline, Detail, Extra: string);
  {** Recompute and repaint the stale card in place. Called once per second by
      @link(tMissedTimer) so the age and retry countdown stay live without
      going through the full resize path. }
  procedure RefreshStaleCard;
  procedure CalcRangeTime;
  function GetValidatedPosition: TrndiPos;
    {** Acquire the latest reading(s) and process them for display.
        @param(boot  Treat as initial load to bypass some caches.)
        @returns(True when the UI should be refreshed based on new values.)
     }
  function updateReading(boot: boolean = false): boolean;
  {** Map incoming readings to the visual trend slots. This function sorts and
      anchors readings to a fixed grid (5-minute intervals) and updates the
      state of `TrendSlots` accordingly.
      @param(Readings The array of BGReading to map.)
      @returns(True when the slots were actually re-placed; False when the call
        short-circuited because neither the readings nor the wall-clock slot
        grid had moved since the last placement.)
   }
  function PlaceTrendDots(const Readings: array of BGReading): boolean;
  {** Re-place the trend dots while data is stale, so the trace keeps marching
      left and vacates the newest slots instead of freezing with the last
      reading parked in the "now" column. Cheap enough to call every second:
      @link(PlaceTrendDots) short-circuits until the slot grid or the readings
      actually move, and the relayout is skipped with it. }
  procedure RefreshStaleTrendDots;
  {** Return the mean as a formatted string using the requested unit.
      - mmol/L: one decimal place
      - mg/dL: integer (no decimals)
      - NumReadings (default NUM_DOTS): number of visual slots to average.
        If NumReadings = -1 the function will average *all* available non-empty
        readings in `bgs`.
      Returns empty string when no readings are available. */}
  function BGMean(const UnitPref: BGUnit = BGUnit.mmol; const NumReadings: integer = NUM_DOTS): string;
  {** (Re)allocate TrendSlots for the current ACTIVE_DOTS and PredictionSlots
      for PREDICTION_DOT_COUNT, and make sure the trend surface exists. Slot
      data is cleared; PlaceTrendDots refills it. }
  procedure InitTrendModel;
  procedure ApplyTrendDotCount(newCount: integer);
  {** Slot data of the dot whose on-screen box contains P (surface/client
      coords), or nil. AIsPredict/AIndex report which array and index matched.
      The pointer aims into a dynamic array — use it transiently and never
      across InitTrendModel. }
  function DotHitAt(const P: TPoint; out AIsPredict: boolean;
    out AIndex: integer): PTrendSlot;
  {** Hit-test callback for the trend surface's CM_HITTEST: true only over a
      visible dot, so the surface stays mouse-transparent elsewhere. }
  function TrendSurfaceHit(const P: TPoint): boolean;
  procedure TrendSurfacePaint({%H-}Sender: TObject);
  {** The color the window shows at client row AY before the trend is drawn:
      the form color with FormPaint's range bands composited over it. The dot
      halos are drawn in this so they knock out the digits and arrow behind a
      dot without leaving a visible ring on the band tint. }
  function TrendBackdropColorAt(AY: integer): TColor;
  {** The window backdrop's own colour at client row AY, before the range
      bands: the form colour with the vertical gradient applied (flat in
      high-contrast mode and on the shutdown screen). AQuantized snaps the
      row to BACKDROP_GRADIENT_STEPS so repeated samples share colours. }
  function BackdropColorAt(AY: integer; const AQuantized: boolean = false): TColor;
  {** Fill ARect of ACanvas with the slice of the window backdrop that lies
      under it. AClientTop is the canvas owner's Top in form-client
      coordinates (0 for the form itself), so a child control painting its
      own background lands on the same gradient as the form around it. }
  procedure PaintBackdrop(ACanvas: TCanvas; const ARect: TRect;
    AClientTop: integer);
  procedure TrendSurfaceMouseDown({%H-}Sender: TObject; {%H-}Button: TMouseButton;
    {%H-}Shift: TShiftState; X, Y: integer);
  procedure TrendSurfaceMouseUp({%H-}Sender: TObject; Button: TMouseButton;
    {%H-}Shift: TShiftState; X, Y: integer);
  procedure TrendSurfaceMouseMove({%H-}Sender: TObject; {%H-}Shift: TShiftState;
    X, Y: integer);
  {** Clears the hovered dot when the mouse leaves it. The surface is
      hit-transparent between dots, so this also fires dot to dot. }
  procedure TrendSurfaceMouseLeave({%H-}Sender: TObject);
  {** The hovered history slot if it should get its ring and label right
      now (visible reading, not in privacy mode), else 0. }
  function ActiveHoverDot: integer;
  {** The hovered prediction slot (0-based) if it should get its ring and
      label right now (visible forecast, not in privacy mode), else -1. }
  function ActivePredictHover: integer;
  {** Draw ASlot's mark in its layout box ARect at full strength inside a
      ring, with a label above it (below when there is no room) carrying the
      value and its time: filled for a reading, hollow for a forecast
      (APredict). Drawn on top of the rest of the trend. }
  procedure PaintHoverDot(ACanvas: TCanvas; ASlot: PTrendSlot;
    const ARect: TRect; APredict: boolean; AFontName: string);
  {** Draw every visible reading's value beside its dot, above or below
      depending on where the curve leaves room, thinned out when the dots
      sit closer than the values are wide. AHoverIx (0 = none) is left to
      PaintHoverDot. }
  procedure PaintDotLabels(ACanvas: TCanvas; AHoverIx: integer);
  {** Mark empty trend slots that provably sit between two real readings as
      sensor gaps (dkGap). Interior emptiness always qualifies; a leading run
      (the oldest slots) qualifies when AHasOlder reports a reading beyond the
      window's left edge, with AOlderPos/AOlderVal anchoring the interpolation
      (fractional slot position ≤ 0 and value in mmol/L). Trailing emptiness
      (an outage marching the trace left) is never a gap — the stale UI owns
      that story. AAnchor is the placement pass's slot anchor, used to stamp
      each gap's nominal slot time into its slot for the popup menu.
      Honors the ux.dot_gaps setting. Runs after every placement pass. }
  procedure MarkTrendGaps(AHasOlder: boolean; AOlderPos, AOlderVal: double;
    AAnchor: TDateTime);
    {** Ring color/width marking the freshest reading's dot, per dot-coloring
        mode. Shared by the trend surface's paint and the settings-dialog
        preview so the two cannot drift apart. }
  procedure FreshDotRing(AMode: TDotColorMode; ADotColor, ABackground: TColor;
    ADiameter: integer; out ARingColor: TColor; out ARingWidth: integer);
    {** Paint the sample strip under the settings dialog's dot-coloring options:
        miniature Trndi windows with one dot per range band, run through the
        same color pipeline as the live dots. Hooked up as uconf's OnDotPreview. }
  procedure RenderDotModePreview(ACanvas: TCanvas; const ARect: TRect;
    AModeIndex: integer; const ATheme: TTrndiTheme);
    {** Paint the settings dialog's Display-tab miniature: one full mock
        main window (dots, reading, arrow, delta, ago, TIR) drawn through
        the same color pipeline as the live UI. Hooked up as uconf's
        OnDisplayPreview. }
  procedure RenderDisplayPreview(ACanvas: TCanvas; const ARect: TRect;
    AModeIndex: integer; const ATheme: TTrndiTheme;
    const AData: TDisplayPreviewData; out AZones: TDisplayPreviewZones);
  procedure placeForm;

    {** Kick off an asynchronous fetch. The actual network call runs on a
        background @link(TGlucoseFetchThread) and the result is applied via
        @link(ApplyFetchedReadings) on the main thread. If a fetch is
        already in flight the request is dropped (returns @false). }
  function RequestAsyncFetch(Boot: boolean; Force: boolean): boolean;
    {** Kick off an asynchronous history-graph fetch on a
        @link(THistoryFetchThread). Disables the history menu items while
        the worker is in flight; re-enables them from ApplyResult. Returns
        @false if a request was already pending or the API isn't ready. }
  function RequestHistoryFetch(Minutes, MaxReadings: integer;
    Mode: THistoryFetchMode): boolean;
    {** The readings the history views work on: the day-long cache merged
        with the live poll's @code(bgs), newest first, duplicates dropped.
        Just @code(bgs) until the cache has loaded. }
  function HeldReadings: BGResults;
    {** Refill the day-long cache in the background when it is empty or
        older than HISTORY_CACHE_MINUTES. A no-op while another API call
        runs; the next poll tries again. }
  procedure RefreshHistoryCache;
    {** How many readings a day-long fetch asks for: enough to cover the day
        at the backend's own cadence. }
  function DayFetchMaxReadings: integer;
    {** RefreshHistoryCache from the message loop, queued by the workers'
        completion handlers, which run inside a Synchronize where the
        worker still counts as in flight. }
  procedure DeferredHistoryCacheRefresh({%H-}Data: PtrInt);
    {** Take a history fetch's result as the new cache. An empty result
        keeps the old cache and retries sooner. }
  procedure StoreHistoryCache(const Readings: BGResults);
    {** Apply a set of readings returned by the worker thread. Performs all
        of the post-fetch UI work (cache copy, overrides, warning panel,
        alert engine, dots). Runs only on the main thread. Returns @true
        when fresh data was placed in @code(bgs). }
  function ApplyFetchedReadings(const Readings: BGResults;
    const ErrorMsg: string; Boot: boolean): boolean;
    // Common implementation
  {** Process the current reading and update any internal state derived from it
      (e.g., predicted values, cached metadata). This is a small helper used
      by the main update loop to keep logic modular.
   }
  procedure ProcessCurrentReading;
  {** Test whether the newest reading in @code(bgs) is within the freshness
      threshold. Pure — the display state that goes with the answer lives in
      @link(ApplyFreshDisplayState) / @link(ApplyStaleDisplayState) and must
      be applied by the caller. Returns @false when @code(bgs) is empty. }
  function IsDataFresh: boolean;
  {** Put the display into its "data is current" state: stop the missed-reading
      ticker. Label colors are left to @link(UpdateUIColors), which runs later
      in the pipeline once the new background color has been chosen. }
  procedure ApplyFreshDisplayState;
  {** Put the display into its "data is not current" state: dark slate
      background, dashed badge, no trend arrow. When a reading exists it stays
      on screen as a dimmed hero value (the age and context move to the stale
      card) and the missed-reading ticker runs; with no reading at all the value
      falls back to a dash and the ticker stays off. Invalidates the cached UI
      state so label colors are recomputed on recovery. }
  procedure ApplyStaleDisplayState;
  {** Configure the timer for the next update based on the last reading time.
      This helps reduce unnecessary polling by setting intelligent intervals
      based on recency and backend requirements.
   }
  procedure SetNextUpdateTimer(const LastReadingTime: TDateTime);
  {** The tMain cadence policy: milliseconds until the next fetch attempt,
      given the age of the newest reading. Shared by SetNextUpdateTimer (fresh
      path) and tMainTimer (which must re-apply it while data is stale). }
  function NextFetchIntervalMs(const LastReadingTime: TDateTime): int64;
  function FinalizeReadingUpdate(const Boot: boolean): boolean;
  function IsSensorFaultSuspected(const Readings: array of BGReading): boolean;
  {** Apply visual changes following the latest readings, such as redraws and
      color/label updates depending on thresholds and state.
   }
  procedure UpdateUIBasedOnGlucose;
  {** Final housekeeping after the UI update pipeline completes. Ensures that
      timers, overlays and other stateful UI pieces are synchronized after
      a new reading or manual refresh.
   }
  procedure FinalizeUIUpdate;
  procedure HandleHighGlucose(const {%H-}reading: BGReading; const fired: TAlertKindSet);
  procedure HandleLowGlucose(const {%H-}reading: BGReading; const fired: TAlertKindSet);
  procedure HandleNormalGlucose(const reading: BGReading; const fired: TAlertKindSet);
  {** Alert side-effects (toast, media, Chroma) for a fired high/low level
      rule. Split out of the Handle* color handlers so the engine's verdict is
      honored no matter which band the router picked, should the engine's
      thresholds and the router's ever disagree. }
  procedure RaiseHighLevelAlert;
  procedure RaiseLowLevelAlert;
  procedure ApplyChromaAlertAction(const ActionSettingKey: string;
    const DefaultAction: string; const AColor: TRGBColor);
  {** Broadcast levelCallback(level, previous) to extensions after a reading
      update. No-op in No Ext builds. }
  procedure NotifyExtensionsLevel(const Fresh: boolean);
  {** Broadcast alertCallback(kind, mgdl, mmol) to extensions, once per kind
      in @code(Kinds), beside the web publish of the same alerts. }
  procedure NotifyExtensionsAlert(const Kinds: TAlertKindSet; const Reading: BGReading);
  {** Broadcast snoozeCallback(active, untilMs) to extensions when the
      alert-snooze state changes. }
  procedure NotifyExtensionsSnooze;
  {** Broadcast connectionCallback(status, detail) to extensions when the
      backend connection status changes. @code(StatusText) is the badge text
      (one of the RS_CONN_* strings), mapped to a stable id. }
  procedure NotifyExtensionsConnection(const StatusText: string);
  {** Broadcast deviceCallback(kind, value) to extensions when a pump or
      sensor notice (reservoir, sensor expiry, pump battery) is raised. }
  procedure NotifyExtensionsDevice(const Kind: string; const Value: double);
  procedure UpdateOffRangePanel(const Value: double);
  procedure DisplayLowRange;
  procedure DisplayHighRange;
  {** Called when the update flow is completed to set final badges, floating
      window and other OS integrations. Ensures internal caches are updated
      so that redundant repaints are avoided until next change.
   }
  procedure FinalizeUpdate;
  procedure UpdateFloatingWindow;
  procedure UpdateUIColors;
  {** Colour for the change label: the muted sub-text tone, or the high/low
      colour (lifted for contrast) when the reading is moving fast enough
      for the trend arrow to call it a single/double up or down. }
  function DiffLabelColor: TColor;
  {** Apply configuration changes that can take effect immediately without restart.
      This includes fonts, colors, display options, predictions, and UI preferences.
      Called after saving settings to provide instant feedback to the user.
   }
  procedure ApplySettingsInstantly;
  {** Compute an appropriate foreground (text) color for the provided background.
      Uses lightness heuristics to choose whether to darken or lighten the
      base color and returns a safe contrasting foreground color.
      @param(BgColor The background color to calculate contrast for.)
      @returns(TColor suitable for text over the given background.)
   }
  function GetTextColorForBackground(const BgColor: TColor;
    const DarkenFactor: double = 0.5; const LightenFactor: double = 0.3): TColor;
  {** Adjust a base color so that it remains visible/readable against a
      specified background color by darkening or lightening accordingly.
      @param(PreferLighter Try to prefer a lighter color if set True.)
      @returns(Adjusted foreground color.)
   }
  function GetAdjustedColorForBackground(const BaseColor: TColor;
    const BgColor: TColor; const DarkenFactor: double = 0.6;
    const LightenFactor: double = 0.4; const PreferLighter: boolean = false): TColor;
  {** Blend a foreground color with a background color using alpha ratio.
      Used for rendering semi-transparent text overlays.
      @param(ForeColor The original foreground/text color.)
      @param(BgColor The background color to blend with.)
      @param(AlphaRatio The blending ratio (0..1) where 0 is fully original, 1 is fully background.)
      @returns(Blended TColor result.)
   }
  function BlendFontColorWithBackground(const ForeColor: TColor;
    const BgColor: TColor; const AlphaRatio: double): TColor;
  {** Render a single warning label (lArrow, lVal, lDiff, or lAgo) onto the warning panel.
      Handles font assignment, color blending, text width calculation, and alignment-based positioning.
      @param(LabelControl The label control to render.)
      @param(P The parent panel whose canvas will be drawn to.)
      @param(BgColor The background color used for color blending.)
      @param(AlphaRatio The blending ratio for transparency.)
   }
  procedure RenderWarningLabel(const LabelControl: TLabel; const P: TPanel;
    const BgColor: TColor; const AlphaRatio: double);

  {** Update the rotating trend arrow overlay from the latest reading.
      When RotatingArrow is enabled the glyph in lArrow is hidden and a vector
      arrow is drawn at an angle derived from the actual rate of change; when it
      is disabled the overlay is hidden and the glyph shown as before.
      @param(reading The latest reading, used for its trend as a fallback.)
      @param(havePrev True if a previous reading is available for a delta.)
      @param(gapMin Minutes between the two most recent readings.) }
  procedure UpdateTrendArrow(const reading: BGReading; havePrev: boolean;
    gapMin: integer);

    // Web server methods
    {** Initialize and start the integrated web server which provides basic
      HTTP endpoints for reading data and predictions.
     }
  procedure StartWebServer;
    {** Stop and tear down the integrated web server.
     }
  procedure StopWebServer;
    {** Return the current readings formatted as BGResults for use by the web API.
      @returns(Array of BGReading representing the current reading(s).)
     }
  function GetCurrentReadingForWeb: BGResults;
    {** Return the forecast last handed to WebPublishPredictions, for the web
      API's /predict. Called on a web server thread.
      @returns(A copy of the cached forecast; empty while predictions are off
      or none has been computed.)
     }
  function GetPredictionsForWeb: BGResults;
    {** Indicates whether the web server is active and serving connections.
      @returns(True when a server is running.)
     }
  function WebServerActive: boolean;
  procedure tWebServerStartTimer(Sender: TObject);
    {** Push the newest reading to the web API's /events subscribers.
      A no-op while no server runs; the server drops an unchanged payload.
     }
  procedure WebPublishReading(const Reading: BGReading);
    {** Push the freshness/connection state to /events subscribers.
     }
  procedure WebPublishStatus;
    {** Push a fired alert to /events subscribers (nothing for an empty set).
     }
  procedure WebPublishAlert(const Kinds: TAlertKindSet; const Reading: BGReading);
    {** Push the alert-snooze state to /events subscribers.
     }
  procedure WebPublishSnooze;
    {** Push the forecast to /events subscribers and keep it for /predict;
      nil clears it.
     }
  procedure WebPublishPredictions(const Preds: BGResults);
    {** Serve a web dashboard command (settings.get, settings.set, snooze).
      The web server calls this on the main thread; see TWebCommandFunc.
      Wire values are mg/dL integers, like the readings.
      @returns(False with AError set when the command is refused.)
     }
  function WebCommand(const ACommand: string; const AParams: TJSONObject;
    AReply: TJSONObject; out AError: string): boolean;
    {** Describe the unit, limits, prediction and snooze state for the web
      dashboard (the reply of settings.get and settings.set).
     }
  procedure WebSettingsToJSON(AReply: TJSONObject);
    {** The alert-snooze state as the dashboard reads it. }
  function WebSnoozeJSON: TJSONObject;
    {** Describe a summary report for GET /report: every figure the summary
      dialog shows, in the display unit, with the band counts and the
      sparkline buckets. An invalid report comes out as @code(valid) false
      and little else.
     }
  procedure WebReportToJSON(const st: TTrndiReportStats; AReply: TJSONObject);
    {** Render the history graph for GET /history.png into a hidden
      TfHistoryGraph (FWebGraph) at the requested size and window, and hand
      the PNG back base64-encoded in @code(png_base64). The user's own graph
      window is left alone.
      @returns(False with AError set when the parameters are out of range
        or no backend is connected.)
     }
  function WebHistoryPNG(const AParams: TJSONObject; AReply: TJSONObject;
    out AError: string): boolean;

  {** Recalculate left of the TIR badge when next progress bar is visible }
  procedure nextProgressChange;
  {** Size the TIR badge to its content in the "ago" badge's font and park
      it in the top-right corner, clear of the progress bar. }
  procedure LayoutTirBadge;
  {** Fit the top band's font to the window (the "ago" badge's Font, which
      the TIR badge and the fullscreen clock mirror), then size and park the
      "ago" badge top-left, clear of the progress bar. Re-lays the TIR badge
      so it picks up the refitted font. }
  procedure LayoutAgoBadge;
  {** Place the delta label (lDiff) as a pill right under the reading's
      baseline instead of along the bottom edge, leaving room for the
      direction chevron PaintDeltaPill draws beside the text. Called from
      ResizeUIElements after lVal has been fitted. }
  procedure LayoutDeltaPill;
  {** Paint the delta pill -- a capsule tinted with the reading's ink -- with
      its direction chevron and the delta text, over lDiff. Runs first in
      TrendSurfacePaint, so it lies in front of the reading and under the
      dots; a no-op with the delta hidden, empty, or in high-contrast mode. }
  procedure PaintDeltaPill(ACanvas: TCanvas);
  {** Whether the delta carries a direction chevron: only while a rate is
      known, the data is current and the rate is a rise or a fall (a flat
      rate keeps its sign in the text). Shared by layout and paint so the
      text shift and the glyph agree. }
  function DeltaChevronShown: boolean;
  {** Put a value and caption on the "ago" badge ("3 min", or "14:35" over
      "last reading") and re-layout, since its width just changed. }
  procedure SetAgoText(const AValue, ACaption: string);
  {** Compute the progress bar's current state: the primary fill's
      fraction (one refresh cycle), the striped overtime overlay's fraction
      (the retry window after it), whether the both-full pulse is active, and
      whether the reading-arrival drain animation is running. }
  procedure ComputeProgressState(out AFrac1, AFrac2: double;
    out APulsing, ADraining: boolean);
  {** Colour of the primary fill at the given fill fraction. }
  function ProgressFillColor(const AFrac: double; const APulsing: boolean): TColor;
  {** Colour of the overtime part — the retry window's red, breathing once
      both fills are full, steady before that. }
  function ProgressOvertimeColor(const APulsing: boolean): TColor;
  {** Position within the overdue breath, 0..1 (bright → dark), shared by
      the fill colour and the head glow. }
  function ProgressPulsePhase: double;
  {** True when the bar would paint differently from its last painted frame —
      lets tProgressTimer skip repaints that would reproduce the same pixels. }
  function ProgressFrameChanged: boolean;
  {** Start the short drain animation from the last painted fill level down to
      the level of the reading that just arrived. }
  procedure StartProgressDrain;
  {** Ease the window background from the colour on screen to ATarget over
      BG_FADE_MS, re-deriving the dependent colours each frame; the first
      colour of the session and a hidden window take it in one step. }
  procedure FadeBackgroundTo(ATarget: TColor);
  {** Mirror the bar's state onto the floating window's slim progress strip. }
  procedure UpdateFloatProgress;
  {** Refresh labels and menu captions that display API-derived thresholds
      and other backend metadata (e.g., cgmHi/cgmLo values).
   }
  procedure UpdateApiInformation;
  {** Recompute layout and sizes of UI elements when the form size or scale
      changes. This includes updating of panels, labels and dot metrics.
   }
  procedure ResizeUIElements;
  {** Lay out the Setup screen shown when no backend could be created at boot:
      hide the reading-only chrome the LFM leaves visible and refit the
      "Setup" label and Settings button to the current window size.
   }
  procedure LayoutSetupScreen;
  {** Recompute every dot's on-screen box from the slot model and the current
      window size — column grid, diameter, value-Y, the DOT_ADJUST offset and
      the keep-in-view correction — into FTrendLayout/FPredictLayout, then
      repaint the trend surface. The whole layout pipeline in one pass; only
      adjusts visuals and doesn't fetch data from backends.
   }
  procedure UpdateTrendDots;
  {** Start the reading-arrival slide: ease every history slot from where the
      reading it now holds was drawn before the placement (APrev/APrevVisible,
      the layout UpdateTrendDots just replaced) to its new box in FTrendLayout.
      AShiftBy is the number of slots the anchor advanced. Readings without a
      previous box enter from AShiftBy columns to the right.
   }
  procedure StartTrendSlide(const APrev: array of TRect;
    const APrevVisible: array of boolean; AShiftBy: integer);
  {** Write the slide's current in-between boxes into FTrendLayout and stop
      the tick once the row has come to rest. }
  procedure ApplyTrendSlideFrame;
  {** Scale a TLabel font size to fit within its bounds using a binary search.
      This utility is used across many UI labels to ensure readable and
      consistent visual sizes across different screen resolutions.
   }
  procedure ScaleLbl(ALabel: TLabel; customAl: TAlignment = taCenter;
    customTl: TTextLayout = tlCenter; allowCustom: boolean = true; padding: integer = 0);
  {** Swap the main window to the extension-shutdown screen: hide all reading
      UI, paint a neutral splash-style backdrop and show a centered wait
      message. Called from FormClose once the quit is confirmed.
   }
  procedure ShowShutdownScreen;

    // Performance optimization methods
  {** Compute a simple hash of an array of readings used for change detection
      to avoid unnecessary UI updates when data didn't change.
   }
  function CalculateReadingsHash(const Readings: array of BGReading): cardinal;
  {** Determine whether the UI needs to refresh by comparing cached state
      to new candidate state (colors, captions, TIR). This reduces flicker
      and expensive redraws.
   }
  function ShouldUpdateUI(const NewColor: TColor; const NewCaption: string;
    const NewTIR: string; const NewTIRHint: string): boolean;
  {** Store the current UI state values for later comparisons in ShouldUpdateUI.
   }
  procedure CacheUIState(const UIColor: TColor; const UICaption: string;
    const UITir: string; const UITirHint: string);

  procedure HandleLatestReadingFreshness(const LatestReading: BGReading;
    CurrentTime: TDateTime);
  procedure ProcessTimeIntervals(const SortedReadings: array of BGReading;
    CurrentTime: TDateTime);
  {** Write a BGReading into its trend slot (kind, value, text, time, color).
      @param(SlotIndex Index of the visual slot to update (0=rightmost/most recent)).
      @param(Reading The BGReading to display.)
      @returns(True when the slot was successfully updated.)
   }
  function UpdateLabelForReading(SlotIndex: integer;
    const Reading: BGReading): boolean;
  {** Choose a color to display for a reading based on threshold configuration.
      This uses the current API's `cgmLo/cgmHi` and `cgmRangeLo/cgmRangeHi` to
      map a reading value to a foreground color suitable for text/labels.
   }
  function DetermineColorForReading(const Reading: BGReading): TColor;
  {** Toggle full-screen mode; handles saving/restoring window placement and
      adjusts window border/style for the requested state. Platform-specific
      behaviors (macOS) are delegated to ToggleFullscreenMac.
   }
  procedure DoFullScreen;
  {** Fetch and display short-term predictions (e.g., 5/10/15 minute values)
      in the forecast strip. Predictions are optional and controlled by user
      settings; when unavailable, the strip is hidden.
   }
  procedure UpdatePredictionLabel;
  procedure RenderPredictionCache(const bgr: BGResults);
  {** Pick, for the 5/10/15-minute horizons and the short-mode horizon, the
      index of the prediction nearest to it, measured from `anchor`. Entries
      closer than `minMinutes` to the anchor are ignored; a horizon whose best
      match an earlier horizon already took comes back as -1. }
  procedure MatchPredictionHorizons(const bgr: BGResults; anchor: TDateTime;
    minMinutes: integer; out c5, c10, c15, cTarget: integer);
  {** Fill the forecast strip from a prediction set: three cells (or one in
      short mode) with countdown headers measured from `anchor`, or the
      stable/unavailable message. Both the fetch and the clock tick go
      through here, so the text is built in exactly one place. }
  procedure RenderPredictionText(const bgr: BGResults; anchor: TDateTime;
    minMinutes: integer);
  {** Size and place the forecast strip in the lower-right corner for the
      current window size and prediction mode. }
  procedure LayoutPredictionStrip;
  {** Total horizontal trend slots. Equals ACTIVE_DOTS, plus
      PREDICTION_DOT_COUNT when the prediction-dot view is active, so the
      history dots compress to leave room for future dots on the right. }
  function TrendColumnCount: integer;
  {** Slot-skip factor keeping the trend legible in a narrow window: 1 renders
      every slot, 2 every other one, and so on. Derived from the current
      ClientWidth — see TrendDotStride. }
  function DotStride: integer;
  {** True when the trend slot at `ix` (1-based; ACTIVE_DOTS is the newest) is
      rendered at the current window width. Hidden slots keep their reading, so
      the visible time window is unchanged — only its resolution drops. }
  function DotSlotVisible(ix: integer): boolean;
  {** True when predictions should render as hollow dots on the main trend
      (predictions enabled AND the dot view selected) rather than as text. }
  function PredictionDotsActive: boolean;
  {** Take the forecast marks off the trend by clearing the prediction slots
      (used when data goes stale or predictions are disabled). }
  procedure HidePredictionDots;
  {** Populate the prediction slots from the 5/10/15-minute matches in a
      prediction result set and relayout the trend. }
  procedure RenderPredictionDots(const bgr: BGResults;
    Closest5, Closest10, Closest15: integer);
  {$ifdef DARWIN}
  procedure ToggleFullscreenMac;
  {$endif}

  {$ifdef TrndiExt}
  {** Load and initialize optional extensions engine and JS functions.
      This is only compiled when `TrndiExt` is enabled and will create the
      extension engine instance and register callbacks used by UI and APIs.
   }
  procedure LoadExtensions;
  {** Re-evaluate every enabled .js extension at runtime. Unloads the existing
      per-extension contexts (leaving the QuickJS runtime alive), then calls
      `LoadExtensions` to repopulate from disk. Used by the Settings →
      Extensions "Reload" button. }
  procedure ReloadExtensions({%H-}Sender: TObject);
  {$endif}

    // FormCreate refactored methods
  {$ifdef DARWIN}
  procedure InitializePlatformMenus;
  {$endif}
  {$ifdef X_LINUXBSD}
  procedure InitializePlatformMenus;
  procedure InitializeLinuxPlatform;
  {$endif}
  procedure InitializeUIComponents;
  procedure InitializeSplashScreen;
  procedure LoadUserProfile;
  {** (Re)create the multi-user title-bar badge — the native one on Windows
      and macOS, the drawn bar's identity chip on Wayland — from the current
      nickname and user colour, and put the name in the caption text where
      none of those exists.
      No-op outside multi-user mode. }
  procedure RefreshUserBadge;
  {** True while the active user's name rides in a title-bar badge instead of
      the "[name] Trndi" caption prefix. }
  function UserBadgeActive: boolean;
  {** Set the window caption with or without the multi-user name prefix.
      Idempotent: always rebuilt from the badge-free caption. }
  procedure ApplyUserCaption(const withNick: boolean);
  {** Click handler for the title-bar badge — opens Settings. }
  procedure UserBadgeClicked;
  {** Mirror the current reading into the menu-bar status item (macOS), or
      remove it when the @code(menubar.reading) setting is off. Shows '--' in
      the stale colours during an outage, like the dock badge. }
  procedure UpdateStatusItem;
  {** The @code(menubar.reading) setting, defaulting to
      @link(TTrndiNativeBase.StatusItemDefault) while the user has not chosen. }
  function StatusItemEnabled: boolean;
  {** Status item menu: bring the main window to the front. }
  procedure StatusItemShowClicked;
  {** Status item menu: turn the setting off, remove the item and tell the
      user where to turn it back on. }
  procedure StatusItemHideClicked;
  {** Status item menu: close the main window (same path as Exit). }
  procedure StatusItemQuitClicked;
  procedure CheckAndAcceptLicense;
  function InitializeAPI: boolean;
  {** Seed the level-based alert rules (high, low, urgent low) from the active
      API's thresholds. Must run only after `connect` and any wizard/override
      adjustments have settled — the thresholds are placeholders before that.
      Idempotent: rule state (snooze, last fired, violation start) is untouched,
      so it can be re-applied whenever the limits change. }
  procedure SeedLevelAlertRules;
  {** Check GitHub releases for newer versions of Trndi and optionally notify
      the user. When `ShowUpToDateMessage` is True, a message will be shown
      when the application is already current.
   }
  procedure CheckForUpdates(ShowUpToDateMessage: boolean = false);
  procedure actOnMediaController(act: TMediaControllerAct; arg: string = '');
private
    // Application-drawn title bar for platforms whose native decorations
    // cannot be tinted or removed (Wayland). See inc/umain_titlebar.inc.
  FTitleBar: TSlickeTitleBar;
  FWindowGrips: TSlickeWindowGrips; // Edge grips keeping the frameless window resizable
    // Caption as designed, without the multi-user "[name] " prefix: the prefix
    // comes and goes with the badge, so it is always rebuilt from this.
  FBaseCaption: string;
    {** True while the application-drawn title bar is in use. }
  function OwnTitleBarActive: boolean;
    {** Height the drawn bar occupies at the top of the client area (0 when
        absent/hidden); top-anchored layout adds this to its Top coordinates. }
  function TitleBarOffset: integer;
    {** Handle provider for the native title-color sink registry. }
  function TitleBarWindowHandle: PtrUInt;
    {** Sink receiving the colors native.SetTitleColor was called with. }
  procedure TitleBarColorSink(bg, txt: TColor);
    {** Bar's maximize button / double-click: enter Trndi's fullscreen (the
        bar hides there; Esc or F leaves) instead of a plain maximize. }
  procedure TitleBarMaximizeRequest({%H-}Sender: TObject);
    {** Drawn bar's identity chip was clicked — same target as the Windows
        badge: Settings. }
  procedure TitleBarBadgeClick({%H-}Sender: TObject);
    {** Create/tear down the bar per platform capability and settings. }
  procedure ApplyOwnTitleBar;
    {** Give a modal helper form (Settings, wizard) the drawn title bar on
        platforms that need one. No-op elsewhere/when already dressed. }
  procedure DressModalForm(AForm: TCustomForm);
    {** Sync bar/grip visibility with the window state (fullscreen etc.). }
  procedure UpdateOwnTitleBarState;
protected
  procedure CreateWnd; override;
public
  firstboot: boolean;
    {** Keep the main and floating windows out of screen sharing and
        screenshots when main.hide_from_capture is on (or let them be
        captured again). No-op where the platform cannot do it. }
  procedure ApplyCaptureExclusion;
    {** Generic application exception handler used for reporting unhandled
      exceptions during runtime to a unified error dialog.
     }
  procedure AppExceptionHandler(Sender: TObject; E: Exception);
  procedure onGH({%H-}Sender: TObject);
    {** Return the most recent reading (the newest element in `bgs`).
      Caller should ensure `bgs` is not empty (use `tryLastReading` first).
     }
  function lastReading: BGReading;

  {** Return the most recent reading with data in it (the newest element in `bgs` that's not empty).
      Caller should ensure `bgs` is not empty (use `tryLastReading` first).
     }
  function lastDataReading: BGReading;

    {** Safely get the most recent reading as an out parameter.
      @returns(True when a reading was present, False when `bgs` is empty.)
     }
  function tryLastReading(out bg: BGReading): boolean;
end;


{$ifdef DARWIN}
function CFStringCreateWithUTF8String(const utf8Str: pansichar): CFStringRef; external name '_CFStringCreateWithUTF8String';
{$endif}

var
customTitlebar: boolean = true;
// User's colour-bar preference (users.colorbox + non-black user.color). The
// borderless float window shows its bar from this, since the main form's
// pnMultiUser is hidden when the title bar carries the user's colour.
userColorBar: boolean = false;
clockInterval: integer = CLOCK_INTERVAL_MS;
clockDisplay: integer = 5000;
fSplash: TfSplash;
native: TrndiNative;
// Stays false everywhere but Linux/BSD: only umain_init's Linux path runs
// DetectWSL, and the base stub reports not-WSL anyway.
isWSL : boolean = false;
applocale: string;
dotscale: single = 1;

tir_icon: boolean = true;
perfectTriggered: boolean = false; // A perfect reading is active
UseRangeColor: boolean = true;
PaintRange: boolean = true;
PaintRangeCGMRange: boolean = false; // Show cgmRangeLo/cgmRangeHi inner threshold lines
PaintRangeLines: boolean = false;
PredictGlucoseReading: boolean = false;
PredictShortMode: boolean = false;
// 'small' or 'big' to control single-arrow prediction size
PredictShortSize: integer = 1; // 1=small, 2=medium, 3=big
PredictShortFullArrows: boolean = false; // Use full UTF arrow set in short mode
PredictShortShowValue: boolean = false; // Show predicted value with clock icon in short mode
PredictShortMinutes: integer = 10; // Prediction horizon (5, 10, or 15 minutes)
PredictDotMode: boolean = false; // Render predictions as hollow dots on the trend instead of the forecast strip
ShowBolusOverlay: boolean = false; // Draw insulin deliveries on the history graph
ShowAutoBolusOverlay: boolean = false; // Include the pump's own micro-deliveries in that overlay
ShowCarbOverlay: boolean = false; // Draw carbohydrate entries on the history graph
DotColorMode: TDotColorMode = DOT_COLOR_MODE_DEFAULT; // ux.dot_color_mode — cached here because DotPaint runs per dot, per paint
TrendLineEnabled: boolean = false; // ux.dot_line — cached like DotColorMode: the trend surface reads it on every paint
TrendLineWidthStep: integer = 2; // ux.dot_line_width — 1 thin / 2 normal / 3 thick; cached with TrendLineEnabled
TrendLineDots: integer = 0; // ux.dot_line_dots — 0 normal / 1 small / 2 hidden dots while the line is on; cached with TrendLineEnabled
TrendDotFade: boolean = true; // ux.dot_fade — older dots fade toward the backdrop; cached with TrendLineEnabled
RotatingArrow: boolean = false; // Rotate the trend arrow continuously by the actual rate of change instead of the 8-direction glyph
// Cache for dynamic prediction time updates
PredictionCache: BGResults; // Cached prediction readings
PredictionLastReadingTime: TDateTime; // Time of the reading used for predictions
PredictionConfidence: double = 0; // Confidence (0..1) of the cached predictions
  // Show threshold lines (if false, only filled areas are drawn)
semiTouchMode: boolean = false; // Disables some touch elements while on touch
{$ifdef darwin}
MacAppDelegate: TMyAppDelegate;
upMenu: TMenuItem;
DOT_OFFSET_RANGE: integer = 0; // Fine-tune vertical alignment of threshold lines with dots
{$endif}
{$ifdef windows}
DOT_OFFSET_RANGE: integer = 3; // Fine-tune vertical alignment of threshold lines with dots
{$endif}
{$ifdef X_LINUXBSD}
upMenu: TMenuItem;
DOT_OFFSET_RANGE: integer = -15; // Fine-tune vertical alignment of threshold lines with dots
{$endif}
{$ifdef HAIKU}
DOT_OFFSET_RANGE: integer = -15; // Fine-tune vertical alignment of threshold lines with dots
{$endif}
DOT_LINES: boolean = false;  // Guidelines what value is where
DELTA_MAX: integer = 2;
DIFF_ALIGN: TAlignment = taCenter;
{$ifdef DEBUG}
debug_load_text: boolean = false;
{$endif}



var
last_popup: TDateTime = 0;
placed: boolean = false; // If the window has been placed at setup
WarnShowDetails: boolean = true; // controls whether fixWarningPanel adds reading/age info
FWarnMessage: string = '';        // raw warning text; rebuilt by fixWarningPanel on resize

username: string = '';
lastup: tdatetime;
  // Colors (b)lood(g)lucose (c)olor XX — assigned from TrndiThemeClassic in the
  // initialization section below, so new profiles and uconf's color reset agree.
  // Users with stored 'ux.bg_color_*' settings keep their own values.
  // In range
bg_color_ok: TColor;
bg_color_ok_txt: TColor;
  // Hi
bg_color_hi: TColor;
bg_color_hi_txt: TColor;
  // Low
bg_color_lo: TColor;
bg_color_lo_txt: TColor;

  // Personal hi (approaching upper limit)
bg_rel_color_hi: TColor;
bg_rel_color_hi_txt: TColor;
  // Personal low (approaching lower limit)
bg_rel_color_lo: TColor;
bg_rel_color_lo_txt: TColor;
  // When the TIR is bad
bad_tir: integer = 5;
  // WHen the TIR is good
good_tir: integer = 75;

tir_bg: TColor = -1;
tir_custom_bg: TColor = -1;

fBG: TfBG;
api: TrndiAPI;
un: BGUnit = BGUnit.mmol;
bgs: BGResults;
{$ifdef TrndiExt}
jsFuncs: TJSfuncs;
{$endif}
badge_width: double = 0.8;
badge_font: integer = 8;

  // Touch screen
StartTouch: TDateTime;
IsTouched: boolean;
LongPressFired: boolean; // the press opened a menu; its release is no click
HasTouch: boolean;
TouchMenuMouseDownFired: boolean; // prevents OnClick double-fire after OnMouseDown
HasMultiTouch: boolean;

privacyMode: boolean = false;

  // Handle dragging on window
DraggingWin: boolean;
DragStarted: boolean; // set once the pointer left the drag slop radius
PX, PY: integer; // where the press landed, in the pressed control's coordinates

{$ifdef X_LINUXBSD}
IsRaspberry: boolean;
{$endif}

implementation

{$R *.lfm}

// tfuncs.inc must precede the const block: it contains a uses clause (valid
// only at the very start of the implementation section when TrndiExt is on).
{$I ../../inc/tfuncs.inc}

const
MIN_REFRESH_INTERVAL_MS = 120000; // 2 minutes
REFRESH_RESYNC_BUFFER_MS = 15000; // Additional buffer to allow backend sync
// Tight retry cadence used while a reading is overdue and the backend says an
// unchanged poll is cheap (api.supportsRapidPolling) — a late upload then
// lands within seconds instead of waiting out MIN_REFRESH_INTERVAL_MS.
RAPID_POLL_INTERVAL_MS = 20000; // 20 seconds
// Once the newest reading is this old the outage is a gap, not a late upload;
// rapid mode stands down and the normal retry clamp takes over.
RAPID_POLL_MAX_OVERDUE_MS = 1800000; // 30 minutes
// Repaint cadences for the left-side progress bar (tProgressTimer): the slow
// tick covers the normal fill, the pulse tick keeps the overdue breathing
// smooth, and the drain tick gives the short reading-arrival animation enough
// frames to read as motion rather than a flicker.
PROGRESS_TICK_MS = 1000;
PROGRESS_PULSE_MS = 125;
PROGRESS_DRAIN_TICK_MS = 40;
// Reading-arrival slide of the trend row (StartTrendSlide): its length and
// frame tick. Short enough to read as the row stepping on, not as a scroll.
TREND_SLIDE_MS = 380;
TREND_SLIDE_TICK_MS = 16;
// Clock and reading trading places (SetClockSwap): length of one move and its
// frame tick. Slow enough for the eye to follow which text went where.
CLOCK_SWAP_MS = 900;
CLOCK_SWAP_TICK_MS = 16;
// Background fade on a range change (FadeBackgroundTo): length and frame
// tick. Twice the roll and the slide: a whole window turning reads as a
// blink at their pace, and the colour is a mood, not an event. Still well
// under a second, so a low is red before the eye has come up to it.
BG_FADE_MS = 700;
BG_FADE_TICK_MS = 16;
DEFAULT_PREDICTION_FUTURE_LIMIT = 7;
// Prediction-dot × opacity: the mark fades as the engine's confidence drops
// (never below the base, so it stays findable) and steps down once per horizon
// slot so further-out forecasts read as less certain at a glance.
PREDICTION_ALPHA_MIN = 0.35; // × opacity at zero confidence
PREDICTION_HORIZON_FADE = 0.15; // opacity step per horizon slot further out
// Interior trend gaps draw a dotted ring blended this far toward the
// window's text tone — enough to say "a reading is missing here" without
// competing with the real dots around it. The per-bead hairline knockout
// keeps the dots readable over the digits, so the ring can stay quiet on the
// open window; at 0.2 it all but vanished there on the yellow high window,
// leaving it most visible where it covers the reading.
GAP_DOT_BLEND = 0.3;
// The optional connecting line wears the dots' own display colors, each dot
// owning the half-segment on either side of it; this is how much of the dot
// color survives the blend toward the window background. High enough that
// the ranges stay recognizable in the trace, low enough that the line reads
// as support for the dots rather than a second row of data.
TREND_LINE_BLEND = 0.65;
// Every history dot sits on a halo in the backdrop color, this fraction of the
// dot's diameter wide (never thinner than the floor), so a dot crossing the
// reading's digits or the arrow glyph keeps a clean edge instead of merging
// into them, and neighbouring dots stay separable where they touch.
DOT_HALO_FRACTION = 0.06;
DOT_HALO_MIN_PX = 1;
// Age fade (ux.dot_fade): history dots blend toward the backdrop and shrink
// the older they are, linearly by slot, so the newest reading dominates and
// the row reads as a direction at a glance. The oldest slot gives up this
// much of its distance to the backdrop and this much of its diameter. Tone
// alone was too quiet on the coloured windows (a green dot blended toward a
// yellow high window is just a paler green), so the size carries the age too.
DOT_AGE_FADE_MAX = 0.65;
DOT_AGE_SHRINK_MAX = 0.15;
// The delta pill: lDiff sits on a capsule tinted this far toward the reading's
// ink, padded around the text by these fractions of the text height, with a
// direction chevron of DELTA_CHEVRON_FRAC text heights beside it.
// The window backdrop is the state colour at the top edge (so a coloured
// title bar still matches) darkening toward the bottom by this much of the
// way to black -- enough depth to lift the number and pill off the surface
// (six percent was there but hardly seen), too little to read as a second
// colour. Sampling for the dot halos and the pill is quantised to this many
// steps so the shape cache sees a handful of backdrop tones rather than one
// per pixel row.
BACKDROP_GRADIENT_DARKEN = 0.10;
BACKDROP_GRADIENT_STEPS = 16;
DELTA_PILL_TINT = 0.10;
DELTA_PILL_PAD_X = 0.55;
DELTA_PILL_PAD_Y = 0.22;
DELTA_CHEVRON_FRAC = 0.42;
// Night dim keeps this much of the in-range color; the rest goes to black.
// Text, dots and every other on-window color derive from the background at
// paint time, so they mute along with it for free.
NIGHT_DIM_KEEP = 0.25;

// Standalone helpers referenced by multiple include files below.

// MacOSAll exports a classic-Mac `Point` record type that shadows
// Types.Point(x, y), turning `Point(a, b)` into a one-arg type cast and
// breaking the build on Darwin. MkPoint sidesteps the name clash. Declared
// here, before the includes, because both umain_dots and umain_paint need it.
function MkPoint(AX, AY: integer): TPoint; inline;
begin
  Result.X := AX;
  Result.Y := AY;
end;

function CaptionStartsWithDigit(const S: string): boolean;
begin
  Result := false;
  if Length(S) = 0 then
    Exit;
  Result := S[1] in ['0'..'9'];
end;

function CurrentHistoryGraphPalette: THistoryGraphPalette;
begin
  Result.Range := bg_color_ok;
  Result.RangeHigh := bg_rel_color_hi;
  Result.RangeLow := bg_rel_color_lo;
  Result.High := bg_color_hi;
  Result.Low := bg_color_lo;
  Result.Unknown := RGBToColor(180, 180, 180);
end;

// The unit-local ShowMessage wrappers (inc/umain_helpers.inc) route messages
// to the slicke.ux.alert dialogs. Declared ahead of the includes so that the
// calls in umain_ext.inc and umain_async.inc bind to them as well; without
// this they resolved to the LCL Dialogs.ShowMessage, showing a native message
// box with the platform's own title bar.
procedure ShowMessage(const str: string); forward;
procedure ShowMessage(const title, str: string); forward;

{$I ../../inc/umain_ext.inc}
{$I ../../inc/umain_async.inc}
{$I ../../inc/umain_helpers.inc}
{$I ../../inc/umain_titlebar.inc}
{$I ../../inc/umain_init.inc}
{$I ../../inc/umain_alerts.inc}
{$I ../../inc/umain_dots.inc}
{$I ../../inc/umain_glucose.inc}
{$I ../../inc/umain_menu.inc}
{$I ../../inc/umain_paint.inc}
{$I ../../inc/umain_report.inc}
{$I ../../inc/umain_settings.inc}
{$I ../../inc/umain_timers.inc}

procedure TfBG.FormDblClick({%H-}Sender: TObject);
begin
  if HasTouch then
    DoFullScreen;
end;

function TfBG.tryLastReading(out bg: BGReading): boolean;
begin
  Result := (bgs <> nil) and (length(bgs) > 0);
  if Result then
    bg := lastReading;
end;

function TfBG.lastReading: BGReading;
begin
  // If there are no readings available, return an empty initialized reading
  // Caller should normally use tryLastReading() first, but be defensive here.
  if (bgs = nil) or (Length(bgs) = 0) then
  begin
    TrndiDLog('lastReading: requested but no readings available');
    Result.Init(un,un,'missing data');
    Exit;
  end;

  // bgs is sorted newest-first, so the lowest index is the most recent reading
  Result := bgs[Low(bgs)];
end;

function TfBG.lastDataReading: BGReading;
var
  i: integer;
begin
  result := lastReading;
  for i := Low(bgs) to High(bgs) do
    if not bgs[i].empty then
    begin
      result := bgs[i];
      Exit;
    end;
end;

procedure TfBG.FormDestroy({%H-}Sender: TObject);
begin
  // Ensure shutdown flag is set
  FShuttingDown := true;

  {$ifdef DARWIN}
  Application.RemoveOnQueryEndSessionHandler(@MacQueryEndSession);
  {$endif}

  // Detach OS power-event hooks before we tear down `native` and before
  // the form's HWND/Cocoa peer goes away (Windows subclasses the WndProc,
  // so leaving it hooked across destruction would crash on the next message).
  if Assigned(native) then
    try
      native.UnregisterWakeCallback;
    except
    end;

  // Drop the title-color sink so no SetTitleColor call can reach a form
  // that is going away (the bar itself is owned and freed with the form).
  TrndiNative.UnregisterTitleColorSink(@TitleBarColorSink);

  ShutdownBackgroundThreads;

  // Stop web server first to prevent callbacks during shutdown
  StopWebServer;

  DoneCriticalSection(FReadingsLock);


  FreeAndNil(FAlertEngine);

  if assigned(chroma) then
    chroma.free;

  // These should already be freed in FormClose, but check just to be safe.
  // If ShutdownBackgroundThreads detached a still-running fetch worker,
  // leak api/native deliberately: the worker is still inside
  // api.getReadings on those objects, and freeing them here would crash on
  // its continuation. The process is exiting; the OS reclaims the memory.
  if FFetchThreadDetached then
    TrndiDLog('FormDestroy: skipping api/native free — detached fetch worker still using them')
  else
  begin
    if assigned(native) then
    begin
      native.Free;
      native := nil;
    end;
    if assigned(api) then
    begin
      api.Free;
      api := nil;
    end;
  end;

  // Note: TTrndiExtEngine.ReleaseInstance is already called in FormClose
  // The extension engine should already be shut down properly
end;

procedure TfBG.speakReading;
begin
  if not privacyMode then
    native.Speak(lVal.Caption)
  else
    case lastReading.level of
    trndi.types.BGHigh:
      native.speak(RS_SPEAK_HIGH);
    trndi.types.BGLOW:
      native.speak(RS_SPEAK_LOW);
    trndi.types.BGRange:
      native.speak(RS_SPEAK_GOOD);
    trndi.types.BGRangeHI:
      native.speak(RS_SPEAK_GHIGH);
    trndi.types.BGRangeLO:
      native.speak(RS_SPEAK_GLOW);
    end;
end;

procedure TfBG.FormKeyPress({%H-}Sender: TObject; var Key: char);
begin
  case key of
  #27:
  begin
    // Esc only ever leaves fullscreen. It used to toggle, which expanded a
    // normal window to fullscreen - the opposite of what Esc means.
    if IsFullscreenNow then
      lDiffDblClick(self);
    key := #0; // Disable future escapes
  end;
  'f', 'F':
    lDiffDblClick(self);
  's', 'S':
    speakReading;
  'R', 'r':
    if slicke.UX.alert.SlickeDialog(sdsAuto, RS_REFRESH_PROMPT, RS_FORCE_REFRESH,
      [[mbYes, mbNo], [mbNo, mbYes]]) = mrYes then
      miForce.Click;
  'I', 'i':
    miSettings.Click;
  'U', 'u':
    CheckForUpdates(true);
  end;
end;
procedure TfBG.FormMouseLeave(Sender: TObject);
begin

end;

{$ifdef LCLQt6}
function TryQtStartSystemMove(AHandle: THandle): boolean; forward;
{$endif}

function TfBG.PastDragSlop(X, Y: integer): boolean;
const
  // A finger resting on a touch panel keeps emitting motion events a few
  // pixels around the contact point. Below this radius the gesture is still a
  // press-and-hold, not a window drag - without the slop the jitter cancelled
  // tTouch and the long-press menu never opened on touch screens.
  DRAG_SLOP = 12;
begin
  Result := (Abs(X - PX) >= DRAG_SLOP) or (Abs(Y - PY) >= DRAG_SLOP);
end;

procedure TfBG.FormMouseMove(Sender: TObject; Shift: TShiftState; X, Y: integer);
begin
  if DraggingWin then
  begin
    if not DragStarted then
    begin
      if not PastDragSlop(X, Y) then
        Exit;

      {$ifdef LCLQt6}
      // Wayland: only the compositor may move the window. Asking it here and
      // not on the press leaves taps and long presses to us.
      if TryQtStartSystemMove(Handle) then
      begin
        // The compositor owns the pointer now and swallows the mouse-up
        // (KWin does; Mutter is more forgiving), so end the press here. LCL's
        // implicit capture would otherwise stick to lVal forever and route
        // every later press - title-bar buttons, resize grips - back to it.
        DraggingWin := false;
        StopLongPress;
        SetCaptureControl(nil);
        Exit;
      end;
      {$endif}

      DragStarted := true;
    end;

    SetBounds(Left + (X - PX), Top + (Y - PY), Width, Height);
    tTouch.Enabled := false; // Dont popup stuff while moving
    // Use the resize timer with a very short interval for smooth panel scaling during drag
    // This prevents too frequent calls while still providing responsive scaling
    if not tResize.Enabled then
    begin
      tResize.Interval := 50; // Very short interval during dragging for responsiveness
      tResize.Enabled := true;
    end;
  end
  else
  if IsTouched and PastDragSlop(X, Y) then
    StopLongPress; // A finger that slides is not holding
end;

// FormCloseQuery event handler - called BEFORE FormClose
procedure TfBG.FormCloseQuery({%H-}Sender: TObject; var CanClose: boolean);
begin
  // No shutdown work happens here: the quit is not confirmed yet (the dialog
  // runs in FormClose), and anything done at this point would stick after a
  // Cancel. SetGlobalShutdown in particular is one-way — setting it here used
  // to leave extensions permanently dead when the user cancelled the quit.
  CanClose := true;
end;

// FormClose event handler
procedure TfBG.FormClose(Sender: TObject; var CloseAction: TCloseAction);
{$if defined(Darwin) or defined(Windows)}
var
  mr: TModalResult;
{$endif}
begin
  // Prevent recursive shutdown calls
  if FShuttingDown then
    Exit;
  FShuttingDown := true;

  // Save window position if using custom positioning
  if GetValidatedPosition = tpoCustom then
  begin
    native.SetSetting('position.last.left', Left);
    native.SetSetting('position.last.top', Top);
  end;

  // Save the window size when the user asked for it to be remembered
  // (placeForm reads it back). In fullscreen the stored pre-fullscreen
  // bounds are the real size; a maximized window has none of its own.
  if native.GetBoolSetting('size.main') then
    if IsFullscreenNow then
    begin
      if FStoredWindowInfo.Initialized then
      begin
        native.SetSetting('size.last.width', FStoredWindowInfo.Width);
        native.SetSetting('size.last.height', FStoredWindowInfo.Height);
      end;
    end
    else if WindowState = wsNormal then
    begin
      native.SetSetting('size.last.width', Width);
      native.SetSetting('size.last.height', Height);
    end;

  {$ifdef Darwin}
  if not firstboot then
    if self.Showing then
    begin
      // macOS order: alternate action left, Cancel beside the default, default last
      mr := SlickeDialog(sdsAuto, RS_QUIT_MINIMIZE_TITLE, RS_QUIT_MINIMIZE,
        [mbClose, mbCancel, mbSlickeMinimize], uxmtOK, mbSlickeMinimize);
      case mr of
      mrClose:
      begin
        Application.Terminate; // signal shutdown only when actually closing
        CloseAction := caFree;
      end;
      mrCancel: 
      begin
        FShuttingDown := false; // Reset flag if user cancels
        ResumeBootAfterCancelledClose;
        CloseAction := caNone;
        Exit;
      end;
      else
      begin
        CloseAction := caHide;
        FShuttingDown := false; // Reset flag for hide
        ResumeBootAfterCancelledClose;
        Exit;
      end;
      end;

    end;
  {$else}

  {$ifdef Windows}
  if not firstboot then
    if self.Showing then
    begin
      mr := SlickeDialog(sdsAuto, RS_QUIT_MINIMIZE_TITLE, RS_QUIT_MINIMIZE_WIN,
        [mbClose, mbSlickeMinimize, mbCancel], uxmtOK, mbSlickeMinimize);
      if mr = mrCancel then
      begin
        FShuttingDown := false;
        ResumeBootAfterCancelledClose;
        CloseAction := caNone;
        Exit;
      end;
      if mr <> mrClose then // mbSlickeMinimize
      begin
        CloseAction := caMinimize;
        FShuttingDown := false;
        ResumeBootAfterCancelledClose;
        Exit;
      end;
    end;

  Application.Terminate;
  CloseAction := caFree;
  {$else}
  if not firstboot then
    if SlickeDialog(sdsAuto, RS_QUIT_CAPTION, RS_QUIT_MSG,
      [[mbYes, mbNo], [mbNo, mbYes]], uxmtOK) = mrNo then
    begin
      FShuttingDown := false;
      ResumeBootAfterCancelledClose;
      CloseAction := caNone;
      Exit;
    end;

  Application.Terminate;
  CloseAction := caFree;
  {$endif}

  {$endif}

  // The quit is confirmed from here on (cancel/minimize exited above).
  // Release the kiosk keep-awake inhibition now rather than relying on the
  // native destructor: the detached-fetch-worker path in FormDestroy leaks
  // `native` deliberately, and an orphaned inhibitor child (systemd-inhibit /
  // caffeinate) would keep the system awake after Trndi is gone.
  if FKioskMode and Assigned(native) then
    native.SetKeepAwake(false);

  // Disable timers before shutting down threads to prevent new threads from being created
  if Assigned(tPing) then
    tPing.Enabled := false;
  if Assigned(tAgo) then
    tAgo.Enabled := false;
  if Assigned(tProgress) then
    tProgress.Enabled := false;

  ShutdownBackgroundThreads;

  {$ifdef TrndiExt}
  // The quit is confirmed: swap the window to the shutdown screen right away
  // so the user gets feedback before the settle-down waits below, not after.
  ShowShutdownScreen;

  // CRITICAL: Signal extension shutdown FIRST before stopping timers
  // This prevents new async operations from starting
  try
    // Block any new JS operations. The flag is one-way, which is why it is
    // only set here, after the quit is confirmed — never in FormCloseQuery.
    trndi.ext.engine.SetGlobalShutdown;

    // Let extensions run their unloadCallback while the engine and JS
    // contexts are still fully alive; once shutdown is signalled below,
    // no more JS may execute.
    if (not IsExtShuttingDown) and TTrndiExtEngine.HasInstance then
      TTrndiExtEngine.Instance.NotifyUnloadAll;

    // Signal shutdown to all extension components immediately
    SetExtShuttingDown(true);
    
    // Give more time for background threads to see the shutdown signal
    Application.ProcessMessages;
    Sleep(150);  // Increased even more
    Application.ProcessMessages;
    
    // Now stop all timers to prevent new operations
    if Assigned(tAgo) then
      tAgo.Enabled := false;
    if Assigned(tProgress) then
      tProgress.Enabled := false;
    if Assigned(tClock) then
      tClock.Enabled := false;
    StopClockSwap;
    if Assigned(tSwap) then
      tSwap.Enabled := false;
    if Assigned(tResize) then
      tResize.Enabled := false;
    if Assigned(tMissed) then
      tMissed.Enabled := false;
    if Assigned(tTouch) then
      tTouch.Enabled := false;
    if Assigned(tMain) then
      tMain.Enabled := false;
    
    // Process any remaining messages/synchronize calls with extended wait
    Application.ProcessMessages;
    Sleep(250);  // Increased significantly 
    Application.ProcessMessages;
    Sleep(150);  // Additional wait
    Application.ProcessMessages;
    
    // Now safely shutdown the extension engine
    TTrndiExtEngine.ReleaseInstance;
  except
    // Ignore shutdown errors - the OS will clean up remaining resources
  end;
  {$endif}

  // Stop web server timer if it's still running
  if Assigned(tWebServerStart) then
  begin
    tWebServerStart.Enabled := false;
    FreeAndNil(tWebServerStart);
  end;
  
  // Stop web server
  StopWebServer;

  // Ensure desktop indicators/readers don't keep showing stale data after shutdown
  try
    native.WriteCurrentIndicatorCache('', 0, 0);
  except
    // ignore errors during shutdown
  end;

  // Let normal form closure process continue with CloseAction := caFree
end;

procedure TfBG.ShutdownBackgroundThreads;
const
  // Budget for waiting on the fetch worker before detaching. Network calls
  // can outlive this; on timeout we hand the thread off to the runtime and
  // let it expire on its own (or get killed by process termination).
  FETCH_SHUTDOWN_TIMEOUT_MS = 3000;
var
  deadline: TDateTime;
begin
  // Disable and free the deferred GitHub releases trigger first so a queued
  // WM_TIMER can't spawn a fresh worker mid-teardown. Clearing the scheduled
  // flag matches the create-once gate in FormShow.
  if Assigned(tUpdateCheck) then
  begin
    tUpdateCheck.Enabled := false;
    FreeAndNil(tUpdateCheck);
  end;
  FUpdateCheckScheduled := false;

  if Assigned(FUpdateCheckThread) then
  begin
    // Same shape as the fetch threads: getURL is uninterruptible from here,
    // so we bound the wait and detach on timeout. ApplyResult gates on
    // FShuttingDown so a late-arriving Synchronize is a no-op.
    FUpdateCheckThread.Terminate;
    deadline := IncMilliSecond(Now, FETCH_SHUTDOWN_TIMEOUT_MS);
    while (not FUpdateCheckThread.Finished) and (Now < deadline) do
    begin
      Application.ProcessMessages;
      Sleep(20);
    end;
    if FUpdateCheckThread.Finished then
    begin
      SafeThreadRelease(FUpdateCheckThread);
      FUpdateCheckThread := nil;
    end
    else
    begin
      TrndiDLog('ShutdownBackgroundThreads: update-check worker still in getURL after timeout; detaching');
      // Deliberately leak the worker object: the process is exiting and the
      // OS reclaims it. Setting FreeOnTerminate from here instead would race
      // the RTL, which latches the flag BEFORE publishing Finished — a worker
      // finishing right now can miss the write and never self-free, and no
      // post-write re-check can tell "missed the latch" from "self-freeing
      // right now" without risking a double free.
      FUpdateCheckThread := nil;
    end;
  end;
  FUpdateCheckInFlight := false;

  if Assigned(FConnectivityThread) then
  begin
    FConnectivityThread.Terminate;
    while not FConnectivityThread.Finished do
      Application.ProcessMessages;
    SafeThreadRelease(FConnectivityThread);
    FConnectivityThread := nil;
  end;

  if Assigned(FPingThread) then
  begin
    FPingThread.Terminate;
    while not FPingThread.Finished do
      Application.ProcessMessages;
    SafeThreadRelease(FPingThread);
    FPingThread := nil;
  end;

  if Assigned(FPredictionThread) then
  begin
    FPredictionThread.Terminate;
    while not FPredictionThread.Finished do
      Application.ProcessMessages;
    SafeThreadRelease(FPredictionThread);
    FPredictionThread := nil;
  end;

  if Assigned(FGlucoseFetchThread) then
  begin
    // Terminate only sets a flag; the worker is typically blocked inside the
    // synchronous api.getReadings call which can't be interrupted from here.
    // Real cancellation would require an HTTP abort hook in every TrndiAPI
    // backend (deferred). For now, bound the wait so a slow/dead backend
    // doesn't hang shutdown; on timeout, detach the worker and let it finish
    // its network call in the background. FFetchThreadDetached then gates
    // the api/native free in FormDestroy below to avoid use-after-free.
    FGlucoseFetchThread.Terminate;
    deadline := IncMilliSecond(Now, FETCH_SHUTDOWN_TIMEOUT_MS);
    while (not FGlucoseFetchThread.Finished) and (Now < deadline) do
    begin
      Application.ProcessMessages;
      Sleep(20);
    end;
    if FGlucoseFetchThread.Finished then
    begin
      SafeThreadRelease(FGlucoseFetchThread);
      FGlucoseFetchThread := nil;
    end
    else
    begin
      TrndiDLog('ShutdownBackgroundThreads: fetch worker still in api.getReadings after timeout; detaching');
      // Same deliberate leak as the update-check worker above: FreeOnTerminate
      // set from here races the RTL's latch of it.
      FGlucoseFetchThread := nil;
      FFetchThreadDetached := true;
    end;
  end;

  if Assigned(FHistoryFetchThread) then
  begin
    // Same shape as FGlucoseFetchThread: history fetches sit inside the same
    // uninterruptible api.getReadings call, so bound the wait and detach on
    // timeout. A detached history worker still touches api when it returns,
    // so it gates FFetchThreadDetached too (same api/native lifetime).
    FHistoryFetchThread.Terminate;
    deadline := IncMilliSecond(Now, FETCH_SHUTDOWN_TIMEOUT_MS);
    while (not FHistoryFetchThread.Finished) and (Now < deadline) do
    begin
      Application.ProcessMessages;
      Sleep(20);
    end;
    if FHistoryFetchThread.Finished then
    begin
      SafeThreadRelease(FHistoryFetchThread);
      FHistoryFetchThread := nil;
    end
    else
    begin
      TrndiDLog('ShutdownBackgroundThreads: history worker still in api.getReadings after timeout; detaching');
      // Same deliberate leak as the update-check worker above.
      FHistoryFetchThread := nil;
      FFetchThreadDetached := true;
    end;
  end;
end;

procedure TfBG.fbReadingsDblClick(Sender: TObject);
begin

end;

procedure TfBG.FormActivate(Sender: TObject);
begin
  StopFlashing;
end;

procedure TfBG.FormClick(Sender: TObject);
begin
  StopFlashing;
end;

procedure TfBG.bSettingsClick(Sender: TObject);
begin
  ShowOnce('settings.rightclick', RS_RIGHT_CLICK);
  miSettings.Click;
end;

// The action bound to each pnTouchMenu button, defined in exactly one place so
// the OnMouseDown and OnClick entry points below can never drift apart.
// Actions that take over the screen hide the panel first, so the user is not
// left tapping through a full-screen overlay afterwards.
procedure TfBG.TouchMenuAction(Sender: TObject);
var
  p: TPoint;
begin
  if Sender = bMenuPanelClose then
    pnTouchMenu.Hide
  else if Sender = bTouchSettings then
    miSettings.Click
  else if Sender = bTouchFull then
  begin
    miFullScreen.Click;
    pnTouchMenu.Hide;
  end
  else if Sender = bTouchRefresh then
  begin
    pnTouchMenu.Hide;
    miForce.Click;
  end
  else if Sender = bTouchHistory then
  begin
    pnTouchMenu.Hide;
    miHistory.Click;
  end
  else if Sender = bTouchExit then
  begin
    pnTouchMenu.Hide;
    miExit.Click;
  end
  else if Sender = bTouchMenu then
  begin
    p := Mouse.CursorPos;
    pmSettings.PopUp(p.X, p.Y);
  end;
end;

// Single OnMouseDown handler shared by all pnTouchMenu buttons.
// OnMouseDown fires on first touch contact regardless of where the finger
// lifts, making it reliable on Qt/Linux where QPushButton::clicked() requires
// the release point to still be inside the button hit rect.
procedure TfBG.pnTouchButtonMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: Integer);
begin
  if Button <> mbLeft then Exit;
  TouchMenuMouseDownFired := true;
  TouchMenuAction(Sender);
end;

// Fallback path for pointer devices, where OnMouseDown has already run the
// action; the flag swallows this second delivery.
procedure TfBG.pnTouchButtonClick(Sender: TObject);
begin
  if TouchMenuMouseDownFired then begin TouchMenuMouseDownFired := false; Exit; end;
  TouchMenuAction(Sender);
end;

// KeyPreview puts this ahead of the focused button. A press whose click never
// arrived (the action hid the panel, or the finger slid off) leaves the flag
// set, and it would swallow the Enter or Space that comes next.
procedure TfBG.FormKeyDown(Sender: TObject; var Key: word; Shift: TShiftState);
begin
  TouchMenuMouseDownFired := false;
end;

procedure TfBG.FormResize(Sender: TObject);
var
  warnTintTmp: TColor;
  warnAlphaTmp: byte;
  warnLayoutTmp: TWarnLayout;
begin
  if FShutdownScreen then
    Exit; // The shutdown screen owns the window now; keep its layout alone

  if Sender = lval then
    tResize.OnTimer(self)
  else
  begin
    // Normal resize handling - let the timer handle dragging vs non-dragging logic
    if not tResize.Enabled then
      tResize.Enabled := true
    else
    if not DraggingWin then
    begin
      // Only restart timer when not dragging to prevent rapid resize interruptions
      tResize.Enabled := false;
      tResize.Enabled := true;
    end;

    if not DraggingWin then
    begin
      // Only hide labels during resize if they don't have valid content
      if lVal.Caption = '' then
        lVal.Visible := false;
      FAgoBadge.Visible := false;
      FTirBadge.Visible := false;
    end;

    // Apply alpha control only - rounded corners are handled by pnWarningPaint.
    // Opacity is derived from the current severity (see GetWarnSeverityVisual).
    if pnWarning.Visible then
    begin
      GetWarnSeverityVisual(FWarnSeverity, warnTintTmp, warnAlphaTmp, warnLayoutTmp);
      ApplyAlphaControl(pnWarning, warnAlphaTmp);
    end;

    // Keep the thin left-side progress bar sized with the form
    if Assigned(pbNextProgress) then
    begin
      pbNextProgress.Height := ClientHeight;
      pbNextProgress.Width := Max(6, ClientWidth div 40);
      pbNextProgress.Left := 0;
      // Full invalidate: a grow only marks the newly exposed strip dirty, and
      // a partially repainted capsule shows seams from the old size.
      pbNextProgress.Invalidate;
      nextProgressChange;
    end;

    // Keep the connection badge background aligned while the label moves.
    UpdateConnectionBadgeBackgroundBounds;
  end;
end;

procedure TfBG.FormShow(Sender: TObject);
begin
  // In case the handle was created before native existed (CreateWnd skipped).
  ApplyCaptureExclusion;
  placeForm;
  placed := true;
  lVal.font.Quality := fqCleartype;

  // Ensure the next-reading progress panel is correctly positioned
  if Assigned(pbNextProgress) then
  begin
    pbNextProgress.Height := ClientHeight;
    pbNextProgress.Width := Max(6, ClientWidth div 40);
    pbNextProgress.Left := 0;
    pbNextProgress.BringToFront;
    pbNextProgress.Visible := native.GetBoolSetting('main.next_progress', false);
    // Full invalidate — see FormResize: partial exposure repaints leave seams.
    pbNextProgress.Invalidate;
  end;
  
  // Check if we need to close after FormCreate completed (e.g., fresh install with no config)
  if FCloseAfterFormCreate then
  begin
    FCloseAfterFormCreate := false;
    Close;
    Exit;
  end;
  
  // Defer the GitHub releases check off the FormShow path. TrndiNative.getURL
  // is a synchronous HTTPS call (typ. hundreds of ms, much longer if the
  // remote stalls). Running it inline blocks the form's first WM_PAINT,
  // which on slow networks shows up as "icon in taskbar but window invisible"
  // for the duration of the request. A one-shot TTimer reuses the existing
  // pattern for tWebServerStart below; the OnTimer handler retires it.
  // Kiosk mode skips the check entirely: an unattended wall display has
  // nobody to click an update dialog away.
  if (not FUpdateCheckScheduled) and (not FKioskMode) then
  begin
    FUpdateCheckScheduled := true;
    tUpdateCheck := TTimer.Create(Self);
    tUpdateCheck.Interval := 1500;
    tUpdateCheck.OnTimer := @tUpdateCheckTimer;
    tUpdateCheck.Enabled := true;
  end;

  // Kiosk activation is deferred the same way: entering fullscreen while the
  // window manager is still mapping/placing the window is unreliable on some
  // platforms (DoFullScreen flips BorderStyle and WindowState), so let the
  // first paint land and then flip. One-shot; the handler retires the timer.
  if FKioskMode and (not FKioskApplied) then
  begin
    FKioskApplied := true;
    tKioskApply := TTimer.Create(Self);
    tKioskApply.Interval := 300;
    tKioskApply.OnTimer := @tKioskApplyTimer;
    tKioskApply.Enabled := true;
  end;

  // Subscribe to OS wake-from-sleep events. Done in FormShow so the main
  // form's window handle is allocated (Windows path subclasses its WndProc).
  if Assigned(native) then
    native.RegisterWakeCallback(@OnSystemWake);

  // Bring the window back when the user clicks one of our notifications
  // (best-effort; platforms without click reporting never fire it).
  if Assigned(native) then
    native.RegisterNoticeClickCallback(@OnNoticeClick);

  // Show the multi-user name as a native title-bar badge (Windows). Done here
  // so the handle is allocated and the badge's owner-subclass chains on top of
  // the wake hook registered just above.
  RefreshUserBadge;
end;
{$ifdef DARWIN}
procedure TfBG.ToggleFullscreenMac;
var
  macWindow: NSWindow;
begin
  // The form's own window, through its view: on Cocoa a form's Handle is its
  // content view, not the NSWindow. Asking the application for its main window
  // instead gives nil while Trndi is in the background (a kiosk autostart).
  macWindow := NSView(Handle).window;

  if Assigned(macWindow) then
    macWindow.toggleFullScreen(nil)
  else
    ShowMessage(RS_FULLSCREEN_FAILED);
end;
{$endif}

procedure TfBG.lDiffDblClick(Sender: TObject);
begin
  DoFullscreen;
end;

// Determine if the form is currently in fullscreen mode. Multiple conditions
// because WindowState alone isn't reliable across widgetsets.
function TfBG.IsFullscreenNow: boolean;
begin
  Result := (BorderStyle = bsNone) and
    ((WindowState = wsFullScreen) or (BoundsRect.Width >= Screen.Width) and
    (BoundsRect.Height >= Screen.Height));
end;

{$ifdef LCLQt6}
// LCL-Qt6 pins frameless (bsNone) forms to a *fixed* Qt size — min = max =
// current (TQtMainWindow.Resize calls QWidget_setFixedSize). Wayland
// compositors are the only party allowed to resize a window and they honor
// those hints even for fullscreen, so showFullScreen parks the window in the
// screen's top-left corner at its old size instead of covering the screen.
// Lift the constraint before requesting fullscreen; leaving fullscreen
// re-pins it via the SetBounds -> TQtMainWindow.Resize path.
procedure QtUnpinFixedSize(AHandle: THandle);
const
  QWIDGETSIZE_MAX = 16777215; // Qt's QWIDGETSIZE_MAX
var
  QtWidget: TQtWidget;
begin
  if AHandle = 0 then
    Exit;
  QtWidget := TQtWidget(AHandle);
  if not Assigned(QtWidget) or not Assigned(QtWidget.Widget) then
    Exit;
  QWidget_setMinimumSize(QtWidget.Widget, 0, 0);
  QWidget_setMaximumSize(QtWidget.Widget, QWIDGETSIZE_MAX, QWIDGETSIZE_MAX);
end;
{$endif}

procedure TfBG.DoFullScreen;
var
  IsCurrentlyFullscreen: boolean;
begin
  {$ifdef DARWIN}
  ToggleFullscreenMac;
  {$endif}
  IsCurrentlyFullscreen := IsFullscreenNow;

  // Remember the window position for restoration
  if not FStoredWindowInfo.Initialized and not IsCurrentlyFullscreen then
  begin
    FStoredWindowInfo.Left := Left;
    FStoredWindowInfo.Top := Top;
    FStoredWindowInfo.Width := Width;
    FStoredWindowInfo.Height := Height;
    FStoredWindowInfo.WindowState := WindowState;
    FStoredWindowInfo.BorderStyle := BorderStyle;
    FStoredWindowInfo.FormStyle := FormStyle;
    FStoredWindowInfo.Initialized := true;
  end;

  if IsCurrentlyFullscreen then
  begin
    // First, change the window state to normal
    WindowState := wsNormal;
    Application.ProcessMessages;
    Screen.Cursor := crDefault;

    // Then restore border styles. With the application-drawn title bar the
    // window is frameless by design and must stay that way.
    if OwnTitleBarActive then
      BorderStyle := bsNone
    else
      BorderStyle := bsSizeToolWin;
    FormStyle := fsNormal;
    Application.ProcessMessages;

    // Restore previous window size and position
    if FStoredWindowInfo.Initialized then
    begin
      SetBounds(FStoredWindowInfo.Left, FStoredWindowInfo.Top,
        FStoredWindowInfo.Width, FStoredWindowInfo.Height);
      WindowState := FStoredWindowInfo.WindowState;
      FStoredWindowInfo.Initialized := false;
    end
    else
    begin
      // Fallback if stored position is not available
      Width := Max(Screen.Width div 5, 200);
      Height := Max(Screen.Height div 5, 300);
      Top := (Screen.Height div 2) - (Height div 2);
      Left := (Screen.Width div 2) - (Width div 2);
    end;
  end
  else
  begin
    // Enter fullscreen mode

    // First, make sure we're in normal state to avoid issues
    if WindowState = wsMaximized then
      WindowState := wsNormal;
    Application.ProcessMessages;

    // Remove borders first
    BorderStyle := bsNone;
    FormStyle := fsStayOnTop;
    Application.ProcessMessages;

    {$ifdef LCLQt6}
    // The BorderStyle/FormStyle flips above just re-pinned the fixed size;
    // unpin last so the compositor may actually grow the window.
    QtUnpinFixedSize(Handle);
    {$endif}

    // Finally set to fullscreen
    WindowState := wsFullScreen;

    // Force repaint to ensure display updates properly
    Invalidate;

    Screen.Cursor := crNone;
    // FIx Raspbian issues
    if IsProblematicWM then
      if not (IsSemiProblematicWM or OwnTitleBarActive) then
      begin
        BorderStyle := bsToolWindow;
      end;
  end;

  // The drawn title bar hides while fullscreen and returns with the window.
  UpdateOwnTitleBarState;

  {$ifdef DARWIN}
  // The BorderStyle flips above add and remove the window's titled style mask,
  // and AppKit drops title-bar accessories along with the title bar — so the
  // badge has to be re-attached on the way out of fullscreen (and released on
  // the way in, which ShowUserBadge does when it finds no title bar). Only
  // macOS: on Windows the flip recreates the window handle, and the layered
  // badge there deliberately keeps its owner subclass until WM_NCDESTROY.
  RefreshUserBadge;
  {$endif}

  // Adjust for dark mode if applicable
  setColorMode;

  // The persistent clock only exists while fullscreen; sync it with the state
  // the toggle just produced rather than waiting for the next timer tick.
  UpdateClockOverlay(true);
end;
{$ifdef LCLQt6}
function TryQtStartSystemMove(AHandle: THandle): boolean;
var
  QtWidget: TQtWidget;
  sessionType: string;
  qwin: QWindowH;
begin
  Result := false;
  sessionType := GetEnvironmentVariable('XDG_SESSION_TYPE');
  if LowerCase(sessionType) <> 'wayland' then
    Exit;

  if AHandle = 0 then
    Exit;

  QtWidget := TQtWidget(AHandle);
  if not Assigned(QtWidget) or not Assigned(QtWidget.Widget) then
    Exit;

  qwin := QWidget_windowHandle(QtWidget.Widget);
  if qwin = nil then
    Exit;

  Result := QWindow_startSystemMove(qwin);
end;
{$endif}

procedure TfBG.lValMouseDown(Sender: TObject; Button: TMouseButton;
Shift: TShiftState; X, Y: integer);
begin
  // Fullscreen is frameless too, but there is nowhere to move it
  if (((Button = mbLeft) and (self.BorderStyle = bsNone)) or (Button = mbMiddle))
    and not IsFullscreenNow then
  begin   // Handle window moving; FormMouseMove takes over past the drag slop
    DraggingWin := true;
    DragStarted := false;
  end;

  StartLongPress(X, Y);
end;

procedure TfBG.StartLongPress(X, Y: integer);
begin
  PX := X;
  PY := Y;
  LongPressFired := false;
  if not HasTouch then
    Exit;

  StartTouch := Now;
  IsTouched := true;
  tTouch.Enabled := false; // Restart the countdown if it was already running
  tTouch.Enabled := true;
end;

procedure TfBG.StopLongPress;
begin
  IsTouched := false;
  tTouch.Enabled := false;
  StartTouch := 0;
end;

procedure TfBG.LongPressMouseDown(Sender: TObject; Button: TMouseButton;
Shift: TShiftState; X, Y: integer);
begin
  if Button = mbLeft then
    StartLongPress(X, Y);
end;

procedure TfBG.LongPressMouseUp(Sender: TObject; Button: TMouseButton;
Shift: TShiftState; X, Y: integer);
begin
  StopLongPress;
end;

// Handle mouse up on lVal
procedure TfBG.lValMouseUp(Sender: TObject; Button: TMouseButton;
Shift: TShiftState; X, Y: integer);
begin
  StopLongPress;

  if DraggingWin then
  begin
    DraggingWin := false;
    // Restore normal timer interval
    tResize.Interval := 500; // Back to normal interval from form design
    // Trigger a full resize operation now that dragging is complete
    // This ensures all UI elements are properly scaled for the final window size.
    // Only after a real drag - relaying out on every tap made the labels blink.
    if DragStarted then
    begin
      DragStarted := false;
      FormResize(Self);
    end;
  end;
end;

{$ifdef TEST}
{$I ../../tests/inc/umain_implementation.inc}
{$endif}

var
  DefaultBGTheme: TTrndiTheme;

initialization
  // Default BG colors for profiles with no stored 'ux.bg_color_*' settings.
  // Same palette as uconf's color reset — keep them sourced from trndi.theme.
  DefaultBGTheme := TrndiThemeClassic;
  bg_color_ok := DefaultBGTheme.ColorOk;
  bg_color_ok_txt := DefaultBGTheme.ColorOkText;
  bg_color_hi := DefaultBGTheme.ColorHigh;
  bg_color_hi_txt := DefaultBGTheme.ColorHighText;
  bg_color_lo := DefaultBGTheme.ColorLow;
  bg_color_lo_txt := DefaultBGTheme.ColorLowText;
  bg_rel_color_hi := DefaultBGTheme.ColorRangeHigh;
  bg_rel_color_hi_txt := DefaultBGTheme.ColorRangeHighText;
  bg_rel_color_lo := DefaultBGTheme.ColorRangeLow;
  bg_rel_color_lo_txt := DefaultBGTheme.ColorRangeLowText;


end.

