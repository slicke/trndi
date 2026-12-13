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
 * - 2026-12-13: RequestHistoryFetch and UpdatePredictionLabel start no
 *   worker while FBootConnectPending is set.
 * - 2026-08-21: setDarkMode is in the native base contract now, so the
 *   {$ifdef windows} argument splice is gone - the handle is passed
 *   unconditionally and ignored off-Windows.
 *
 * MODIFICATION NOTICE (GPLv3 Section 5):
 * - 2026-09-20: Fired alerts are broadcast to extensions next to the web
 *   publish (level, sensor fault and missing-reading alerts).
 * - 2026-10-06: UpdatePredictionLabel clears the web API's forecast while
 *   predictions are switched off.
 *)
(* MODIFICATION NOTICE (2026-08-11): The alert engine is now evaluated once
   per update, before the threshold routing, so its hysteresis band and
   min-duration persistence survive readings that dip just inside range;
   routing an in-band reading to the "normal" handler used to reset the
   engine and defeat both settings. *)
(* MODIFICATION NOTICE (2026-08-18): ProcessCurrentReading and
   UpdateUIBasedOnGlucose now decline to run on an empty reading or while the
   data is stale. A placeholder (the BG_NO_VAL sentinel lastReading returns
   with no readings, or a newest entry the backend cleared as unparsable)
   reads as -904 and used to raise a false critical urgent-low alert and a
   "LOW" hero value; re-running either procedure on stale data re-fired alarms
   for an hours-old reading and repainted the outage screen as live. Both now
   read the newest reading that carries a value, as does IsDataFresh, and
   ApplyFetchedReadings drops leading entries with neither value nor timestamp
   - one unparsable newest item used to report a total outage with current data
   behind it. Also: extensions are told about staleness from the path that
   actually runs on a stale fetch; time-in-range skips placeholder readings and
   its optional mean now honours the same range.time window as the percentage
   beside it; the UI-update gate compares the time-in-range hint rather than
   lTir's never-assigned Color; each prediction horizon picks its nearest entry
   independently (the old in-scan exclusions could hide an exact match) and
   formats values in the display unit's own precision; DisplayLowRange no
   longer force-shows the off-range bar that its range-colour branch just hid;
   setColorMode takes back a title-bar tint it lent from the off-range banner,
   and restores the multi-user colour bar when the title-bar badge goes away. *)
(* MODIFICATION NOTICE (2026-08-27): RequestAsyncFetch and RequestHistoryFetch
   now decline to start while FPredictionThread is live. The prediction worker
   calls api.predictReadings on the shared api object but runs outside
   FApiCallInFlight (it is spawned from the glucose worker's ApplyResult,
   while that fetch still holds the flag), so a periodic or manual fetch could
   land on api concurrently with it and cross-wire api.lastErr. *)
(* MODIFICATION NOTICE (2026-08-27): UpdateLabelForReading, the empty-slot
   clear in ProcessTimeIntervals and RenderPredictionDots now write the
   TTrendSlot model (TrendSlots/PredictionSlots) instead of encoding state
   into the dots' Caption/Hint/Tag/Font.Color; slot values are stored in
   mmol, and MarkTrendGaps' older-reading anchor is passed in mmol too.
   Second pass, same date: the per-dot controls are gone entirely — the
   placement pipeline writes slots only, HandleLatestReadingFreshness no
   longer touches a control, and ApplyFetchedReadings relays out via
   UpdateTrendDots (the single-surface layout pass in umain_dots). *)
(* MODIFICATION NOTICE (2026-09-20): ProcessTimeIntervals records the slot
   anchor of each placement and how many slots it advanced (FTrendAnchor /
   FTrendSlideBy), which UpdateTrendDots turns into the reading-arrival
   slide. *)
(* MODIFICATION NOTICE (2026-09-27): UpdateStatusItem mirrors the reading into
   the optional macOS menu-bar status item, from FinalizeUpdate and
   ApplyStaleDisplayState alongside the dock badge. It defaults to on while
   the Dock auto-hides, and its menu can switch it off ("Hide from menu
   bar"). *)
(* MODIFICATION NOTICE (2026-10-07): Added the day-long reading cache
   (RefreshHistoryCache, StoreHistoryCache, HeldReadings) that the history
   graph, the summary report and the web API read instead of the poll's
   bgs alone. *)
(* Glucose update pipeline, data fetching, UI state and color logic for TfBG.
   Extracted from units/forms/umain.pp.
   Included in the implementation section of umain.pp only.
*)

// Show or hide the rotating trend arrow overlay and set its angle/colour.
procedure TfBG.UpdateTrendArrow(const reading: BGReading; havePrev: boolean;
  gapMin: integer);
var
  deltaPer5: double;
  angle: single;
  haveDelta: boolean;
begin
  // Prefer an angle derived from the actual rate of change; fall back to the
  // discrete trend when no usable delta is available (first/stale reading).
  haveDelta := havePrev and (gapMin > 0)
    and (gapMin < (INTERVAL_MINUTES * DELTA_MAX))
    and (Length(bgs) >= 2) and (not bgs[0].empty) and (not bgs[1].empty);
  if haveDelta then
  begin
    // Normalise to a 5-minute rate. Clamp the divisor to >= 5 min so readings
    // closer together than the standard interval don't amplify a small drift
    // into a steep tilt; longer gaps still attenuate (a slower true rate).
    deltaPer5 := (bgs[0].convert(mgdl) - bgs[1].convert(mgdl)) * 5.0
      / Max(gapMin, INTERVAL_MINUTES);
    angle := CalculateTrendAngle(deltaPer5);
  end
  else
    angle := TrendToAngle(reading.trend);
  FLastArrowAngle := angle; // Cached so the floating window can reuse it.

  if not RotatingArrow then
  begin
    if Assigned(FTrendArrow) then
      FTrendArrow.Visible := false;
    lArrow.Visible := true;
    HideArrowForClockSwap;
    Exit;
  end;

  // Lazily create the overlay, sharing lArrow's parent so it sits over the
  // same client area.
  if not Assigned(FTrendArrow) then
  begin
    FTrendArrow := TTrendArrow.Create(Self);
    FTrendArrow.Parent := lArrow.Parent;
  end;

  FTrendArrow.ArrowColor := lArrow.Font.Color;
  FTrendArrow.BoundsRect := lArrow.BoundsRect;
  FTrendArrow.Angle := angle;
  lArrow.Visible := false;
  FTrendArrow.Visible := true;
  FTrendArrow.SendToBack;
  HideArrowForClockSwap;
end;

// Request data from the backend and update GUI
procedure TfBG.ProcessCurrentReading;
var
  reading: BGReading;
  havePrev: boolean;
  gapMin: integer;
  deltaVal: double;

  // WithSign false gives the bare magnitude: the delta pill's chevron already
  // says which way, so "+" beside "▲" would say it twice.
function FormatSigned(const Value: double; const WithSign: boolean = true): string;
  var
    signStr: string;
    fmtStr: string;
    v: double;
  begin
    v := Value;
    if not WithSign then
    begin
      signStr := '';
      v := Abs(Value);
    end
    else
    if Value = 0 then
      signStr := '±'
    else
    if Value > 0 then
      signStr := '+'
    else
      signStr := '';

    fmtStr := StringReplace(BG_MSG_SIG_SHORT[un], '%+', signStr, [rfReplaceAll]);
    Result := SysUtils.Format(fmtStr, [v]);
  end;
begin
  if firstboot then
    exit;
  // The newest reading that carries a value, which is not always bgs[0]: a
  // backend that could not parse an item clears it but keeps its slot, and the
  // hero should show the most recent real value rather than skip an update
  // because a placeholder happens to be at the head of the list. Matches what
  // ApplyStaleDisplayState puts up for the same reason.
  reading := lastDataReading;

  // Never render a placeholder as if it were a reading. With bgs empty (or
  // every entry cleared) lastDataReading falls back to the BG_NO_VAL sentinel
  // (-904), which is below any low limit and used to put a false "LOW" up as
  // the hero value. The fetch pipeline reaches this only via
  // ApplyFetchedReadings, but ApplySettingsInstantly calls it directly on
  // whatever happens to be cached.
  if reading.empty then
    exit;

  // ApplyStaleDisplayState owns the presentation for the duration of an
  // outage: the dimmed struck-out hero, the cleared delta/age/TIR slots and
  // the stale background. Re-running the live path over it (again, only
  // reachable from ApplySettingsInstantly) rewrites the caption as a current
  // value and clears lVal.Font.Style further down, taking the strike-through
  // with it, so the screen claims a reading that may be hours old is live.
  if FTrendDataStale then
    exit;

  if not privacyMode then
  begin
    if reading.val > api.limitHI then
      lVal.Caption := RS_HIGH
    else
    if reading.val < api.limitLO then
      lVal.Caption := RS_LOW
    else
      lVal.Caption := reading.format(un, BG_MSG_SHORT, BGPrimary);
  end
  else
    lVal.Caption := '';

  lval.hint := lval.Caption;

  havePrev := (Length(bgs) >= 2) and (not bgs[0].empty) and (not bgs[1].empty);
  if havePrev then
    gapMin := MinutesBetween(bgs[0].date, bgs[1].date)
  else
    gapMin := MaxInt;

  if (not havePrev) or (gapMin >= (INTERVAL_MINUTES * DELTA_MAX)) then
  begin
    lDiff.Caption := '--';
    FDiffText := lDiff.Caption;
    FDiffRateKnown := false;
  end
  else
  begin
    // Show the change over one reporting interval, not the raw difference
    // between the last two samples. When a reading is dropped, bgs[1] sits two
    // intervals back and the raw difference silently covers twice the window it
    // appears to — a gap just under the DELTA_MAX cutoff still passes the guard
    // above. Normalising keeps this number agreeing with the trend arrow, which
    // already scales the same way in UpdateTrendArrow, and with what xDrip and
    // Nightscout report for the same gap.
    if reading.deltaEmpty then
      deltaVal := bgs[0].convert(un) - bgs[1].convert(un)
    else
      // Backend-supplied deltas (Tandem, CareLink) store the raw observed
      // difference too, so they need the same scaling.
      deltaVal := reading.convert(un, BGDelta);

    // Clamp the divisor to a full interval so samples arriving closer together
    // than usual can't amplify a small drift into a large-looking delta.
    deltaVal := deltaVal * INTERVAL_MINUTES / Max(gapMin, INTERVAL_MINUTES);
    // The same rate in mg/dL, for the tint: DiffLabelColor classifies it
    // with the arrow's thresholds, which are mg/dL per interval.
    FDiffRateMgdl := deltaVal * BG_CONVERTIONS[mgdl][un];
    FDiffRateKnown := true;
    // Rate first, caption after: with the chevron beside it the text drops
    // its sign, and DeltaChevronShown reads the rate state.
    lDiff.Caption := FormatSigned(deltaVal, not DeltaChevronShown);
    FDiffText := FormatSigned(deltaVal);
  end;
  lArrow.Caption := reading.trend.Img;
  UpdateTrendArrow(reading, havePrev, gapMin);
  lVal.Font.Style := [];

  // Paint the value labels synchronously so they hit the screen before the
  // deferred resize / dot relayout runs on the next message-loop tick —
  // queued async calls outrank WM_PAINT, so without this the value would
  // only appear after the heavy layout work completes.
  lVal.Refresh;
  lArrow.Refresh;
  lDiff.Refresh;

  TrndiDLog(Format(RS_LATEST_READING, [reading.val, DateTimeToStr(reading.date)]));

  if native.GetBoolSetting('main.announce', false) then
    speakReading;

  SetNextUpdateTimer(reading.date);
end;

{------------------------------------------------------------------------------
  NotifyExtensionsLevel
  ---------------------
  Broadcast the current glucose classification to extensions as
  levelCallback(level, previous). Fired on every finalized reading update, not
  only on transitions — extensions that only care about changes compare the
  two arguments, while ambient outputs (smart lamps, RGB devices) can use the
  repeat calls to re-assert their state. Runs for stale updates too, so lights
  driven by an extension don't keep signalling an outdated level.
 ------------------------------------------------------------------------------}
procedure TfBG.NotifyExtensionsLevel(const Fresh: boolean);
{$ifdef TrndiExt}
var
  lvl: string;
begin
  if Fresh then
  begin
    // IsDataFresh reports true on first boot before anything was fetched;
    // there is no level to broadcast until a reading exists.
    if (Length(bgs) < 1) or bgs[0].empty then
      Exit;
    case bgs[0].level of
    trndi.types.BGHigh:
      lvl := 'high';
    trndi.types.BGLOW:
      lvl := 'low';
    trndi.types.BGRangeHI:
      lvl := 'range-high';
    trndi.types.BGRangeLO:
      lvl := 'range-low';
    else
      lvl := 'normal';
    end;
  end
  else
    lvl := 'stale';

  callFunc('levelCallback', [lvl, FExtLastLevel]);
  FExtLastLevel := lvl;
end;
{$else}
begin
end;
{$endif}

function TfBG.FinalizeReadingUpdate(const Boot: boolean): boolean;
begin
  Result := IsDataFresh;
  if Result then
    ApplyFreshDisplayState
  else
    ApplyStaleDisplayState;

  NotifyExtensionsLevel(Result);

  if (not Result) and (not Boot) then
    Exit;

  FinalizeUIUpdate;

  if pnWarning.Visible then
    fixWarningPanel;

  {$ifdef TrndiExt}
  callFunc('fetchCallback',[
    bgs[0].format(mgdl, BG_MSG_SHORT),
    bgs[0].format(mmol, BG_MSG_SHORT),
    bgs[0].format(mgdl, BG_MSG_SIG_SHORT, BGDelta),
    bgs[0].format(mmol, BG_MSG_SHORT, BGDelta),
    not bgs[0].empty
    ]);
  {$endif}
end;

function TfBG.IsDataFresh: boolean;
begin
  Result := false;
  if firstboot then
    Exit(true);

  if Length(bgs) < 1 then
    Exit(false);

  // Dated from the newest reading that actually carries a value, not from
  // bgs[0]. Backends clear an entry they cannot parse (both Dexcom drivers do)
  // and the cleared entry keeps its slot, so keying on bgs[0] let one malformed
  // item at the head of the list report a total outage — stale card, missing-
  // readings alert and a pegged progress tube — with current data sitting one
  // index behind it. lastDataReading falls back to bgs[0] when every entry is
  // empty, which is the genuine no-data case and still answers false.
  Result := MinutesBetween(Now, lastDataReading.date) <= native.GetIntSetting('system.fresh_threshold', DATA_FRESHNESS_THRESHOLD_MINUTES);
end;

//------------------------------------------------------------------------------
// Display state that accompanies IsDataFresh. Split out of the predicate so
// both fetch paths (empty result and stale result) apply the same state — as
// side effects of a short-circuited `or` they used to be skipped whenever the
// result set was empty, which is exactly the boot-with-no-data case.
//------------------------------------------------------------------------------

procedure TfBG.ApplyFreshDisplayState;
begin
  if firstboot then
    Exit;

  // lVal.Font.Color is deliberately not restored here: fBG.color is still the
  // stale black at this point (ProcessCurrentReading picks the new background
  // afterwards), so any color computed now would be wrong. UpdateUIColors owns
  // it and runs from FinalizeUIUpdate once the background is final.
  tMissed.Enabled := false;
  // A fresh reading is by definition not overdue; clear the amber before
  // UpdateUIColors paints the badge, rather than 15 s later on the next tAgo.
  // The flag alone is not enough: a late reading that repeats the previous
  // value, colour and TIR passes ShouldUpdateUI as "nothing changed", and
  // tAgo only repaints on a flip it can no longer see — so the amber stayed
  // on a fresh "2 min". Invalidate the UI-state cache as the stale path does.
  if FAgoOverdue then
  begin
    FAgoOverdue := false;
    FLastUIColor := TColor(-1);
  end;
  // Hand the value's size back to the LCL's fill-the-label logic, which
  // ApplyStaleDisplayState turns off so the card can shrink the dimmed hero.
  lVal.OptimalFill := true;
end;

procedure TfBG.ApplyStaleDisplayState;
var
  haveReading: boolean;
  stale: BGReading;
begin
  if firstboot then
    Exit;

  StopClockSwap; // the hero belongs to the stale card from here
  haveReading := Length(bgs) > 0;

  if haveReading then
  begin
    // Let tMissed drive the stale card's live age; it needs a real timestamp,
    // since with bgs empty lastReading.date is 0.
    tMissed.OnTimer(tMissed);
    tMissed.Enabled := true;
  end
  else
    tMissed.Enabled := false;

  // The age and the last-reading context belong to the stale card now, so the
  // delta and "last update" slots are cleared rather than repeating the same
  // facts around it. lAgo in particular is only re-armed by FinalizeUpdate on
  // the fresh path, so without this it would sit on the boot caption for the
  // whole outage.
  lDiff.Caption := '';
  FDiffText := '';
  FDiffRateKnown := false;
  FAgoBadge.Clear;
  // Same reasoning for time-in-range, which CalcRangeTime only recomputes on
  // the fresh path: it is a percentage over a window that has stopped
  // collecting, so leaving it up reads as a live statistic. Cleared rather than
  // hidden because ScaleLbl force-shows every label it touches on resize, but
  // returns immediately on an empty caption — the same way lDiff/lAgo stay
  // gone. CalcRangeTime fills it back in on recovery.
  FTirBadge.Clear;
  // Struck out as well as dimmed: the dimming alone reads as "de-emphasised",
  // which isn't the same claim as "do not act on this number". Only when a
  // value is actually there — a bare '--' with a line through it is noise.
  if haveReading then
    lVal.Font.Style := [fsStrikeOut]
  else
    lVal.Font.Style := [];
  // lVal is alClient with OptimalFill, so it normally scales to the whole form
  // and would run under the card. Turn the fill off for the duration of the
  // outage; fixWarningPanel then sizes the hero to the band above the card,
  // and ApplyFreshDisplayState hands the fill back on recovery.
  lVal.OptimalFill := false;

  // Put the last known value back up as a dimmed hero rather than blanking it:
  // it is still the most recent thing we know, and the card underneath states
  // plainly how old it is. Written from lastDataReading rather than left to
  // whatever happens to be on screen, so a cold boot that lands straight on
  // stale data shows the value too instead of the boot spinner's glyph.
  lVal.Caption := '--';
  if haveReading and (not privacyMode) then
  begin
    stale := lastDataReading;
    if not stale.empty then
    begin
      // Same out-of-scale mapping ProcessCurrentReading applies, so a stale
      // reading past the sensor's limits doesn't come back as a bare number.
      if Assigned(api) and (stale.val > api.limitHI) then
        lVal.Caption := RS_HIGH
      else
      if Assigned(api) and (stale.val < api.limitLO) then
        lVal.Caption := RS_LOW
      else
        lVal.Caption := stale.format(un, BG_MSG_SHORT, BGPrimary);
      lVal.Hint := lVal.Caption;
    end;
  end;

  lArrow.Caption := '';
  // Clearing the caption only silences the glyph. With RotatingArrow on the
  // direction is drawn by a separate vector overlay that no caption change can
  // reach, so it would keep asserting a trend over a struck-out value for the
  // whole outage. ResizeUIElements re-shows it on every resize, and is gated on
  // the same freshness flag so it can't come back behind this.
  if Assigned(FTrendArrow) then
    FTrendArrow.Visible := false;
  // Same claim as the arrow, one step further out: a forecast extrapolated
  // from a trend that has stopped updating. Hide both prediction forms;
  // UpdatePredictionLabel is gated on the same flag so nothing re-arms them
  // until data is fresh again.
  FPredictStrip.Visible := false;
  HidePredictionDots;
  // A dark slate rather than pure black: the stale card has to sit on top of
  // it and still read as a raised surface.
  setColorMode(STALE_BG_COLOR);
  // Dimmed hero — white at ~58% against the stale background (BlendColors'
  // alpha weights the *first* argument). Computed rather than a literal grey
  // so it tracks STALE_BG_COLOR.
  lVal.Font.Color := BlendColors(clWhite, STALE_BG_COLOR, 0.58);

  // setColorMode changed fBG.Color behind the UI-state cache's back. Without
  // invalidating it, a recovery reading that happens to carry the same value,
  // TIR and range color as the one before the outage compares equal on all
  // four fields, ShouldUpdateUI returns false, and UpdateUIColors never runs —
  // leaving this white caption on the restored (non-black) background.
  FLastUIColor := TColor(-1);

  native.badgeTrend := '';
  native.setBadge('--', clBlack, badge_width, badge_font);
  UpdateStatusItem;

  // The float mirrors the main window's value, colours and arrow, but it only
  // ever got them from FinalizeUpdate — which sits on the fresh path, so an
  // always-on-top window kept showing the last reading in its live range colour
  // with a trend arrow beside it for the whole outage, with nothing to say the
  // data had stopped. Everything it mirrors is final by this point: the
  // background, the value caption, the strike-through and the dimmed colour are
  // all set above, so this last call is enough to carry the outage across.
  UpdateFloatingWindow;
end;

procedure TfBG.EnterStaleState(const ErrorMsg: string; const Boot: boolean);
var
  msg: string;
  serverOk: boolean;
begin
  NotifyExtensionsLevel(false);

  // A fetch that came back with readings, just none newer than the threshold,
  // is not a connection problem: the server answered. The usual cause is the
  // phone or receiver not uploading (sensor warm-up, out of Bluetooth range),
  // so say that, in the stale card's neutral tint, instead of pointing the
  // user at their network with a red badge. The same applies when tAgo flips
  // the window between two fetches (ErrorMsg empty, last fetch had data).
  serverOk := (Trim(ErrorMsg) = '') and FLastFetchHadData and (Length(bgs) > 0);
  if serverOk then
  begin
    msg := Format(RS_NO_NEW_READINGS, [FormatDateTime('hh:nn', lastDataReading.date)]);
    FLastConnectionDetail := msg;
    SetConnectionBadge(RS_CONN_NO_NEW_DATA, StaleBadgeColor);
  end
  else
  begin
    msg := RS_NO_BACKEND;
    if Trim(ErrorMsg) <> '' then
    begin
      msg := msg + sLineBreak + ErrorMsg;
      TrndiDLog('Backend error: ' + ErrorMsg);
    end;
    FLastConnectionDetail := msg;
    SetConnectionBadge(ClassifyConnectionStatus(ErrorMsg), RGBToColor(185, 60, 45));
    MaybeOfferRelogin(ErrorMsg);
  end;
  WebPublishStatus;

  // On boot, prefer the dedicated boot-failure message so the user knows
  // it's the first fetch that failed (and not a mid-session outage).
  if Boot then
    showWarningPanel(RS_NO_BOOT_READING, wsCritical, true)
  else
    showWarningPanel(msg, wsCritical, true);

  // No fresh readings means any prior prediction overlay is stale —
  // hide it so the no-data warning isn't visually contradicted by X
  // marks that look like fresh predictions.
  HidePredictionDots;
  FPredictStrip.Visible := false;
  WebPublishPredictions(nil);

  // The history itself is still worth showing, but it has to keep moving:
  // re-place it here (and once a second from tMissed) so the dots slide out
  // of the newest slots as the outage grows, and pick up the faded stale
  // coloring FTrendDataStale just turned on.
  RefreshStaleTrendDots;

  if akMissing in FAlertEngine.EvaluateMissing then
  begin
    native.attention(RS_ATTENTION_MISSING, RS_ATTENTION_MISSING_DESC);
    WebPublishAlert([akMissing], lastDataReading);
    NotifyExtensionsAlert([akMissing], lastDataReading);
  end;
end;

procedure TfBG.CheckFreshnessTick;
begin
  if firstboot or FShuttingDown then
    Exit;
  // Already stale: tMissed owns the card and ApplyFetchedReadings the verdict.
  if FTrendDataStale then
    Exit;
  if Length(bgs) < 1 then
    Exit;
  if IsDataFresh then
    Exit;

  // The threshold passed between two fetches. Without this the window kept
  // a full-colour value and arrow next to "14 min" until the next fetch
  // happened to run — up to the poll interval plus the HTTP timeout later,
  // or indefinitely behind a hung worker.
  TrndiDLog('CheckFreshnessTick: newest reading crossed the freshness threshold between fetches');
  FTrendDataStale := true;
  FLastReadingsHash := 0; // The trace has to repaint faded (see ApplyFetchedReadings)
  ApplyStaleDisplayState;
  EnterStaleState('', false);
end;

function TfBG.StaleBadgeColor: TColor;
var
  opacity: byte;
  layout: TWarnLayout;
begin
  // GetWarnSeverityVisual reads the stage from FStaleStage; make it current
  // first, as showWarningPanel does.
  FStaleStage := CurrentStaleStage;
  GetWarnSeverityVisual(wsCritical, Result, opacity, layout);
end;

function TfBG.NextFetchIntervalMs(const LastReadingTime: TDateTime): int64;
var
  ageMs: int64;
begin
  // Signed on purpose: SecondsBetween is Abs()-based, which turns a future-dated
  // reading (uploader clock ahead of ours) into a large positive "age" and can
  // trip the rapid-poll branch below on a reading that is not overdue at all.
  // Subtracting directly keeps the sign, so a future timestamp falls through to
  // the full-cadence path instead.
  ageMs := Round((Now - LastReadingTime) * MSecsPerDay);

  // A reading is overdue once it is older than the CGM cadence. Backends that
  // can answer "anything new?" cheaply (NS3's /lastModified probe) get a tight
  // retry loop so a late upload lands within seconds instead of waiting out
  // the MIN_REFRESH_INTERVAL_MS clamp below. Past RAPID_POLL_MAX_OVERDUE_MS
  // the outage is a gap (sensor warm-up, phone out of range), not a late
  // upload, and the normal cadence takes back over.
  if (ageMs >= BG_REFRESH) and (ageMs < RAPID_POLL_MAX_OVERDUE_MS) and
    Assigned(api) and api.supportsRapidPolling then
    Exit(RAPID_POLL_INTERVAL_MS);

  Result := min(BG_REFRESH, BG_REFRESH - ageMs);
  Result := max(MIN_REFRESH_INTERVAL_MS, Result);
  Result := Result + REFRESH_RESYNC_BUFFER_MS;
end;

procedure TfBG.SetNextUpdateTimer(const LastReadingTime: TDateTime);
begin
  if firstboot then
    exit;
  tMain.Enabled := false;
  tMain.Interval := NextFetchIntervalMs(LastReadingTime);
  tMain.Enabled := true;
  // TTimer has no "time remaining", so remember when this one is due; the stale
  // card counts down to it.
  FNextFetchAt := IncMilliSecond(Now, tMain.Interval);

  miRefresh.Caption := Format(RS_REFRESH_PLAIN, [TimeToStr(LastReadingTime),
    TimeToStr(FNextFetchAt)]);
  {$if DEFINED(X_MAC) OR DEFINED(X_LINUXBSD)}
  if assigned(upmenu) then
    upMenu.Caption:= miRefresh.Caption;
  {$endif}

  // A fresh reading resets the progress tube — animate the fill down to the
  // new level instead of snapping between two frames (after FNextFetchAt above,
  // so the drain converges on the schedule just programmed).
  StartProgressDrain;
end;

// Calculate time in range
procedure tfBG.CalcRangeTime;
var
  reading: BGReading;
  range,
  ok,
  no,
  below,
  above,
  rangeMinutes,
  spanMinutes: integer;
  cutoffTime: TDateTime;
  ranges: set of trndi.types.BGValLevel;
  meanStr, valueText: string;
  meanSum: double;
  meanCount: integer;
begin
  ok := 0;
  no := 0;
  below := 0;
  if native.GetBoolSetting('range.custom', false) then
    ranges := [BGRange, BGRangeHI, BGRangeLO]
  else
    ranges := [BGRange];

  rangeMinutes := native.GetIntSetting('range.time', 9999);
  cutoffTime := IncMinute(Now, -rangeMinutes);

  // Placeholders are skipped the same way BGMean and PlaceTrendDots skip them.
  // A backend that cleared an unparsable entry (Dexcom does) leaves a reading
  // with a real timestamp but no value, and `level` on such a reading is
  // whatever the zero-initialized array held — ordinal 0, BGRangeHI — so every
  // sensor gap used to be counted as a classified sample and moved the
  // percentage in one direction or the other depending on `range.custom`.
  meanSum := 0;
  meanCount := 0;
  for reading in bgs do
    if (reading.date >= cutoffTime) and (not reading.empty) then
    begin
      if reading.level in ranges then
        Inc(ok)
      else
      begin
        Inc(no);
        if reading.level in [BGLOW, BGRangeLO] then
          Inc(below);
      end;
      meanSum := meanSum + reading.convert(un);
      Inc(meanCount);
    end;

  if (ok + no) > 0 then
  begin
    range := round((ok / (ok + no)) * 100);
    if tir_icon then
      case range of
      100..MaxInt:
        valueText := '👌';
      80..99:
        valueText := '😃';
      50..79:
        valueText := '😶';
      30..49:
        valueText := '😥';
      10..29:
        valueText := '😞';
      else
        valueText := '😓';
      end
    else
      valueText := range.toString + '%';
  end
  else
  begin
    // No readings fell inside the TIR window: show a placeholder rather than a
    // number. -1 marks "nothing to measure" — UpdateUIColors tints good/bad by
    // the badge's Percent, and a stored 0 made an empty window
    // indistinguishable from a genuine, alarming 0% in range.
    range := -1;
    valueText := '--%';
  end;

  // The mean is computed over the same readings the percentage beside it was
  // computed from. It used to come from BGMean(un, -1), which averages the
  // whole fetch window regardless of range.time — so once the window was
  // narrowed the label put a three-hour percentage next to a twenty-four-hour
  // average and presented the pair as one statistic.
  meanStr := '';
  if native.GetBoolSetting('tir.displaymean', false) and (meanCount > 0) then
    meanStr := Format(BG_MSG_SHORT[un], [meanSum / meanCount]);

  // Hovering swaps "in range" for where the rest of the time went, below
  // and above. The three always add up to 100: a side with no readings is
  // 0 and the other takes the remainder; with both, above takes it.
  if range >= 0 then
  begin
    above := no - below;
    if no = 0 then
      below := 0
    else
    if above = 0 then
      below := 100 - range
    else
    if below = 0 then
      above := 100 - range
    else
    begin
      below := round((below / (ok + no)) * 100);
      above := Max(0, 100 - range - below);
    end;
    FTirBadge.HoverCaption := Format(RS_TIR_SPLIT, [below, above]);
  end
  else
    FTirBadge.HoverCaption := '';
  FTirBadge.SetState(range, valueText, meanStr);
  // The hover hint says what the number is a share of: the window is
  // range.time, or as much history as there is when that is shorter — the
  // same cap lTirClick applies.
  if (range >= 0) and (Length(bgs) > 0) then
  begin
    spanMinutes := MinutesBetween(Now, bgs[High(bgs)].date);
    if spanMinutes > rangeMinutes then
      spanMinutes := rangeMinutes;
    FTirBadge.Hint := Format(RS_HINT_TIR, [FormatSpan(spanMinutes)]);
  end
  else
    FTirBadge.Hint := '';
  FTirBadge.Visible := true;
  // The content just changed width; re-measure so the box (and with it the
  // click target and the bar) matches what is drawn.
  LayoutTirBadge;

  // UpdateUIColors turns the percentage into the good/bad tint, but the gate
  // that decides whether to run it sits in FinalizeUpdate — which runs before
  // this procedure, so it can only ever see the previous cycle's percentage.
  // Re-tint here when the number actually moved, otherwise a crossing of
  // good_tir or bad_tir would not reach the label until the reading after next.
  if IntToStr(FTirBadge.Percent) <> FLastTirHint then
  begin
    UpdateUIColors;
    FLastTirHint := IntToStr(FTirBadge.Percent);
  end;
end;

function TfBG.updateReading(boot: boolean = false): boolean;
var
  force: boolean;
begin
  {$ifdef DEBUG}
  if debug_load_text then
    lVal.Caption := '<Updating>';
  {$endif}
  SetAgoText('⟳' + FAgoBadge.Caption, FAgoBadge.RangeCaption);

  native.start;
  lastup := 0;

  if not tAgo.Enabled then
    SetAgoText(RS_UNKNOWN_TIME, '');

  // Refresh while the boot Connect is counting down to its next attempt:
  // run that attempt now instead of dropping the request at the boot gate
  // in RequestAsyncFetch. The boot-fetch timer it arms calls back in here
  // with boot = true.
  if (not boot) and FBootRetryPending then
  begin
    RetryBootNow;
    Exit(false);
  end;

  // The fetch now runs on TGlucoseFetchThread. The post-fetch UI flow
  // (ApplyFetchedReadings → ProcessCurrentReading → FinalizeReadingUpdate)
  // is dispatched via Synchronize when the worker completes.
  //
  // Only consume FForceRefresh once a fresh worker is actually created — if
  // RequestAsyncFetch drops the request (api unavailable, fetch in flight),
  // the force intent must survive so the next attempt honours it.
  force := FForceRefresh;
  Result := RequestAsyncFetch(boot, force);
  if Result and force then
    FForceRefresh := false;
end;

procedure TfBG.FinalizeUpdate;
begin
  lastup := Now;

  // The drawn title bar renders the form caption itself; repaint it here so
  // the caption stays current even when the bar's colors did not change (the
  // color sink only fires from the SetTitleColor paths).
  if Assigned(FTitleBar) then
    FTitleBar.RefreshTitle;

  if privacyMode then
  begin
    lval.Caption := privacyIcon(lastReading.level);
    lVal.hint := lval.Caption;
  end;

  tAgo.Enabled := true;
  tAgo.OnTimer(self);
  if Assigned(pbNextProgress) and pbNextProgress.Visible then
    tProgress.Enabled := true;
  // Defer the relayout — the synchronous Self.OnResize(lVal) chain runs
  // tResizeTimer (hide/resize/show across every trend dot + AdjustGraph's
  // forced Update), which is hundreds of ms on boot and freezes the
  // message loop. Queuing it as an async call hands control back to the
  // loop so lVal/lArrow/lDiff paint the new value first; the dot/graph
  // layout follows on the next message-loop iteration.
  Application.QueueAsyncCall(@DeferredPostFetchResize, 0);

  UpdateFloatingWindow;

  UpdatePredictionLabel;

  if ShouldUpdateUI(fBG.Color, lVal.Caption, FTirBadge.Caption, IntToStr(FTirBadge.Percent)) then
  begin
    UpdateUIColors;
    CacheUIState(fBG.Color, lVal.Caption, FTirBadge.Caption, IntToStr(FTirBadge.Percent));
  end;
  // The change can move from steady to fast while the value, colour and TIR
  // that gate UpdateUIColors all stay put, so its tint is refreshed on every
  // reading regardless. Cheap: the caption just changed, so it repaints anyway.
  lDiff.Font.Color := DiffLabelColor;

  // Optional trend arrow next to the reading (Windows taskbar icon /
  // macOS dock badge)
  if native.GetBoolSetting('badge.trend', true) then
    native.badgeTrend := lastReading.trend.Img
  else
    native.badgeTrend := '';
  // FBgTarget, not fBG.Color: a fade may have just started, and nothing
  // refreshes the badge when it lands.
  native.setBadge(lVal.Caption, FBgTarget
    {$ifdef lclwin32}
    ,badge_width,badge_font
    {$endif}
    );
  UpdateStatusItem;
  native.WriteCurrentIndicatorCache(lVal.Caption, lastReading.date,
    native.GetIntSetting('system.fresh_threshold', DATA_FRESHNESS_THRESHOLD_MINUTES));
  native.done;

  if privacyMode then
    DOT_ADJUST := randomrange(-3, 3) / 10;
end;

procedure TfBG.UpdatePredictionLabel;
var
  predictionHorizon: integer;
begin
  if FShuttingDown then
  begin
    FPredictStrip.Visible := false;
    Exit;
  end;

  if not Assigned(api) then
  begin
    FPredictStrip.Visible := false;
    Exit;
  end;

  if not PredictGlucoseReading then
  begin
    FPredictStrip.Visible := false;
    HidePredictionDots;
    // Drop the forecast the web API still holds from before the switch, so
    // /events subscribers stop seeing it and /predict has nothing stale to
    // serve if predictions are switched back on before the next one is ready.
    WebPublishPredictions(nil);
    Exit;
  end;

  // Fetches can keep succeeding while the sensor itself has gone quiet; the
  // cached forecast still matches lastReading then and would keep rendering —
  // a prediction extrapolated from a trend the UI has already struck out as
  // stale. ApplyStaleDisplayState hides the marks at the moment of the flip;
  // this gate keeps the periodic label refresh from putting them back.
  if FTrendDataStale then
  begin
    FPredictStrip.Visible := false;
    HidePredictionDots;
    Exit;
  end;

  // In dot mode the prediction is drawn as hollow dots on the trend, so the
  // text strip stays hidden; the prediction fetch still runs below to feed it.
  FPredictStrip.Visible := not PredictionDotsActive;

  if (Length(PredictionCache) > 0) and (PredictionLastReadingTime = lastReading.date) then
  begin
    RenderPredictionCache(PredictionCache);
    Exit;
  end;

  if Assigned(FPredictionThread) then
  begin
    if not FPredictionThread.Finished then
      Exit;
    SafeThreadJoin(FPredictionThread);
    FreeAndNil(FPredictionThread);
  end;
  // Same gate as the fetches: no new worker on a backend that is still
  // connecting or that ReconnectApi is about to free.
  if FBootConnectPending then
    Exit;
  predictionHorizon := native.GetIntSetting('predictions.future_limit', DEFAULT_PREDICTION_FUTURE_LIMIT);
  FPredictionThread := TPredictionThread.Create(Self, predictionHorizon);
  FPredictStrip.Message := RS_PREDICTIONS_UNAVAILABLE;
end;

procedure TfBG.MatchPredictionHorizons(const bgr: BGResults; anchor: TDateTime;
  minMinutes: integer; out c5, c10, c15, cTarget: integer);
var
  i, m, d5, d10, d15, dTarget, targetMinutes: integer;
begin
  c5 := -1; c10 := -1; c15 := -1; cTarget := -1;
  d5 := MaxInt; d10 := MaxInt; d15 := MaxInt; dTarget := MaxInt;
  targetMinutes := PredictShortMinutes;

  for i := 0 to High(bgr) do
  begin
    // Signed minutes from the anchor: negative = already passed. MinutesBetween
    // is Abs()-based, so with a Now anchor a stale past prediction would
    // otherwise win "closest to N" against a real future one.
    m := Round((bgr[i].date - anchor) * MinsPerDay);
    if m < minMinutes then
      Continue;

    if Abs(m - 5) < d5 then
    begin
      d5 := Abs(m - 5);
      c5 := i;
    end;

    if Abs(m - 10) < d10 then
    begin
      d10 := Abs(m - 10);
      c10 := i;
    end;

    if Abs(m - 15) < d15 then
    begin
      d15 := Abs(m - 15);
      c15 := i;
    end;

    if Abs(m - targetMinutes) < dTarget then
    begin
      dTarget := Abs(m - targetMinutes);
      cTarget := i;
    end;
  end;

  // Each horizon picks its own nearest prediction above, then a slot that
  // landed on an entry an earlier slot already shows is dropped. The exclusions
  // used to sit inside the scan instead, where they bound an index the moment
  // an earlier slot held it — so a later slot could never see that entry again
  // even when it was the exact match. Predictions are spaced by the source
  // data's average interval, not a fixed five minutes, so this was reachable in
  // practice: on a 7.5-minute cadence the entry 15 minutes out was claimed by
  // the 10-minute slot in the same iteration it became eligible, and the
  // 15-minute slot rendered '?' with its exact match sitting right there.
  if c10 = c5 then
    c10 := -1;
  if (c15 = c5) or (c15 = c10) then
    c15 := -1;
end;

procedure TfBG.RenderPredictionCache(const bgr: BGResults);
var
  closest5, closest10, closest15, closestTarget: integer;
begin
  if not Assigned(api) then
    Exit;

  if not PredictGlucoseReading then
    Exit;

  WebPublishPredictions(bgr);

  // Dot view: render the 5/10/15-minute predictions as hollow dots continuing
  // the trend to the right, and keep the text strip hidden.
  if PredictionDotsActive then
  begin
    MatchPredictionHorizons(bgr, lastReading.date, 2,
      closest5, closest10, closest15, closestTarget);
    if (closest5 < 0) and (closest10 < 0) and (closest15 < 0) then
    begin
      FPredictStrip.Visible := false;
      HidePredictionDots;
      Exit;
    end;
    RenderPredictionDots(bgr, closest5, closest10, closest15);
    Exit;
  end;

  // Text view. The countdown headers start out measured from the reading the
  // forecast extends; the clock tick (UpdatePredictionTimes) re-measures them
  // from Now so they count down between readings.
  RenderPredictionText(bgr, lastReading.date, 2);
end;

procedure TfBG.RenderPredictionText(const bgr: BGResults; anchor: TDateTime;
  minMinutes: integer);
const
  // Text needs more separation from the window colour than a dot does: a
  // predicted low drawn in the low range's red on the red low background
  // would otherwise vanish exactly when it matters.
  PREDICT_TEXT_CONTRAST = 4.5;
var
  closest5, closest10, closest15, closestTarget: integer;
  cells: TPredictionCells;
  lastReadingValue: glucose;
  highContrast: boolean;

  // The simplified three-arrow set collapses every rising trend to ↗ and every
  // falling one to ↘, as short mode did in the label.
  function Glyph(trend: BGTrend; fullSet: boolean): string;
  begin
    if fullSet then
      Exit(BG_TREND_ARROWS_UTF[trend]);
    case trend of
    TdDoubleUp, TdSingleUp, TdFortyFiveUp:
      Result := '↗';
    TdFlat:
      Result := '→';
    TdFortyFiveDown, TdSingleDown, TdDoubleDown:
      Result := '↘';
    else
      Result := '?';
    end;
  end;

  // One cell for the prediction at `idx`, or an empty cell labelled with
  // `horizon` when no prediction matched it. The arrow is always drawn; the
  // countdown header and the reading itself are short-mode options.
  function MakeCell(idx, horizon: integer;
    withHeader, withValue, fullSet: boolean): TPredictionCell;
  var
    trend: BGTrend;
    minutes: integer;
  begin
    Result.Valid := (idx >= 0) and (idx <= High(bgr));
    Result.Header := '';
    Result.Arrow := '';
    Result.Value := '';
    Result.Color := FPredictStrip.TextColor;

    minutes := horizon;
    if Result.Valid then
      minutes := Max(0, Round((bgr[idx].date - anchor) * MinsPerDay));
    if withHeader then
      Result.Header := Format(RS_PREDICT_HEADER, [minutes]);
    if not Result.Valid then
      Exit;

    trend := CalculateTrendFromDelta(bgr[idx].convert(mgdl) - lastReadingValue);
    Result.Arrow := Glyph(trend, fullSet);
    // Same per-unit precision as every other value on screen: mg/dL prints
    // as "142", never "142.0".
    if withValue then
      Result.Value := SysUtils.Format(BG_MSG_SHORT[un], [bgr[idx].convert(un)]);
    // Coloured by the range the prediction lands in, lifted until it reads
    // against the current window colour. High contrast is an accessibility
    // mode whose whole point is the plain text colour, so it keeps that.
    if not highContrast then
      Result.Color := EnsureContrast(DetermineColorForReading(bgr[idx]),
        fBG.Color, PREDICT_TEXT_CONTRAST);
  end;

begin
  if not Assigned(api) then
    Exit;

  if not PredictGlucoseReading then
    Exit;

  // Remembered so UpdateUIColors can rebuild the same cells against a new
  // window colour without moving the countdown.
  FPredictAnchor := anchor;
  FPredictAnchorMin := minMinutes;

  lastReadingValue := lastReading.convert(mgdl);
  highContrast := native.GetBoolSetting('main.high_contrast', false);
  MatchPredictionHorizons(bgr, anchor, minMinutes,
    closest5, closest10, closest15, closestTarget);

  if (closest5 < 0) and (closest10 < 0) and (closest15 < 0) then
  begin
    FPredictStrip.Visible := false;
    HidePredictionDots;
    Exit;
  end;

  if api.stablePrediction and not PredictShortMode then
  begin
    FPredictStrip.Message := RS_PREDICTIONS_STABLE;
    Exit;
  end;

  if PredictShortMode then
  begin
    SetLength(cells, 1);
    cells[0] := MakeCell(closestTarget, PredictShortMinutes,
      PredictShortShowValue, PredictShortShowValue, PredictShortFullArrows);
  end
  else
  begin
    SetLength(cells, 3);
    cells[0] := MakeCell(closest5, 5, true, true, true);
    cells[1] := MakeCell(closest10, 10, true, true, true);
    cells[2] := MakeCell(closest15, 15, true, true, true);
  end;
  FPredictStrip.SetCells(cells);
end;

procedure TfBG.RenderPredictionDots(const bgr: BGResults;
  Closest5, Closest10, Closest15: integer);

  procedure ApplyDot(Slot, Idx: integer);
  begin
    if (Slot < 0) or (Slot > High(PredictionSlots)) then
      Exit;

    if (Idx >= 0) and (Idx <= High(bgr)) then
      with PredictionSlots[Slot] do
      begin
        kind := dkPredict;
        value := bgr[Idx].convert(mmol);
        // Hover shows this in a value ring (PaintHoverDot), the forecast's
        // counterpart to the history dots' disc; clicking still shows the
        // confidence.
        text := bgr[Idx].format(un, BG_MSG_SHORT, BGPrimary);
        // The predicted time, so the right-click menu can show it.
        time := bgr[Idx].date;
        ident := DetermineColorForReading(bgr[Idx]);
        // A forecast at or below the low threshold gets full visual weight
        // when painted (no confidence/horizon fade), so an incoming low
        // stands out.
        lowPredict := Assigned(api) and (bgr[Idx].val <= api.cgmLo);
      end
    else
    begin
      PredictionSlots[Slot].kind := dkEmpty;
      PredictionSlots[Slot].text := '';
      PredictionSlots[Slot].lowPredict := false;
    end;
  end;

begin
  FPredictStrip.Visible := false;

  ApplyDot(0, Closest5);
  ApplyDot(1, Closest10);
  ApplyDot(2, Closest15);

  // Re-run the shared layout so the new prediction slots land in their
  // trailing columns on the same value axis as the history dots.
  UpdateTrendDots;
end;

procedure TfBG.FinalizeUIUpdate;
begin
  UpdateUIBasedOnGlucose;
  FinalizeUpdate;
  CalcRangeTime;
end;

procedure TfBG.UpdateFloatingWindow;
begin
  if Assigned(fFloat) then
  begin
    fFloat.Color := fBg.Color;
    // Same gradient as the main window: BackdropColorAt at the bottom edge is
    // the fully darkened tone, or the flat colour in high-contrast mode.
    fFloat.SetBackdrop(BackdropColorAt(ClientHeight, false));
    fFloat.lVal.Caption := lval.Caption;
    fFloat.lVal.Visible := true;
    // Carries the stale strike-through. The float has no room for a status
    // card, so the struck-out value is most of what says "do not act on this".
    // Mirrored rather than set from the freshness flag so the fresh path clears
    // it by the same route.
    fFloat.lVal.Font.Style := lVal.Font.Style;
    // Same faces as the main window (font.val / font.arrow, and the arrow
    // face the platform picked), and the same equal-width digit cells, so the
    // float reads as the same instrument and its number does not reflow as
    // it ticks. Guarded like the main window's own write: TabularDigits only
    // exists on the utabularlabel interposer.
    fFloat.lVal.Font.Name := lVal.Font.Name;
    fFloat.lArrow.Font.Name := lArrow.Font.Name;
    if (lVal is TLabel) and (fFloat.lVal is TLabel) then
      fFloat.lVal.TabularDigits := lVal.TabularDigits;
    fFloat.lArrow.Caption := lArrow.Caption;
    fFloat.lArrow.Visible := fFloat.lArrow.Caption <> '';
    // The fixed black/white font choice is a preference about the *live* look,
    // made against a range colour. It does not survive the switch to
    // STALE_BG_COLOR — black on near-black leaves the value barely readable, and
    // an unreadable value is worse than an overridden preference. So while data
    // is stale take the main window's computed dimmed tone regardless, which is
    // derived from the stale background and therefore always legible on it.
    if fFloat.miFontMain.Checked or FTrendDataStale then
      fFloat.SetTextColor(lVal.Font.Color);
    // The delta with its sign: the float has no chevron to carry the
    // direction. Its tint follows the main window's only while the float's
    // text does; a fixed black/white choice keeps the delta in that colour.
    if fFloat.miFontMain.Checked or FTrendDataStale then
      fFloat.SetDelta(FDiffText, DiffLabelColor)
    else
      fFloat.SetDelta(FDiffText, clNone);
    fFloat.pnMultiUser.Visible := userColorBar;
    if fFloat.pnMultiUser.Visible then
      fFloat.pnMultiUser.Color := pnMultiUser.Color;
    fFloat.FormResize(fFloat);

    // Mirror the rotating trend arrow (uses the angle cached by UpdateTrendArrow).
    // Suppressed while data is stale for the same reason the main window's is:
    // the cached angle describes a reading that is no longer current, and the
    // float is small enough that an arrow is most of what you read off it.
    fFloat.SetTrendArrow(RotatingArrow and (not FTrendDataStale),
      FLastArrowAngle, fFloat.lArrow.Font.Color);

    // The float's progress strip lives and dies with the main bar: tProgress
    // (which feeds it) only runs while the bar shows, so clear the strip here
    // when the feature is off rather than leaving a frozen fill behind.
    if not (Assigned(pbNextProgress) and pbNextProgress.Visible) then
      fFloat.SetNextProgress(false, 0, clNone);
  end;
end;

function TfBG.IsSensorFaultSuspected(const Readings: array of BGReading): boolean;
const
  REQUIRED_CHANGES = 4;
  SIGNIFICANT_DELTA_MGDL = 54;
var
  i: integer;
  samplesChecked: integer;
  deltaAbs: double;
  currVal, prevVal: double;
  gapMin: integer;
begin
  Result := false;

  if Length(Readings) < (REQUIRED_CHANGES + 1) then
    Exit;

  samplesChecked := 0;
  for i := 0 to REQUIRED_CHANGES - 1 do
  begin
    if Readings[i].empty or Readings[i + 1].empty then
      Exit;

    gapMin := Abs(MinutesBetween(Readings[i].date, Readings[i + 1].date));
    if gapMin > (INTERVAL_MINUTES * DELTA_MAX) then
      Exit;

    currVal := Readings[i].convert(mgdl);
    prevVal := Readings[i + 1].convert(mgdl);
    deltaAbs := Abs(currVal - prevVal);

    if deltaAbs < SIGNIFICANT_DELTA_MGDL then
      Exit;

    Inc(samplesChecked);
  end;

  Result := samplesChecked = REQUIRED_CHANGES;
end;

procedure TfBG.UpdateUIBasedOnGlucose;
var
  reading: BGReading;
  txt: string;
  sensorFault: boolean;
  fired: TAlertKindSet;
begin
  txt := '';

  if api = nil then
    Exit;

  // Same "newest reading with a value" rule ProcessCurrentReading follows, so
  // the alert engine judges the value the screen is showing.
  reading := lastDataReading;

  // Both the alert engine and the threshold routing below take `reading` at
  // face value, so neither may ever see a placeholder. With bgs empty (or every
  // entry cleared) lastDataReading falls back to the BG_NO_VAL sentinel (-904),
  // which is far below any low threshold, so EvaluateLevel
  // enters the urgent-low band and - with the default zero min-duration -
  // fires a critical hypo alert, media pause and Chroma red for a reading that
  // does not exist. The fetch pipeline bails out before this (a placeholder is
  // never fresh enough to get here), but ApplySettingsInstantly calls this
  // directly, so a settings save while the first fetch is still failing used
  // to raise a false urgent low.
  if reading.empty then
    Exit;

  // Stale data must not be re-evaluated as if it had just arrived. Once the
  // engine's ReAlert window has passed, re-running it on an hours-old value
  // re-fires the alarm for that value, and the handlers below repaint the
  // window in a live range colour over ApplyStaleDisplayState's presentation.
  // The fetch pipeline stops short of here whenever the data is not fresh; the
  // direct callers have to honour the same rule.
  if FTrendDataStale then
    Exit;

  // One evaluation per update, made BEFORE the threshold routing below. The
  // engine tracks violations across its hysteresis band, so a reading that
  // slipped a hair back inside range must still reach it — routing such a
  // reading straight to the "normal" handler used to reset the engine and
  // defeat both the hysteresis and the min-duration settings (a BG bouncing
  // on the high threshold restarted its persistence clock on every dip and
  // could never fire). The exact thresholds still pick the display color.
  fired := FAlertEngine.EvaluateLevel(reading.val);
  WebPublishAlert(fired, reading);
  NotifyExtensionsAlert(fired, reading);

  if reading.val >= api.cgmHi then
    HandleHighGlucose(reading, fired)
  else
  if reading.val <= api.cgmLo then
    HandleLowGlucose(reading, fired)
  else
    HandleNormalGlucose(reading, fired);

  sensorFault := IsSensorFaultSuspected(bgs);
  if sensorFault then
  begin
    if akSensorFault in FAlertEngine.EvaluateSensorFault then
    begin
      native.attention(RS_ATTENTION_SENSOR_FAULT, RS_ATTENTION_SENSOR_FAULT_DESC);
      WebPublishAlert([akSensorFault], reading);
      NotifyExtensionsAlert([akSensorFault], reading);
    end;
  end
  else
    FAlertEngine.ResetSensorFault;

  if pnWarning.Visible then
    Exit;

  pnOffReading.Visible := native.GetBoolSetting('ux.off_bar', false);
  case reading.level of
  trndi.types.BGHigh:
    txt := RS_HIGH;
  trndi.types.BGLOW:
    txt := RS_LOW;
  trndi.types.BGRange:
  begin
    txt := '';
    pnOffReading.Visible := false;
  end;
  trndi.types.BGRangeHI:
    txt := RS_OFF_HI;
  trndi.types.BGRangeLO:
    txt := RS_OFF_LO;
  end;

  pnOffReading.Caption := txt;

  pnOffReading.color := GetAdjustedColorForBackground(fBG.Color, fBG.Color);
  pnOffReading.font.color := GetTextColorForBackground(pnOffReading.Color, 0, 0.7);
end;

procedure TfBG.RaiseHighLevelAlert;
var
  url: string;
  defaultAction: string;
begin
  if native.getBoolSetting('alerts.notice.hilo', true) then
    native.attention(ifthen(multi, multinick, RS_WARN_BG_HI_TITLE),
      Format(RS_WARN_BG_HI, [lVal.Caption]));

  if native.GetBoolSetting('media.pause') then
    actOnMediaController(mcaPause);

  if native.TryGetSetting('media.url_high', url) then
    actOnMediaController(mcaURL, url);

  if native.TryGetSetting('url_remote.url_high', url) then
    native.getURL(url, url);

  if assigned(native) and assigned(chroma) then
    if native.GetBoolSetting('razer.enabled', false) and chroma.Initialized then
    begin
      {$ifdef Windows}
      defaultAction := 'static';
      {$else}
      defaultAction := 'breath';
      {$endif}
      ApplyChromaAlertAction('razer.high.action', defaultAction, clRazerRed);
    end;
end;

procedure TfBG.RaiseLowLevelAlert;
var
  url: string;
  defaultAction: string;
begin
  // Critical: a hypo is the one reading the user has to act on straight away,
  // so the notice asks to be shown through Do Not Disturb and to stay up
  // until it is dismissed. Platforms without an urgency concept ignore it.
  if native.getBoolSetting('alerts.notice.hilo', true) then
    native.attention(ifthen(multi, multinick, RS_WARN_BG_LO_TITLE),
      Format(RS_WARN_BG_LO, [lVal.Caption]), tnuCritical);

  if native.GetBoolSetting('media.pause') then
    actOnMediaController(mcaPause);

  if native.TryGetSetting('media.url_low', url) then
    actOnMediaController(mcaURL, url);

  if native.TryGetSetting('url_remote.url_low', url) then
    native.getURL(url, url);

  if assigned(native) and assigned(chroma) then
    if native.GetBoolSetting('razer.enabled', false) and chroma.Initialized then
    begin
      {$ifdef Windows}
      defaultAction := 'static';
      {$else}
      defaultAction := 'breath';
      {$endif}
      ApplyChromaAlertAction('razer.low.action', defaultAction, clRazerBlue);
    end;
end;

procedure TfBG.HandleHighGlucose(const reading: BGReading; const fired: TAlertKindSet);
begin
  setColorMode(bg_color_hi);
  native.withdrawAttention;

  if akHigh in fired then
    RaiseHighLevelAlert;
end;

procedure TfBG.HandleLowGlucose(const reading: BGReading; const fired: TAlertKindSet);
begin
  SetColorMode(bg_color_lo);

  if (fired * [akLow, akUrgentLow]) <> [] then
    RaiseLowLevelAlert;
end;

procedure TfBG.HandleNormalGlucose(const reading: BGReading; const fired: TAlertKindSet);
var
  formattedReading, url: string;
  parsedInt: integer;
  parsedFloat: single;
  go: boolean = false;
begin
  SetColorMode(bg_color_ok);
  // The hypo is over: take its notice down (it does not expire by itself).
  native.withdrawAttention;

  // The engine has already been evaluated for this reading (see
  // UpdateUIBasedOnGlucose): an in-range value outside every hysteresis band
  // cleared the level rules there, while one still inside a band kept its
  // violation alive. The engine no longer fires on an in-band reading, so
  // `fired` is normally empty here; this remains as a safety net in case the
  // engine's threshold and api.cgmHi/cgmLo ever drift apart (a verdict that
  // was fired must not be swallowed, or it is lost to the re-alert gate).
  if akHigh in fired then
    RaiseHighLevelAlert;
  if (fired * [akLow, akUrgentLow]) <> [] then
    RaiseLowLevelAlert;

  if un = mmol then
  begin
    formattedReading := reading.format(mmol, BG_MSG_SHORT, BGPrimary);
    if (TryStrToFloat(formattedReading, parsedFloat, native.locale)) and (parsedFloat = 5.5) then
      go := true
    else
      perfectTriggered := false;
  end
  else
  begin
    formattedReading := reading.format(mgdl, BG_MSG_SHORT, BGPrimary);
    if (TryStrToInt(formattedReading, parsedInt)) and (parsedInt = 100) then
      go := true
    else
      perfectTriggered := false;
  end;

  if go and (not perfectTriggered) then
  begin
    perfectTriggered := true;

    if native.TryGetSetting('media.url_perfect', url) then
      actOnMediaController(mcaURL, url);

    if native.TryGetSetting('url_remote.url_perfect', url) then
      native.getURL(url, url);
  end;

  // Skip the all-clear green when a level alert fired on this very reading —
  // it would immediately overwrite the alert's own Chroma effect.
  if (fired * ALERT_KIND_LEVEL) = [] then
    if assigned(native) and assigned(chroma) then
      if chroma.Initialized and native.GetBoolSetting('razer.enabled', false) and native.GetBoolSetting('razer.normal', false) then
        Chroma.SetStaticAll(clRazerGreen);

  UpdateOffRangePanel(reading.val);
end;

{------------------------------------------------------------------------------
  ApplyFetchedReadings
  --------------------
  Main-thread half of a fetch: takes the readings returned by the network call
  (whether the call happened inline or on a TGlucoseFetchThread worker) and
  runs all of the side-effecting bookkeeping — cache reconciliation, override
  settings, warning panel, alert engine, dot placement.

  Returning False here means "no usable data to render"; the caller (sync
  flow or worker-thread ApplyResult) should skip ProcessCurrentReading /
  FinalizeReadingUpdate and let the warning panel + periodic timer drive
  the next attempt.
 ------------------------------------------------------------------------------}
function TfBG.ApplyFetchedReadings(const Readings: BGResults;
const ErrorMsg: string; Boot: boolean): boolean;
var
  i: integer;
  firstUsable: integer;
  hasData: boolean;
  fresh: boolean;
begin
  Result := false;

  // A result set where every reading is a cleared placeholder (no value, no
  // timestamp) is a failed fetch in disguise — e.g. a backend that mapped an
  // error payload into readings. Treat it as empty so it can't masquerade as
  // fresh data or displace the cached last-good readings below.
  hasData := false;
  for i := 0 to High(Readings) do
    if not Readings[i].empty then
    begin
      hasData := true;
      Break;
    end;

  // Copy worker output into the main-thread bgs slot, dropping any leading
  // entries that carry neither a value nor a timestamp. An item the backend
  // could not parse at all is cleared before it is ever dated (Dexcom's newer
  // driver does exactly this), and such an entry cannot be placed on the time
  // axis or rendered anywhere — it only displaces the reading the pipeline
  // treats as current. Entries that are empty but dated are kept: those are
  // genuine gaps and the trend row is entitled to show them in their own slot.
  firstUsable := 0;
  while (firstUsable <= High(Readings)) and Readings[firstUsable].empty
    and (Readings[firstUsable].date = 0) do
    Inc(firstUsable);

  if hasData and (firstUsable <= High(Readings)) then
  begin
    SetLength(bgs, Length(Readings) - firstUsable);
    Move(Readings[firstUsable], bgs[0], Length(bgs) * SizeOf(BGReading));
  end
  else
    SetLength(bgs, 0);

  // Cache the freshness signal on the API so `api.active` answers without I/O.
  if Assigned(api) then
    api.noteReadings(Readings);

  FLastAPICall := Now;

  if (Length(bgs) < 1) and FCachedReadingsValid then
  begin
    FLastFetchHadData := false;
    EnterCriticalSection(FReadingsLock);
    try
      if FCachedReadingsValid and (Length(FCachedReadings) > 0) then
      begin
        SetLength(bgs, Length(FCachedReadings));
        Move(FCachedReadings[0], bgs[0], Length(FCachedReadings) * SizeOf(BGReading));
      end;
    finally
      LeaveCriticalSection(FReadingsLock);
    end;
    TrndiDLog('ApplyFetchedReadings: API returned no data, using cached readings');
    FLastConnectionDetail := Trim(ErrorMsg);
    if FLastConnectionDetail = '' then
      FLastConnectionDetail := RS_NO_BACKEND;
    SetConnectionBadge(ClassifyConnectionStatus(ErrorMsg), RGBToColor(185, 60, 45));
    MaybeOfferRelogin(ErrorMsg);
    tPing.Enabled := true;
    tPingTimer(nil);
  end
  else
  if Length(bgs) > 0 then
  begin
    FLastFetchHadData := true;
    EnterCriticalSection(FReadingsLock);
    try
      SetLength(FCachedReadings, Length(bgs));
      Move(bgs[0], FCachedReadings[0], Length(bgs) * SizeOf(BGReading));
      FCachedReadingsValid := true;
    finally
      LeaveCriticalSection(FReadingsLock);
    end;
    tPing.Enabled := false;
    FLastConnectionDetail := '';
    SetConnectionBadge(RS_CONN_OK, RGBToColor(60, 150, 90));
  end;

  if Assigned(api) then
  begin
    if native.GetBoolSetting('override.enabled') then
    begin
      api.cgmLo := native.GetIntSetting('override.lo', api.cgmLo);
      api.cgmHi := native.GetIntSetting('override.hi', api.cgmHi);
    end;
    if native.GetBoolSetting('override.range') then
    begin
      api.cgmRangeLo := native.GetIntSetting('override.rangelo', api.cgmRangeLo);
      api.cgmRangeHi := native.GetIntSetting('override.rangehi', api.cgmRangeHi);
    end;
  end;

  hideWarningPanel;

  // An empty result set is never usable, even during firstboot (where
  // IsDataFresh reports fresh so the unconfigured Setup screen is left alone).
  fresh := (Length(bgs) > 0) and IsDataFresh;

  // Freshness tints the trend dots (DetermineColorForReading fades them once
  // this flag is up), so a flip has to force PlaceTrendDots to reprocess even
  // when neither the readings nor the slot grid moved — same FLastReadingsHash
  // reset ApplyTrendDotCount uses. Without it the trace keeps its live colors
  // until the next INTERVAL_MINUTES boundary happens to roll over.
  if FTrendDataStale <> (not fresh) then
  begin
    FTrendDataStale := not fresh;
    FLastReadingsHash := 0;
  end;

  if fresh then
    ApplyFreshDisplayState
  else
    ApplyStaleDisplayState;

  // The web API's /events subscribers learn about every fresh reading here.
  // The stale branch below publishes its status once the connection detail
  // is known. Same "newest reading with a value" rule the hero value and the
  // alert engine follow: a backend that could not parse an item clears it but
  // keeps its slot, so publishing bgs[0] would serialize the placeholder as
  // BG_NO_VAL instead of the value the screen is showing.
  if fresh then
  begin
    WebPublishReading(lastDataReading);
    WebPublishStatus;
  end;

  // Extensions learn about staleness here rather than from
  // FinalizeReadingUpdate. The caller skips that procedure whenever this one
  // returns false — which is every non-fresh fetch — so its 'stale' broadcast
  // was unreachable, and an extension mirroring the level (a smart lamp) kept
  // asserting the last live one, hypo red included, for the whole outage. The
  // fresh side stays where it is: it needs the classification that the rest of
  // this function still has to do.
  if not fresh then
  begin
    EnterStaleState(ErrorMsg, Boot);
    Exit;
  end;

  FAlertEngine.ResetMissing;

  // Pump housekeeping rides along with the readings the fetch just cached.
  CheckPumpReservoir;
  CheckSensorExpiry;
  CheckPumpBattery;

  TrndiDLog(Format('ApplyFetchedReadings: Got %d readings', [Length(bgs)]));

  PlaceTrendDots(bgs);
  // Show the new placement right away; FinalizeUpdate's deferred resize will
  // still run the full pass once the labels have settled.
  UpdateTrendDots;
  Result := true;
end;

{------------------------------------------------------------------------------
  RequestAsyncFetch
  -----------------
  Spawn a TGlucoseFetchThread to call api.getReadings off the main thread.
  Drops the request if a fetch is already in flight (caller can rely on the
  in-flight one to complete shortly). On success, the worker's ApplyResult
  Synchronizes back into ApplyFetchedReadings + ProcessCurrentReading +
  FinalizeReadingUpdate.

  Boot   — preserves the two-attempt fast retry that used to live in
           FormCreate's blocking path, and routes the failure to the
           boot-specific warning panel.
  Force  — passed to api.getReadings as `noCache`. HTTP-based backends
           (Nightscout v1/v3, xDrip) append a cache-busting `_=<unix>` query
           param so intermediaries and client-side HTTP caches don't serve a
           stale response; POST-based backends (Dexcom, Tandem) and synthetic
           debug backends ignore it. Also surfaces as "(Forced)" in the
           debug-info dialog title.
 ------------------------------------------------------------------------------}
function TfBG.RequestAsyncFetch(Boot: boolean; Force: boolean): boolean;
begin
  Result := false;

  if FShuttingDown then
    Exit;

  if api = nil then
    Exit;

  // Until the boot worker's Connect has succeeded only the boot fetch itself
  // may use the backend: a periodic tick landing while the connect-failure
  // Settings dialog is up would otherwise fetch against a backend that never
  // connected, or against one that is about to be replaced.
  if FBootConnectPending and (not Boot) then
  begin
    TrndiDLog('RequestAsyncFetch: dropped — boot connect still pending');
    Exit;
  end;

  if FApiCallInFlight then
  begin
    TrndiDLog('RequestAsyncFetch: dropped — api call already in flight');
    // A request is already pending (could be glucose OR history); return
    // False so the caller knows no new worker was created and can preserve
    // one-shot state (e.g. FForceRefresh) for the next attempt.
    Exit;
  end;

  // The prediction worker talks to the same api object but runs outside
  // FApiCallInFlight — it is spawned from the glucose worker's ApplyResult,
  // while that fetch still holds the flag, so it can never take it. Starting
  // a new worker while it is live would put two HTTP conversations - and
  // their api.lastErr - on one TrndiAPI instance.
  if Assigned(FPredictionThread) and (not FPredictionThread.Finished) then
  begin
    TrndiDLog('RequestAsyncFetch: dropped — prediction call in flight');
    Exit;
  end;

  // Second guard: ApplyResult clears FApiCallInFlight from inside Synchronize,
  // which returns before the worker's Execute has finished unwinding. In that
  // brief window FGlucoseFetchThread.Finished is still false even though
  // FApiCallInFlight is false — without this check the assignment below would
  // overwrite a still-running thread reference and leak it. Drop the request;
  // the next periodic/menu trigger will pick it up once Finished is true.
  if Assigned(FGlucoseFetchThread) and (not FGlucoseFetchThread.Finished) then
  begin
    TrndiDLog('RequestAsyncFetch: dropped — previous worker still tearing down');
    Exit;
  end;

  // Lazily reap a previously-finished worker before starting a new one;
  // mirrors the pattern used by FPredictionThread.
  if Assigned(FGlucoseFetchThread) and FGlucoseFetchThread.Finished then
  begin
    SafeThreadJoin(FGlucoseFetchThread);
    FreeAndNil(FGlucoseFetchThread);
  end;

  FApiCallInFlight := true;
  if Boot then
    FBootFetchPending := true;

  native.updateBegin;
  TrndiDLog('RequestAsyncFetch: starting worker (boot=' +
    BoolToStr(Boot, true) + ' force=' + BoolToStr(Force, true) + ')');

  FGlucoseFetchThread := TGlucoseFetchThread.Create(Self, Boot, Force,
    Boot and FBootConnectPending);
  Result := true;
end;

{------------------------------------------------------------------------------
  RequestHistoryFetch
  -------------------
  Spawn a THistoryFetchThread for a custom-window history-graph fetch. The
  network call runs off-main and ShowHistoryGraph is opened from the worker's
  ApplyResult via Synchronize. While in flight, both history menu items are
  disabled so a second click can't queue a duplicate.
 ------------------------------------------------------------------------------}
function TfBG.RequestHistoryFetch(Minutes, MaxReadings: integer;
Mode: THistoryFetchMode): boolean;
begin
  Result := false;

  if FShuttingDown then
    Exit;

  if api = nil then
  begin
    ShowMessage(RS_API_NOT_READY);
    Exit;
  end;

  // Mirror RequestAsyncFetch: while a connect or reconnect is pending the
  // backend is unconnected or about to be freed (ReconnectApi pumps messages
  // after its worker drain), so no new worker may take hold of it.
  if FBootConnectPending then
  begin
    TrndiDLog('RequestHistoryFetch: dropped — connect still pending');
    Exit;
  end;

  if FApiCallInFlight then
  begin
    TrndiDLog('RequestHistoryFetch: dropped — api call already in flight');
    Exit;
  end;

  // Mirror RequestAsyncFetch's prediction-worker guard: api.predictReadings
  // runs on FPredictionThread outside FApiCallInFlight.
  if Assigned(FPredictionThread) and (not FPredictionThread.Finished) then
  begin
    TrndiDLog('RequestHistoryFetch: dropped — prediction call in flight');
    Exit;
  end;

  // Mirror RequestAsyncFetch's "previous worker still tearing down" guard.
  if Assigned(FHistoryFetchThread) and (not FHistoryFetchThread.Finished) then
  begin
    TrndiDLog('RequestHistoryFetch: dropped — previous worker still tearing down');
    Exit;
  end;

  if Assigned(FHistoryFetchThread) and FHistoryFetchThread.Finished then
  begin
    SafeThreadJoin(FHistoryFetchThread);
    FreeAndNil(FHistoryFetchThread);
  end;

  FApiCallInFlight := true;
  // The date picker is greyed while a fetch the user asked for runs; the
  // background refill is nothing they can see, so it leaves the menu alone
  // (a click during it is dropped by the in-flight guard, as before).
  if Assigned(miReadingsSince) and (Mode <> hfmCache) then
    miReadingsSince.Enabled := false;

  TrndiDLog(Format('RequestHistoryFetch: starting worker (minutes=%d, max=%d, mode=%d)',
    [Minutes, MaxReadings, Ord(Mode)]));

  FHistoryFetchThread := THistoryFetchThread.Create(Self, Minutes, MaxReadings, Mode);
  Result := true;
end;

{------------------------------------------------------------------------------
  The day-long reading cache
  --------------------------
  The live poll keeps only what the trend dots need (MAX_RESULT readings, a
  couple of hours on a five-minute sensor), which left the history graph,
  the summary report and the web API's /report and /history.png describing
  "everything Trndi holds" as two or three hours. The cache is a separate
  day-long fetch, refilled in the background once it is half an hour old,
  that those views read merged with the live readings. The poll itself is
  unchanged.
 ------------------------------------------------------------------------------}
const
  HISTORY_CACHE_MINUTES = 30;         // Refill once the cache is this old
  HISTORY_CACHE_SPAN_MINUTES = 1440;  // How far back a refill reaches

procedure TfBG.RefreshHistoryCache;
begin
  if FShuttingDown or (api = nil) then
    Exit;
  if (FHistoryCacheAt > 0) and
    (MinutesBetween(Now, FHistoryCacheAt) < HISTORY_CACHE_MINUTES) then
    Exit;
  // Guards inside RequestHistoryFetch drop the request while another worker
  // holds the api; the next poll's completion queues it again.
  if FApiCallInFlight then
    Exit;
  if Assigned(FPredictionThread) and (not FPredictionThread.Finished) then
    Exit;
  RequestHistoryFetch(HISTORY_CACHE_SPAN_MINUTES, DayFetchMaxReadings, hfmCache);
end;

function TfBG.DayFetchMaxReadings: integer;
begin
  // Enough readings to cover the day at the backend's own cadence, so a
  // one-minute uploader fills it as fully as a five-minute one.
  Result := 288;
  if api <> nil then
    Result := Max(288, HISTORY_CACHE_SPAN_MINUTES div Max(1, api.getReportingInterval));
end;

procedure TfBG.DeferredHistoryCacheRefresh(Data: PtrInt);
begin
  RefreshHistoryCache;
end;

procedure TfBG.StoreHistoryCache(const Readings: BGResults);
var
  i, n: integer;
  retryAt: TDateTime;
begin
  n := 0;
  for i := 0 to High(Readings) do
    if not Readings[i].empty then
      Inc(n);
  if n = 0 then
  begin
    // Keep what there is and try again in a few minutes rather than on
    // every poll - a backend that answers the day fetch with nothing is
    // more likely down than empty. Applies to a stale cache as much as to
    // an empty one: left at its old stamp, RefreshHistoryCache would fire
    // the day fetch again on the very next poll.
    retryAt := IncMinute(Now, -(HISTORY_CACHE_MINUTES - 5));
    if FHistoryCacheAt < retryAt then
      FHistoryCacheAt := retryAt;
    Exit;
  end;
  SetLength(FHistoryCache, n);
  n := 0;
  for i := 0 to High(Readings) do
    if not Readings[i].empty then
    begin
      FHistoryCache[n] := Readings[i];
      Inc(n);
    end;
  SortReadingsDescending(FHistoryCache);
  FHistoryCacheAt := Now;
  TrndiDLog(Format('StoreHistoryCache: %d readings', [n]));
end;

function TfBG.HeldReadings: BGResults;
var
  i, j, n: integer;
  dup: boolean;
begin
  // The live readings first: they are the freshest copy of the overlap, and
  // the cache only adds what lies before them.
  Result := nil;
  SetLength(Result, Length(bgs) + Length(FHistoryCache));
  n := 0;
  for i := 0 to High(bgs) do
    if not bgs[i].empty then
    begin
      Result[n] := bgs[i];
      Inc(n);
    end;
  for i := 0 to High(FHistoryCache) do
  begin
    dup := false;
    for j := 0 to High(bgs) do
      if (not bgs[j].empty) and
        (Abs(SecondsBetween(bgs[j].date, FHistoryCache[i].date)) < 60) then
      begin
        dup := true;
        Break;
      end;
    if not dup then
    begin
      Result[n] := FHistoryCache[i];
      Inc(n);
    end;
  end;
  SetLength(Result, n);
  SortReadingsDescending(Result);
end;

procedure TfBG.UpdateOffRangePanel(const Value: double);
var
  on: boolean = true;
begin
  if (Value >= api.cgmHi) or (Value <= api.cgmLo) then
  begin
    pnOffRange.Visible := false;
    pnOffRangeBar.Visible := false;
    if Assigned(fFloat) then
    begin
      ffloat.lRangeDown.Visible := false;
      ffloat.lRangeUp.Visible := false;
    end;
  end
  else
  if Value <= api.cgmRangeLo then
    DisplayLowRange
  else
  if Value >= api.cgmRangeHi then
    DisplayHighRange
  else
  begin
    pnOffRange.Visible := false;
    pnOffRangeBar.Visible := false;
    // Back in personal range: clear the float's off-range markers too
    if Assigned(fFloat) then
    begin
      fFloat.lRangeDown.Visible := false;
      fFloat.lRangeUp.Visible := false;
    end;
    on := false;
  end;

  if on and UseRangeColor then
    SetColorMode(pnOffRange.Color);
end;

function TfBG.DiffLabelColor: TColor;
const
  // Text needs more separation from the window colour than a dot does; the
  // same floor the prediction strip uses for its range-coloured values.
  DIFF_TEXT_CONTRAST = 4.5;
begin
  Result := GetTextColorForBackground(fBG.color, 0.6, 0.4);
  // No rate to judge, a struck-out trend, or the accessibility mode whose
  // point is the plain text colour: stay muted.
  if (not FDiffRateKnown) or FTrendDataStale or
    native.GetBoolSetting('main.high_contrast', false) then
    Exit;
  // Only the rates the arrow calls fast (single/double up or down) get the
  // range colour; a gentle drift keeps the sub-text tone, so the tint means
  // something when it appears.
  case CalculateTrendFromDelta(FDiffRateMgdl) of
  TdSingleUp, TdDoubleUp:
    Result := EnsureContrast(bg_color_hi, fBG.Color, DIFF_TEXT_CONTRAST);
  TdSingleDown, TdDoubleDown:
    Result := EnsureContrast(bg_color_lo, fBG.Color, DIFF_TEXT_CONTRAST);
  end;
end;

procedure TfBG.UpdateUIColors;
const
  clGoodGreen = $00005900;
  TIR_TEXT_CONTRAST = 4.5;
  AGO_OVERDUE_AMBER = TColor($0032B2E6); // RGB(230, 178, 50), the forecast banner's amber
var
  r: integer;
begin
  lVal.Font.Color := GetTextColorForBackground(fBG.color);
  lArrow.Font.Color := LightenColor(fBG.color, 0.5);
  lArrow.SendToBack;
  if Assigned(FTrendArrow) then
  begin
    FTrendArrow.ArrowColor := lArrow.Font.Color;
    if FTrendArrow.Visible then
      FTrendArrow.SendToBack;
  end;
  lDiff.Font.Color := DiffLabelColor;
  // The age badge: value in the tone the label had, caption a step fainter.
  // Once the next reading is overdue (tAgoTimer's verdict) the value turns
  // amber — the one cue, short of the stale card, that the number on screen
  // is older than it should be. Lifted to the same contrast floor as the TIR
  // tint so it survives the yellow/orange "high" backgrounds.
  FAgoBadge.AccentColor := GetTextColorForBackground(fBG.color, 0.6, 0.4);
  if FAgoOverdue then
    FAgoBadge.AccentColor := EnsureContrast(AGO_OVERDUE_AMBER, fBG.Color, TIR_TEXT_CONTRAST);
  // The badge paints from AccentColor, not Font.Color — but the fullscreen
  // clock overlay copies this Font wholesale, colour included, as it copied
  // lAgo's. Without this it came up in the font's default white.
  FAgoBadge.Font.Color := FAgoBadge.AccentColor;
  FAgoBadge.TextColor := GetTextColorForBackground(fBG.color, 0.5, 0.3);
  // The strip: values in the same tone the label used, headers a step
  // fainter, dividers half-way into the background. The cell colours were
  // picked against the background current at render time, so re-render them
  // against this one.
  FPredictStrip.TextColor := GetTextColorForBackground(fBG.color, 0.7, 0.4);
  FPredictStrip.MutedColor := GetTextColorForBackground(fBG.color, 0.5, 0.3);
  FPredictStrip.DividerColor := BlendColors(FPredictStrip.MutedColor, fBG.Color, 0.5);
  if FPredictStrip.Visible and (Length(FPredictStrip.Cells) > 0) and
    (Length(PredictionCache) > 0) then
    RenderPredictionText(PredictionCache, FPredictAnchor, FPredictAnchorMin);

  // The badge: captions and mean in the sub-text tone, the percentage in
  // the good/bad tint once a threshold is crossed — lifted to the
  // same contrast floor the delta and the forecast strip use, rather than
  // the fixed lightening that left green-on-green hard to read.
  FTirBadge.TextColor := GetTextColorForBackground(fBG.color, 0.5, 0.3);
  FTirBadge.RangeCaption := RS_TIR_CAPTION;
  FTirBadge.MeanCaption := RS_TIR_MEAN_CAPTION;
  FTirBadge.AccentColor := GetTextColorForBackground(fBG.color, 0.6, 0.4);
  r := FTirBadge.Percent;
  if r >= 0 then
    if r < bad_tir then
      FTirBadge.AccentColor := EnsureContrast(clMaroon, fBG.Color, TIR_TEXT_CONTRAST)
    else
    if r >= good_tir then
      FTirBadge.AccentColor := EnsureContrast(clGoodGreen, fBG.Color, TIR_TEXT_CONTRAST);
end;

function TfBG.GetTextColorForBackground(const BgColor: TColor;
const DarkenFactor: double = 0.5; const LightenFactor: double = 0.3): TColor;
begin
  if native.GetBoolSetting('main.high_contrast', false) then
  begin
    if IsLightColor(BgColor) then
      Result := clBlack
    else
      Result := clWhite;
    exit;
  end;
  if IsLightColor(BgColor) then
    Result := DarkenColor(BgColor, DarkenFactor)
  else
    Result := LightenColor(BgColor, LightenFactor);
end;

function TfBG.GetAdjustedColorForBackground(const BaseColor: TColor;
const BgColor: TColor; const DarkenFactor: double = 0.6;
const LightenFactor: double = 0.4; const PreferLighter: boolean = false): TColor;
begin
  if PreferLighter then
    Result := LightenColor(BaseColor, LightenFactor)
  else
  if IsLightColor(BgColor) then
    Result := DarkenColor(BaseColor, DarkenFactor)
  else
    Result := LightenColor(BaseColor, LightenFactor);
end;

function TfBG.BlendFontColorWithBackground(const ForeColor: TColor;
const BgColor: TColor; const AlphaRatio: double): TColor;
begin
  Result := lclintf.RGB(
    Round(GetRValue(ForeColor) * (1 - AlphaRatio) + GetRValue(BgColor) * AlphaRatio),
    Round(GetGValue(ForeColor) * (1 - AlphaRatio) + GetGValue(BgColor) * AlphaRatio),
    Round(GetBValue(ForeColor) * (1 - AlphaRatio) + GetBValue(BgColor) * AlphaRatio));
end;

procedure TfBG.RenderWarningLabel(const LabelControl: TLabel; const P: TPanel;
const BgColor: TColor; const AlphaRatio: double);
var
  relX, relY, textW: integer;
begin
  if not (LabelControl.Visible and (LabelControl.Caption <> '')) then
    Exit;

  relX := LabelControl.Left - P.Left;
  relY := LabelControl.Top - P.Top;

  with P.Canvas do
  begin
    Font.Assign(LabelControl.Font);
    Font.Color := BlendFontColorWithBackground(LabelControl.Font.Color, BgColor, AlphaRatio);
    Brush.Style := bsClear;

    textW := TextWidth(LabelControl.Caption);

    case LabelControl.Alignment of
    taLeftJustify:
      TextOut(relX, relY, LabelControl.Caption);
    taRightJustify:
      TextOut(relX + LabelControl.Width - textW, relY, LabelControl.Caption);
    taCenter:
      TextOut(relX + (LabelControl.Width - textW) div 2, relY, LabelControl.Caption);
    end;

    Brush.Style := bsSolid;
  end;
end;

procedure TfBG.DisplayLowRange;
begin
  pnOffRange.Color := bg_rel_color_lo;
  pnOffRangeBar.Color := bg_rel_color_lo;
  pnOffRange.Font.Color := bg_rel_color_lo_txt;
  if UseRangeColor then
  begin
    pnOffRange.Visible := false;
    pnOffRangeBar.Visible := false;
  end
  else
  begin
    pnOffRange.Visible := true;
    pnOffRangeBar.Visible := true;
    setColorMode;
  end;
  pnOffRange.Caption := Format('↧ %s ↧', [RS_OFF_LO]);

  if Assigned(fFloat) then
  begin
    fFloat.lRangeDown.Visible := not UseRangeColor;
    fFloat.lRangeUp.Visible := false;
  end;
  CenterPanelToCaption(pnOffRange);
end;

procedure TfBG.DisplayHighRange;
begin
  pnOffRange.Color := bg_rel_color_hi;
  pnOffRangeBar.Color := bg_rel_color_hi;
  pnOffRange.Font.Color := bg_rel_color_hi_txt;
  if UseRangeColor then
  begin
    pnOffRange.Visible := false;
    pnOffRangeBar.Visible := false;
  end
  else
  begin
    pnOffRange.Visible := true;
    pnOffRangeBar.Visible := true;
    setColorMode;
  end;
  pnOffRange.Caption := Format('↥ %s ↥', [RS_OFF_HI]);

  if Assigned(fFloat) then
  begin
    fFloat.lRangeUp.Visible := not UseRangeColor;
    fFloat.lRangeDown.Visible := false;
  end;
  CenterPanelToCaption(pnOffRange);
end;

// PlaceTrendDots method to map readings to TrendDots
function TfBG.PlaceTrendDots(const Readings: array of BGReading): boolean;
var
  SortedReadings: array of BGReading;
  currentTime: TDateTime;
  currentHash: cardinal;
  timeBucket: int64;
begin
  Result := false;
  if Length(Readings) = 0 then
    Exit;

  currentTime := Now;
  // Slots are anchored to wall-clock INTERVAL_MINUTES boundaries, so identical
  // readings must still be re-placed once Now crosses a boundary: the latest
  // dot has to shift left and vacate the newest slot when no new reading has
  // arrived in time.
  timeBucket := Trunc(currentTime * MinsPerDay) div INTERVAL_MINUTES;
  currentHash := CalculateReadingsHash(Readings);
  if (currentHash = FLastReadingsHash) and (timeBucket = FLastDotTimeBucket) then
    Exit;

  // Reported so callers that own their own relayout (RefreshStaleTrendDots)
  // can skip it in lockstep with this short-circuit, rather than inferring it
  // from the cache fields below — FLastReadingsHash is also used as a
  // force-reprocess sentinel, so its value alone can't answer "did we run?".
  Result := true;

  FLastReadingsHash := currentHash;
  FLastDotTimeBucket := timeBucket;
  SetLength({%H-}SortedReadings, Length(Readings));
  Move(Readings[0], SortedReadings[0], Length(Readings) * SizeOf(BGReading));

  SortReadingsDescending(SortedReadings);

  HandleLatestReadingFreshness(SortedReadings[0], currentTime);

  ProcessTimeIntervals(SortedReadings, currentTime);
end;

procedure TfBG.HandleLatestReadingFreshness(const LatestReading: BGReading;
CurrentTime: TDateTime);
var
  isFresh: boolean;
begin
  isFresh := MinutesBetween(CurrentTime, LatestReading.date) <=
    native.GetIntSetting('system.fresh_threshold', DATA_FRESHNESS_THRESHOLD_MINUTES);
  // The ringed fresh marker is optional (ux.dot_fresh); when disabled the
  // newest dot stays a plain disc even while the reading is fresh. Whether
  // the newest slot draws at all is the slot's own business: a stale reading
  // never lands in the newest slot's time window, so the slot placement
  // below empties it without needing an explicit hide here.
  FLatestIsFresh := isFresh and native.GetBoolSetting('ux.dot_fresh', false);
end;

procedure TfBG.ProcessTimeIntervals(const SortedReadings: array of BGReading;
CurrentTime: TDateTime);
var
  slotIndex, i, labelNumber, searchStart: integer;
  slotStart, slotEnd, anchorTime, anchorSource, oldestStart: TDateTime;
  slotEpsilon, olderPos, olderVal: double;
  found, hasOlder: boolean;
  reading: BGReading;
const
  TIME_EPSILON_DAYS      = 10 / 86400;
  RECENT_SLOT_GRACE_DAYS = 60 / 86400;
begin
  if Length(SortedReadings) = 0 then
    Exit;

  searchStart := 0;

  // Anchor from whichever is later: Now or the latest reading's timestamp.
  // Rounding Now alone would put the anchor before a reading that arrived a
  // couple of minutes past the last 5-minute boundary (common with Dexcom's
  // sample cadence + fetch delay), which then skips it from slot 0 and shifts
  // every subsequent dot one slot to the right, leaving a visible gap.
  anchorSource := CurrentTime;
  if SortedReadings[0].date > anchorSource then
    anchorSource := SortedReadings[0].date;

  anchorTime := RecodeMinute(anchorSource,
    (MinuteOf(anchorSource) div INTERVAL_MINUTES) * INTERVAL_MINUTES);
  anchorTime := RecodeSecond(anchorTime, 0);
  anchorTime := RecodeMilliSecond(anchorTime, 0);

  // If the latest reading still sits past the anchor+grace (i.e. it's several
  // seconds beyond the just-rounded 5-min tick), push the anchor forward one
  // interval so the reading lands cleanly inside slot 0's window.
  if SortedReadings[0].date > anchorTime + RECENT_SLOT_GRACE_DAYS then
    anchorTime := IncMinute(anchorTime, INTERVAL_MINUTES);

  // How far the row steps on: every slot the anchor advanced moves each
  // reading one column left. Consumed by the next UpdateTrendDots, which
  // slides the row over that distance. The first placement has nothing to
  // slide from, and a clock stepping backwards is not a step at all.
  if FTrendAnchor <> 0 then
    FTrendSlideBy := Max(0, Round((anchorTime - FTrendAnchor) * MinsPerDay
      / INTERVAL_MINUTES))
  else
    FTrendSlideBy := 0;
  FTrendAnchor := anchorTime;

  TrndiDLog(Format('PlaceTrendDots: Processing %d readings, anchor=%s (latest=%s)',
    [Length(SortedReadings), DateTimeToStr(anchorTime), DateTimeToStr(SortedReadings[0].date)]));

  for slotIndex := 0 to ACTIVE_DOTS - 1 do
  begin
    slotEnd := IncMinute(anchorTime, -INTERVAL_MINUTES * slotIndex);
    slotStart := IncMinute(slotEnd, -INTERVAL_MINUTES);

    if slotIndex = 0 then
      slotEpsilon := RECENT_SLOT_GRACE_DAYS
    else
      slotEpsilon := TIME_EPSILON_DAYS;

    found := false;

    TrndiDLog(Format('Searching slot %d (TrendSlots[%d]): %s to %s',
      [slotIndex, ACTIVE_DOTS - slotIndex, DateTimeToStr(slotStart), DateTimeToStr(slotEnd)]));

    for i := searchStart to High(SortedReadings) do
    begin
      reading := SortedReadings[i];

      if reading.empty then
      begin
        TrndiDLog(Format('  Reading at %s is empty (curr=BG_NO_VAL), skipping',
          [DateTimeToStr(reading.date)]));
        Continue;
      end;

      if reading.date > slotEnd + slotEpsilon then
      begin
        TrndiDLog(Format('  Reading at %s is too new (>%.3f sec after slot end), skipping',
          [DateTimeToStr(reading.date), (reading.date - slotEnd) * 86400]));
        Continue;
      end;

      if (reading.date > slotStart) and (reading.date <= slotEnd + slotEpsilon) then
      begin
        TrndiDLog(Format('  Found match at %s (value: %.1f, diff from slotEnd: %.1f sec)',
          [DateTimeToStr(reading.date), reading.val, (slotEnd - reading.date) * 86400]));
        found := UpdateLabelForReading(slotIndex, reading);
        if found then
        begin
          searchStart := i + 1;
          Break;
        end;
      end
      else
      if reading.date < slotStart - (10 / 86400) then
      begin
        TrndiDLog(Format('  Reading at %s is too old (%.3f sec before slot start), stopping',
          [DateTimeToStr(reading.date), (slotStart - reading.date) * 86400]));
        Break;
      end;
    end;

    if not found then
    begin
      labelNumber := ACTIVE_DOTS - slotIndex;
      if Length(TrendSlots) <= labelNumber then Continue;

      TrendSlots[labelNumber].kind := dkEmpty;
      TrendSlots[labelNumber].text := '';
      TrndiDLog(Format('TrendSlots[%d] emptied as no reading found in interval.',
        [labelNumber]));
    end;
  end;

  // A leading run of empty slots (the oldest end) is only a gap when a real
  // reading exists beyond the window's left edge — otherwise the history
  // simply doesn't reach that far. The slot loop left everything older than
  // the oldest filled slot unconsumed at searchStart, so scan those for the
  // first real reading older than the oldest slot.
  hasOlder := false;
  olderPos := 0;
  olderVal := 0;
  oldestStart := IncMinute(anchorTime, -INTERVAL_MINUTES * ACTIVE_DOTS);
  for i := searchStart to High(SortedReadings) do
  begin
    reading := SortedReadings[i];
    if reading.empty then
      Continue;
    if reading.date < oldestStart then
    begin
      hasOlder := true;
      // Fractional position on the same 1..ACTIVE_DOTS grid the dots use
      // (≤ 0, since it lies left of slot 1), so the leading gaps interpolate
      // over the reading's true distance in time.
      olderPos := ACTIVE_DOTS
        - (anchorTime - reading.date) * MinsPerDay / INTERVAL_MINUTES;
      // In mmol, like every slot value the gap interpolation runs over.
      olderVal := reading.convert(mmol);
      Break;
    end;
  end;

  // Slot state is fully rebuilt above (every slot was either filled or
  // cleared), so gaps can now be told apart from plain edge emptiness.
  MarkTrendGaps(hasOlder, olderPos, olderVal, anchorTime);

  TrndiDLog(Format('PlaceTrendDots complete: anchor=%s', [DateTimeToStr(anchorTime)]));
end;

function TfBG.BGMean(const UnitPref: BGUnit = BGUnit.mmol; const NumReadings: integer = NUM_DOTS): string;
var
  SortedReadings: array of BGReading;
  slotIndex, i, searchStart: integer;
  slotStart, slotEnd, anchorTime: TDateTime;
  reading: BGReading;
  sum: double;
  count: integer;
  v: double;
  slots: integer;
const
  TIME_EPSILON_DAYS = 10 / 86400;
begin
  if Length(bgs) = 0 then
  begin
    Result := '';
    Exit;
  end;

  sum := 0.0;
  count := 0;

  if NumReadings = -1 then
  begin
    SortedReadings := bgs;
    for i := 0 to High(SortedReadings) do
    begin
      reading := SortedReadings[i];
      if reading.empty then
        Continue;
      sum := sum + reading.convert(UnitPref);
      count := count + 1;
    end;
  end
  else
  begin
    SetLength(SortedReadings, Length(bgs));
    Move(bgs[0], SortedReadings[0], Length(bgs) * SizeOf(BGReading));
    SortReadingsDescending(SortedReadings);

    slots := NumReadings;
    if slots > ACTIVE_DOTS then
      slots := ACTIVE_DOTS;
    if slots <= 0 then
      slots := ACTIVE_DOTS;

    anchorTime := RecodeMinute(Now, (MinuteOf(Now) div INTERVAL_MINUTES) * INTERVAL_MINUTES);
    anchorTime := RecodeSecond(anchorTime, 0);
    anchorTime := RecodeMilliSecond(anchorTime, 0);
    searchStart := 0;

    for slotIndex := 0 to slots - 1 do
    begin
      slotEnd := IncMinute(anchorTime, -INTERVAL_MINUTES * slotIndex);
      slotStart := IncMinute(slotEnd, -INTERVAL_MINUTES);

      for i := searchStart to High(SortedReadings) do
      begin
        reading := SortedReadings[i];
        if reading.empty then
          Continue;
        if reading.date > slotEnd + TIME_EPSILON_DAYS then
          Continue;
        if (reading.date > slotStart) and (reading.date <= slotEnd + TIME_EPSILON_DAYS) then
        begin
          sum := sum + reading.convert(UnitPref);
          count := count + 1;
          searchStart := i + 1;
          Break;
        end
        else
        if reading.date < slotStart - TIME_EPSILON_DAYS then
        begin
          searchStart := i;
          Break;
        end;
      end;
    end;
  end;

  if count > 0 then
    v := sum / count
  else
    v := 0.0;

  Result := Format(BG_MSG_SHORT[UnitPref], [v]);
end;

function TfBG.UpdateLabelForReading(SlotIndex: integer;
const Reading: BGReading): boolean;
var
  labelNumber: integer;
begin
  Result := false;
  if firstboot then
    Exit;

  labelNumber := ACTIVE_DOTS - SlotIndex;
  if Length(TrendSlots) <= labelNumber then Exit;

  with TrendSlots[labelNumber] do
  begin
    kind := dkReading;
    value := Reading.convert(mmol);
    text := Reading.format(un, BG_MSG_SHORT, BGPrimary);
    time := Reading.date;
    ident := DetermineColorForReading(Reading);
  end;

  TrndiDLog(Format('TrendSlots[%d] updated with reading at %s (Value: %.2f).',
    [labelNumber, DateTimeToStr(Reading.date), Reading.val]));
  Result := true;
end;

function TfBG.DetermineColorForReading(const Reading: BGReading): TColor;
begin
  // High contrast returns early on purpose: it is an accessibility mode whose
  // whole point is maximum separation from the background, and fading the dots
  // toward STALE_BG_COLOR would work directly against it. The stale card, the
  // struck-out hero value and the emptying slots still carry the message there.
  if native.GetBoolSetting('main.high_contrast', false) then
  begin
    result := GetTextColorForBackground(fbg.color);
    if result = clBlack then
      result := $00C8C8C8
    else
      result := $00626262;
    Exit;
  end;

  if Reading.val >= api.cgmHi then
    Result := bg_color_hi
  else
  if Reading.val <= api.cgmLo then
    Result := bg_color_lo
  else
  begin
    Result := bg_color_ok_txt;

    if Reading.val <= api.cgmRangeLo then
      Result := bg_rel_color_lo
    else
    if Reading.val >= api.cgmRangeHi then
      Result := bg_rel_color_hi;
  end;

  // No blanket darkening here any more: the result is the dot's *identity*
  // color, and the trend surface's paint lifts it to DOT_MIN_CONTRAST against
  // whatever background it actually lands on. That has to happen at paint
  // time — the dots are colored from PlaceTrendDots, which runs before
  // UpdateUIBasedOnGlucose picks the new background, so fBG.Color is still the
  // previous reading's color at this point.

  // While data is stale the trace is a record, not a live plot. Fade it toward
  // the stale background so the dots read as history — at full saturation a red
  // one looks exactly like an active hypo/hyper, which is the one reading the
  // graph is least entitled to claim during an outage. BlendColors weights its
  // *first* argument, so STALE_DOT_BLEND is how much range color survives.
  if FTrendDataStale then
    Result := BlendColors(Result, STALE_BG_COLOR, STALE_DOT_BLEND);
end;

function TfBG.NightDimActive: boolean;
var
  fromH, toH, nowH: integer;
begin
  Result := false;
  if not native.GetBoolSetting('ux.night_dim', false) then
    Exit;
  fromH := native.GetIntSetting('ux.night_dim_from', 22);
  toH := native.GetIntSetting('ux.night_dim_to', 7);
  if fromH = toH then
    Exit; // zero-length window: treat as off rather than always-on
  nowH := HourOf(Now);
  if fromH < toH then
    Result := (nowH >= fromH) and (nowH < toH)
  else
    // The usual case: the window wraps midnight (e.g. 22 → 7).
    Result := (nowH >= fromH) or (nowH < toH);
end;

procedure TfBG.CheckNightDim;
var
  dimNow: boolean;
begin
  if firstboot or FShuttingDown or (Length(bgs) = 0) then
    Exit;
  dimNow := NightDimActive;
  if dimNow = FNightDimmed then
    Exit;
  FNightDimmed := dimNow;
  // The stale display owns the window during an outage (STALE_BG_COLOR never
  // dims anyway); the flag above still tracks the flip so recovery paints the
  // right state immediately.
  if FTrendDataStale then
    Exit;
  // Re-run the full pipeline rather than poking colors directly: it already
  // knows how to derive every label, dot and title-bar tint from the range
  // color of the current reading — setColorMode applies the dim on the way.
  FinalizeUIUpdate;
end;

function TfBG.setColorMode: boolean;
begin
  Result := setColorMode(clFuchsia, true);
end;

function TfBG.setColorMode(bg: tColor; const nocolor: boolean = false): boolean;
var
  hasBadge: boolean;
  wasBannerTinted: boolean;
begin
  if not nocolor then
  begin
    // Night dim: between the configured hours the calm in-range window is
    // blended most of the way to black, so a bedside screen stops lighting
    // the room. Only the plain in-range color dims — a high, a low, a
    // drifting relative range and the stale slate keep their full daytime
    // presence, which is what makes the feature safe to sleep next to. Every
    // downstream color (labels via GetTextColorForBackground, dots via
    // DotDisplayColor) derives from fBG.Color at paint time, so the rest of
    // the window mutes to match without further plumbing.
    if (bg = bg_color_ok) and NightDimActive then
      bg := BlendColors(bg, clBlack, NIGHT_DIM_KEEP);
    FadeBackgroundTo(bg);
  end;

  // Consume the flag up front: whichever rule below claims the bar owns it from
  // here, and only the banner rule re-arms it.
  wasBannerTinted := FTitleTintedFromBanner;
  FTitleTintedFromBanner := false;

  // With a title-bar badge (the native one on Windows and macOS, or the drawn
  // bar's identity chip on Wayland) the active user's identity is already
  // visible, so multi-user mode is normalised to the single-user rule: the
  // title bar follows the "colour with glucose colour" preference instead of
  // being forced to the user colour. The main-form colour bar is redundant next to
  // the badge, so hide it (the borderless float window keeps its bar,
  // mirrored from userColorBar).
  hasBadge := UserBadgeActive;
  if hasBadge then
    pnMultiUser.Visible := false
  else
    // ...and put it back when the badge goes away again. Only LoadUserProfile
    // ever showed the bar, and that runs once at FormCreate, so turning the
    // drawn title bar off at runtime (which retires the identity chip) used to
    // leave the account colour with nowhere to live until the app restarted.
    // userColorBar carries the users.colorbox preference and is false in
    // single-user mode, where the bar has nothing to show anyway.
    pnMultiUser.Visible := userColorBar;

  // With range colors off the window keeps its plain background, so the
  // off-range banner is what carries the range tint — and it lends it to the
  // title bar. That is a *reading* color though, so it only holds while the
  // reading is current: during an outage the window is repainted in
  // STALE_BG_COLOR and a bar still advertising a range would contradict it.
  // (The banner rule needs UseRangeColor off, the window rule below needs it
  // on in exactly the cases it used to, so the two never compete.)
  if not UseRangeColor
    and pnOffRange.Visible
    and (not FTrendDataStale) then
    if native.SetTitleColor(handle, pnOffRange.Color,
      IfThen(IsLightColor(pnOffRange.Color), clBlack, clWhite)) then
    begin
      FTitleTintedFromBanner := true;
      Exit(true);
    end;

  // Otherwise the bar simply mirrors the window. It used to reach this only
  // while UseRangeColor was on, which tied "is the bar colored at all" to the
  // banner's visibility — a state that depends on the ux.range_color option
  // and on where the value happens to sit. Backends that publish no personal
  // range (Dexcom: cgmRangeLo/Hi stay at their disabled sentinels, so
  // UpdateApiInformation turns UseRangeColor off and the banner never shows)
  // therefore stranded the bar on the last color it managed to get, and an
  // outage left it advertising the glucose color of a reading that was no
  // longer current.
  if (not multi or hasBadge)
    and titlecolor then
  begin
    Result := SetSingleColorMode;
    Exit;
  end;

  // Without a badge, tint the title bar with the user's colour (and drop the
  // now-redundant left colour bar). With a badge the colour is on the badge,
  // so the title bar is left to the glucose/off-range rules above.
  if (not hasBadge)
    and customTitleBar and (pnMultiUser.Color <> clBlack) then
    if native.SetTitleColor(handle, pnMultiUser.Color,
      IfThen(IsLightColor(pnMultiUser.Color), clBlack, clWhite)) then
    begin
      pnMultiUser.Visible := false;
      Exit(true);
    end;

  // Every rule above declined, so nothing is claiming the bar this pass. If the
  // banner rule at the top tinted it on an earlier pass, that colour is still
  // sitting there — DWMWA_CAPTION_COLOR is sticky and the drawn Wayland bar
  // only repaints when SetTitleColor is called — and it now describes a reading
  // that has either gone stale or come back into range. Hand the bar back to
  // the window so it stops making a claim the data no longer supports. Only
  // runs for a tint this function actually applied, so a bar the app never
  // touched is left alone.
  // FBgTarget rather than fBG.Color: mid-fade the window shows a tone on
  // its way to the one the reading calls for, and the bar takes that one.
  if wasBannerTinted then
    if native.SetTitleColor(handle, FBgTarget,
      IfThen(IsLightColor(FBgTarget), clBlack, clWhite)) then
      Exit(true);

  // The handle is used by per-window theming (Windows DWM) and ignored by
  // platforms that theme the whole app or not at all.
  if native.isDarkMode then
    native.setDarkMode(PtrUInt(self.Handle));

  Result := false;
end;

function TfBG.setSingleColorMode: boolean;
begin
  // The colour the window is heading for, not the frame it is on: the bar
  // is set once per change, and would otherwise sit on a half-way tone.
  Result := native.SetTitleColor(handle, FBgTarget,
    IfThen(IsLightColor(FBgTarget), clBlack, clWhite));
end;

// Eases the window background from the tone on screen to ATarget, so a
// range change reads as the window turning rather than blinking. Every
// dependent colour is re-derived each frame — the labels and badges through
// UpdateUIColors, the bands and dots at paint time — since all of them take
// fBG.Color as their source. The first colour of the session, a hidden or
// minimised window and a target already showing are applied in one step.
procedure TfBG.FadeBackgroundTo(ATarget: TColor);
begin
  if (ATarget = FBgTarget) and Assigned(tBgFade) and tBgFade.Enabled then
    Exit;
  FBgTarget := ATarget;
  if (not FBgColorSet) or (not Visible) or (WindowState = wsMinimized)
    or FShuttingDown or (fBG.Color = ATarget) then
  begin
    FBgColorSet := true;
    if Assigned(tBgFade) then
      tBgFade.Enabled := false;
    fBG.Color := ATarget;
    Exit;
  end;

  if tBgFade = nil then
  begin
    tBgFade := TTimer.Create(Self);
    tBgFade.Enabled := false;
    tBgFade.Interval := BG_FADE_TICK_MS;
    tBgFade.OnTimer := @tBgFadeTimer;
  end;
  // A fade still running carries on from the tone it has reached.
  FBgFadeFrom := fBG.Color;
  FBgFadeStart := GetTickCount64;
  tBgFade.Enabled := true;
end;

procedure TfBG.tBgFadeTimer(Sender: TObject);
var
  t: double;
begin
  if FShuttingDown then
  begin
    tBgFade.Enabled := false;
    Exit;
  end;
  t := Min(1.0, (GetTickCount64 - FBgFadeStart) / BG_FADE_MS);
  // Ease-in-out rather than the drain's ease-out: colour has nothing to
  // land, and the soft start keeps the change from reading as a jolt that
  // then trails off.
  if t < 0.5 then
    t := 4 * t * t * t
  else
    t := 1 - 4 * (1 - t) * (1 - t) * (1 - t);
  if t >= 1.0 then
  begin
    tBgFade.Enabled := false;
    fBG.Color := FBgTarget;
  end
  else
    fBG.Color := BlendColors(FBgTarget, FBgFadeFrom, t);
  UpdateUIColors;
  // UpdateUIColors derives the hero from the background; during an outage
  // ApplyStaleDisplayState's dimmed hero must win, here and in the float.
  if FTrendDataStale then
    lVal.Font.Color := BlendColors(clWhite, STALE_BG_COLOR, 0.58);
  // The status item was set while the fade was starting, from its first frame.
  if not tBgFade.Enabled then
    UpdateStatusItem;
  if Assigned(FTrendSurface) then
    FTrendSurface.Invalidate;
  Invalidate;
  // The float mirrors the window: just the tone on the way, the full mirror
  // once the fade lands so its text colours settle with it.
  if Assigned(fFloat) then
    if tBgFade.Enabled then
    begin
      fFloat.Color := fBG.Color;
      fFloat.SetBackdrop(BackdropColorAt(ClientHeight, false));
    end
    else
      UpdateFloatingWindow;
end;

procedure TfBG.UserBadgeClicked;
begin
  miSettingsClick(Self);
end;

procedure TfBG.UpdateStatusItem;
var
  txt, detail: string;
begin
  if not native.SupportsStatusItem then
    Exit;
  // An outage keeps the item even with no readings at all (lastReading is then
  // empty): it shows '--' below, like the dock badge, rather than vanishing as
  // if the setting were off. Outside an outage an empty reading has nothing to
  // show yet.
  if (not StatusItemEnabled) or firstboot
    or ((not FTrendDataStale) and lastReading.empty) then
  begin
    native.HideStatusItem;
    Exit;
  end;

  native.SetStatusItemMenu(RS_STATUS_ITEM_SHOW, RS_STATUS_ITEM_HIDE,
    RS_STATUS_ITEM_QUIT, @StatusItemShowClicked, @StatusItemHideClicked,
    @StatusItemQuitClicked);

  // During an outage the value is gone, not frozen: an old number next to the
  // clock is worse than none. Same '--' the dock badge shows.
  detail := '';
  if FTrendDataStale then
    txt := '--'
  else
  begin
    txt := lVal.Caption;
    // Privacy mode replaces the value with an icon; the arrow and delta would
    // give the number back, so they stay out.
    if not privacyMode then
    begin
      if native.GetBoolSetting('badge.trend', true) then
        detail := lastReading.trend.Img;
      if (FDiffText <> '') and (FDiffText <> '--') then
        detail := Trim(detail + ' ' + FDiffText);
    end;
  end;

  // The window's own background and value colours, so the pill reads the
  // same as the main window (range colour when fresh, dimmed when stale).
  native.ShowStatusItem(txt, detail, fBG.Color, lVal.Font.Color);
end;

procedure TfBG.StatusItemShowClicked;
begin
  if WindowState = wsMinimized then
    WindowState := wsNormal;
  Show;
  Application.BringToFront;
  BringToFront;
end;

function TfBG.StatusItemEnabled: boolean;
begin
  Result := native.GetBoolSetting('menubar.reading', native.StatusItemDefault);
end;

procedure TfBG.StatusItemHideClicked;
begin
  // Stored explicitly, so the Dock-based default no longer applies.
  native.SetSetting('menubar.reading', false);
  native.HideStatusItem;
  ShowMessage(RS_STATUS_ITEM_HIDDEN);
end;

procedure TfBG.StatusItemQuitClicked;
begin
  miExitClick(Self);
end;

// True when the name has somewhere better to live than the caption text: the
// native title-bar badge (Windows, macOS) or the identity chip on the
// application drawn bar (Wayland).
function TfBG.UserBadgeActive: boolean;
begin
  Result := multi and (native.SupportsUserBadge or OwnTitleBarActive);
end;

procedure TfBG.ApplyUserCaption(const withNick: boolean);
begin
  if FBaseCaption = '' then
    Exit;
  if withNick and multi then
    Caption := Format(RS_USER_CAPTION, [multinick, FBaseCaption])
  else
    Caption := FBaseCaption;
end;

procedure TfBG.RefreshUserBadge;
var
  bg, txt: TColor;
begin
  if not multi then
    Exit;

  // The badge wears the user's colour when set. Without one, clNone leaves the
  // look to the platform: a neutral chip, or (Windows) a wash of the caption
  // text colour that follows the title bar as the reading recolours it.
  if pnMultiUser.Color <> clBlack then
    bg := pnMultiUser.Color
  else
    bg := clNone;
  // A small pill needs maximum legibility, so the text is straight black/white
  // contrast (same rule as the title-bar text). A same-hue tint washes out on
  // light account colours such as yellow.
  if bg <> clNone then
    txt := IfThen(IsLightColor(bg), clBlack, clWhite)
  else
    txt := clNone;

  // Drawn bar (Wayland): the chip lives inside the bar we paint ourselves, so
  // no platform support is needed. Without an account colour it is left to
  // tint itself from the bar — which recolours with every reading, and a fixed
  // grey chip would clash with it.
  if OwnTitleBarActive then
  begin
    FTitleBar.OnBadgeClick := @TitleBarBadgeClick;
    if pnMultiUser.Color <> clBlack then
      FTitleBar.SetUserBadge(multinick, bg, txt)
    else
      FTitleBar.SetUserBadge(multinick);
    ApplyUserCaption(false); // the chip carries the name; no caption prefix
    Exit;
  end;

  // Native title-bar badge (Windows' layered pill, the macOS titlebar
  // accessory view): platforms without one inherit a base ShowUserBadge that
  // returns false, so no conditional compilation is needed here.
  if native.SupportsUserBadge and
    native.ShowUserBadge(multinick, bg, txt, @UserBadgeClicked) then
  begin
    ApplyUserCaption(false);
    Exit;
  end;

  // No badge anywhere (X11, or a badge that could not be created — a
  // fullscreen window has no title bar to carry it): the name goes back into
  // the caption text.
  ApplyUserCaption(true);
end;

function TfBG.CalculateReadingsHash(const Readings: array of BGReading): cardinal;
var
  i: integer;
begin
  Result := 0;
  for i := 0 to High(Readings) do
    Result := Result xor cardinal(Trunc(Readings[i].val * 100)) xor
      cardinal(Trunc(Readings[i].date * 86400));
end;

// The fourth comparand is the TIR badge's raw percentage (its Percent, passed
// as text), not its colour: UpdateUIColors is what turns that into the
// good/bad font tint. Comparing lTir.Color instead — a background property
// nothing in the app ever assigns — made the fourth term a constant, so a
// percentage that crossed good_tir/bad_tir without changing the caption (easy
// with range.tir_icon on, where the caption is a coarse emoji bucket) never
// triggered the repaint and the label kept the previous tint.
function TfBG.ShouldUpdateUI(const NewColor: TColor; const NewCaption: string;
const NewTir: string; const NewTirHint: string): boolean;
begin
  Result := (NewColor <> FLastUIColor) or (NewCaption <> FLastUICaption) or
    (NewTir <> FLastTir) or (NewTirHint <> FLastTirHint);
end;

procedure TfBG.CacheUIState(const UIColor: TColor; const UICaption: string;
const UITir: string; const UITirHint: string);
begin
  FLastUIColor := UIColor;
  FLastUICaption := UICaption;
  FLastTir := UITir;
  FLastTirHint := UITirHint;
end;

procedure TfBG.CheckForUpdates(ShowUpToDateMessage: boolean = false);
var
  lastIgnoreDate: string;
  ignoreDate: TDateTime;
  parsed: boolean;
begin
  if FShuttingDown then
    Exit;

  if FUpdateCheckInFlight then
    Exit;

  // Honour a user-requested 14-day snooze before spawning a worker. The
  // manual menu/keyboard trigger (ShowUpToDateMessage=true) bypasses the
  // snooze so the user always gets feedback.
  if not ShowUpToDateMessage then
  begin
    lastIgnoreDate := native.GetSetting('update.ignore.date', '');
    if lastIgnoreDate <> '' then
    begin
      parsed := false;
      if TryStrToDateTime(lastIgnoreDate, ignoreDate) then
        parsed := true
      else
      if Length(Trim(lastIgnoreDate)) >= 19 then
      try
        ignoreDate := ScanDateTime('YYYY-MM-DD"T"hh:nn:ss', Copy(Trim(lastIgnoreDate), 1, 19));
        parsed := true;
      except
        parsed := false;
      end;

      if parsed then
      begin
        if DaysBetween(Now, ignoreDate) < 14 then
          Exit;
      end
      else
        TrndiDLog(Format('CheckForUpdates: failed to parse update.ignore.date: %s', [lastIgnoreDate]));
    end;
  end;

  // Reap a previous worker that already posted its result. Live workers are
  // gated by FUpdateCheckInFlight above, so we never overwrite an in-flight
  // thread here.
  if Assigned(FUpdateCheckThread) and FUpdateCheckThread.Finished then
  begin
    SafeThreadJoin(FUpdateCheckThread);
    FreeAndNil(FUpdateCheckThread);
  end;
  if Assigned(FUpdateCheckThread) and (not FUpdateCheckThread.Finished) then
  begin
    TrndiDLog('CheckForUpdates: dropped — previous worker still tearing down');
    Exit;
  end;

  FUpdateCheckInFlight := true;
  FUpdateCheckThread := TUpdateCheckThread.Create(Self, ShowUpToDateMessage);
end;

procedure TfBG.actOnMediaController(act: TMediaControllerAct; arg: string = '');
begin
  if native.GetBoolSetting('media.disabled', false) then
    Exit;
  if not assigned(mediacontroller) then
    Exit;
  // Detect the player now rather than at boot; this also finds a player that
  // was started after Trndi, which the boot-time probe never could.
  if not mediacontroller.EnsureInitialized then
    Exit;

  case act of
  mcaPlay:
    MediaController.Play;
  mcaPause:
    MediaController.Pause;
  mcaURL:
    MediaController.PlayTrackFromURL(arg);
  end;
end;
