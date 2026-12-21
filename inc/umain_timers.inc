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
 * - 2026-12-19: tTouchTimer marks the press as spent when it opens a menu, so
 *   releasing the finger does not also click what is under it.
 * - 2026-11-24: The clock trades places with the reading in an animated swap,
 *   in fullscreen too, instead of replacing lVal's caption.
 * - 2026-10-13: tAgoTimer takes the reading's age as a signed difference, so
 *   a future-stamped reading clamps to zero instead of showing overdue.
 * - 2026-09-27: DeltaChevronShown is false for a flat rate, so the delta
 *   keeps its sign instead of a dash that read as a minus.
 * - 2026-09-25: The delta label is laid out by LayoutDeltaPill under the
 *   reading's baseline (with chevron room) instead of along the bottom edge.
 *   ScaleLbl measures a label with TabularDigits on by its tabular width.
 * - 2026-08-27: UpdateTrendDots reads slot values from the TTrendSlot model
 *   instead of parsing them back out of the dots' Hint strings, and the
 *   resize pass clears the shared FDotsExpanded flag up front instead of
 *   probing captions to collapse expanded dots afterwards. Second pass, same
 *   date: UpdateTrendDots and UpdateTrendElements moved out of this file —
 *   the resize pass now calls the single-surface layout in umain_dots once.
 * - 2026-08-27: tBootFetchTimer routes through updateReading(true) instead of
 *   calling RequestAsyncFetch directly, so the boot fetch shares the same
 *   wrapper semantics as every other fetch trigger.
 * - 2026-08-21: The WSL width tweak is guarded by LCLQt6 alone - isWSL is
 *   always false off Linux now that DetectWSL is in the base contract.
 *
 * MODIFICATION NOTICE (GPLv3 Section 5):
 * - 2026-09-20: OnSystemWake broadcasts wakeCallback to extensions.
 *)
(* MODIFICATION NOTICE (2026-09-18): tAgoTimer clears the snooze chip from the
   connection badge when the alert snooze has lapsed. *)
(* MODIFICATION NOTICE (2026-08-18): tAgoTimer no longer rewrites the "last
   update" caption while the data is stale. The timer runs for the whole
   outage and bgs still holds the cached readings, so it put the age back
   beside the stale card within fifteen seconds of ApplyStaleDisplayState
   deliberately clearing it. *)
(* Timer handlers and layout helpers for TfBG.
   Extracted from units/forms/umain.pp.
   Included in the implementation section of umain.pp only.
*)

procedure TfBG.tAgoTimer(Sender: TObject);
const
  // Readings come every INTERVAL_MINUTES; uploaders add a minute or two of
  // latency on top. Past this the next one is late enough to say so.
  AGO_OVERDUE_MINUTES = INTERVAL_MINUTES + 2;
var
  d: TDateTime;
  min: int64;
  showTimestamp, overdue: boolean;
  timeStr: string;

  // For prediction time updates
procedure UpdatePredictionTimes;
  begin
    if not (PredictGlucoseReading and Assigned(FPredictStrip) and
      FPredictStrip.Visible and (Length(PredictionCache) > 0)) then
      Exit;
    // Arrow-only short mode shows no time, so there is nothing to count down.
    if PredictShortMode and not PredictShortShowValue then
      Exit;
    // Re-measure the countdown from now. The strip only repaints when a
    // header actually changed, so the ticks between minutes cost nothing.
    RenderPredictionText(PredictionCache, Now, 0);
  end;

procedure predictFuture;
  var
    bgr: BGResults;
    b: BGReading;
    time, i: integer;
    isLow: TTrndiBool;
    minTime: integer;
    warnLo, warnHi: glucose;
  begin
    if not PredictGlucoseReading then
      Exit;
    if not native.GetBoolSetting('predictions.warn') then
      Exit;

    // Skip threshold compare until the first fetch has landed; lastReading
    // returns a zero-initialized record when bgs is empty and val=0 would
    // spuriously cross the low threshold.
    if Length(bgs) = 0 then
      Exit;

    warnLo := math.Max(api.cgmLo, api.limitLO);
    warnHi := math.Min(api.cgmHi, api.limitHI);

    if lastReading.val <= warnLo then
      Exit
    else
    if lastReading.val >= warnHi then
      Exit;

    // Use only the cache filled asynchronously by TPredictionThread (via
    // UpdatePredictionLabel after each applied reading). Falling back to
    // api.predictReadings here would run a synchronous HTTP fetch on the
    // main thread from a 15 s timer — same class of bug as the resize-tick
    // fetch removed from tResizeTimer. An empty cache just skips this tick.
    if Length(PredictionCache) = 0 then
      Exit;
    bgr := PredictionCache;

    isLow := TTrndiBool.tbUnset;
    minTime := MaxInt;
    for i := Low(bgr) to High(bgr) do
    begin
      b := bgr[i];
      if b.empty then
        Continue;

      if (b.val <= warnLo) or (b.val >= warnHi) then
      begin
        // Signed minutes: ignore past entries (MinutesBetween is Abs()-based,
        // so a 1-minute-ago warning would otherwise trigger PREDICT_SOON).
        time := Round((b.date - Now) * MinsPerDay);
        if (time > 0) and (time < minTime) then
        begin
          minTime := time;
          if b.val <= warnLo then
            isLow := TTrndiBool.tbTrue
          else
            isLow := TTrndiBool.tbFalse;
        end;
      end;
    end;

    if (isLow <> TTrndiBool.tbUnset) and (minTime < MaxInt) then
    begin
      if minTime > 3 then
      begin
        if isLow = TTrndiBool.tbTrue then
          showWarningPanel(Format(RS_LO_PREDICT, [minTime]), wsInfo, false, false)
        else
          showWarningPanel(Format(RS_HI_PREDICT, [minTime]), wsInfo, false, false);
      end
      else
      if isLow = TTrndiBool.tbTrue then
        showWarningPanel(RS_LO_PREDICT_SOON, wsSoon, false, false)
      else
        showWarningPanel(RS_HI_PREDICT_SOON, wsSoon, false, false);
    end;
  end;

begin
  if firstboot then
    exit;

  // This timer is the app's steady 15 s heartbeat, so it also watches for the
  // night-dim window opening or closing between readings.
  CheckNightDim;

  // While the data is stale the age belongs to the stale card, which states it
  // with the context that makes it mean something. ApplyStaleDisplayState
  // clears lAgo for exactly that reason, but this timer keeps running for the
  // whole outage (it is only stopped at shutdown) and bgs still holds the
  // cached readings, so an unguarded write put "🕑 X min ago" back beside the
  // card within fifteen seconds and then flickered it off again on every failed
  // fetch. The rest of the tick still runs: the fullscreen clock below is
  // wall-clock, not reading age.
  // Freshness is judged here as well as on fetch completion, so the stale
  // card goes up when the threshold passes and not when the next fetch
  // happens to return. Flipping sets FTrendDataStale, which the branch below
  // then honours.
  CheckFreshnessTick;

  if Length(bgs) < 1 then
    SetAgoText(RS_COMPUTE_FAILED_AGO, '')
  else
  if not FTrendDataStale then
  try
    d := lastReading.date;
    showTimestamp := native.GetBoolSetting('display.timestamp');
    // Signed, as in umain_paint: MilliSecondsBetween is Abs()-based, so a
    // reading stamped a few minutes ahead of this clock read as that many
    // minutes old and lit the overdue badge. Future ages clamp to zero.
    min := Round((Now - d) * MSecsPerDay) div MILLIS_PER_MINUTE;
    if min < 0 then
      min := 0;

    if showTimestamp then
    begin
      timeStr := FormatDateTime('hh:nn', d);
      SetAgoText(timeStr, RS_AGO_TIME_CAPTION);
    end
    else
      // No caption: "3 min" says enough on its own, and the word under it
      // was one thing too many in that corner.
      // Under a minute there is no number worth showing: "0 min" read as a
      // measurement that happened to be zero, where the point is that the
      // value is fresh.
      if min = 0 then
        SetAgoText(RS_LAST_UPDATE_NOW, '')
      else
        SetAgoText(Format(RS_LAST_UPDATE, [min]), '');

    // Between "on time" and the stale threshold there was no cue at all: a
    // reading that should have come at five minutes sat in the same muted
    // tone at ten. Past AGO_OVERDUE_MINUTES the badge turns amber (painted by
    // UpdateUIColors) and the hint says why.
    overdue := min >= AGO_OVERDUE_MINUTES;
    if overdue then
      FAgoBadge.Hint := RS_HINT_AGO_OVERDUE
    else
      FAgoBadge.Hint := RS_HINT_AGO;
    if overdue <> FAgoOverdue then
    begin
      FAgoOverdue := overdue;
      UpdateUIColors;
    end;

    UpdatePredictionTimes;

    predictFuture;
  except
    SetAgoText(RS_COMPUTE_FAILED_AGO, '');
  end;

  // Catch-all activation for the fullscreen clock: covers fullscreen entered
  // behind DoFullScreen's back (e.g. the macOS green button) and the setting
  // being toggled elsewhere. Nearly free — the overlay's own minute gate
  // swallows the call when nothing changed.
  UpdateClockOverlay;

  // The snooze chip in the connection badge has no timer of its own; drop
  // it here once the pause has lapsed.
  if FSnoozeBadgeShown and not AlertsSnoozed then
    RefreshConnectionBadge;
end;

procedure TfBG.tProgressTimer(Sender: TObject);
var
  wantMs, nowSec: integer;
begin
  wantMs := PROGRESS_TICK_MS;
  if Assigned(pbNextProgress) and pbNextProgress.Visible then
  begin
    // Skip frames that would reproduce the last painted image: at 1 Hz the
    // fill often moves less than a pixel per tick (and not at all while both
    // lines sit pegged full waiting on a reading).
    if ProgressFrameChanged then
      pbNextProgress.Repaint;
    UpdateFloatProgress;
    // pbNextProgressPaint sets FProgressPulsing while both fills are full;
    // the pulse needs real frames, the rest of the cycle does not. The
    // reading-arrival drain is shorter and faster still.
    if FProgressDrainFrom > 0 then
      wantMs := PROGRESS_DRAIN_TICK_MS
    else if FProgressPulsing then
      wantMs := PROGRESS_PULSE_MS;
  end;
  if tProgress.Interval <> wantMs then
    tProgress.Interval := wantMs;

  // Drive the wsSoon pulse: 1-second tick is enough for the discrete two-tone
  // alternation in pnWarningPaint to feel like a deliberate alert beat — and
  // repainting that whole card at the pulse rate above would only flicker.
  if Assigned(pnWarning) and pnWarning.Visible and (FWarnSeverity = wsSoon) then
  begin
    nowSec := SecondOf(Now);
    if nowSec <> FWarnPulseSecond then
    begin
      FWarnPulseSecond := nowSec;
      pnWarning.Repaint;
    end;
  end;
end;

// Mirror the bar onto the floating window's slim edge strip. Runs on the
// same tick as the bar itself, so the strip only exists while the progress
// bar feature (main.next_progress) is on — the float has no scheduler of its
// own to drive it. SetNextProgress ignores calls that change nothing.
// The strip is a single line, so it shows the combined 0..2 progress halved —
// still monotone: first half is the cycle, second half the retry window.
procedure TfBG.UpdateFloatProgress;
var
  frac1, frac2: double;
  pulsing, draining: boolean;
begin
  if not (Assigned(fFloat) and fFloat.Visible) then
    Exit;
  if (bgs = nil) or (Length(bgs) = 0) then
    Exit;
  ComputeProgressState(frac1, frac2, pulsing, draining);
  // Colour follows the stage: the cycle colours while the primary line is
  // still filling, the overtime red once the retry window has opened.
  if frac2 > 0 then
    fFloat.SetNextProgress(true, (frac1 + frac2) / 2, ProgressOvertimeColor(pulsing))
  else
    fFloat.SetNextProgress(true, frac1 / 2, ProgressFillColor(frac1, pulsing));
end;

{------------------------------------------------------------------------------
  UpdateClockOverlay
  ------------------
  The clock's slot at the top of the window. Fullscreen shows the time there
  permanently while main.clock is on; in a window the slot is laid out only
  for the clock swap, as the place the two texts trade through.

  Label and timer are created on first need and the timer only runs while the
  slot is in use. A minute gate keeps the 1 s tick nearly free: the clockView
  extension call and the ScaleLbl font search only run on a minute flip, on
  first use, or when the caller says geometry changed (ForceLayout).
------------------------------------------------------------------------------}
procedure TfBG.UpdateClockOverlay(const ForceLayout: boolean);
var
  clockText: string;
  full, wasOn: boolean;
  room: integer;
  {$ifdef TrndiExt}
  ex: boolean;
  {$endif}
begin
  if firstboot or FShuttingDown or FShutdownScreen or (not Assigned(native)) then
    Exit;

  full := IsFullscreenNow;
  if not native.GetBoolSetting('main.clock', false) then
    StopClockSwap;
  if not (native.GetBoolSetting('main.clock', false) and (full or ClockSwapActive)) then
  begin
    if Assigned(lClock) then
      lClock.Visible := false;
    if Assigned(tClockOverlay) then
      tClockOverlay.Enabled := false;
    Exit;
  end;

  if not Assigned(lClock) then
  begin
    lClock := TLabel.Create(Self);
    lClock.Visible := false;
    lClock.Name := 'lClock'; // gives it a ux.labels.lclock.scale hook
    lClock.Parent := Self;
    lClock.Transparent := true;
    lClock.PopupMenu := pmSettings; // right-click keeps working on the clock
  end;
  if not Assigned(tClockOverlay) then
  begin
    tClockOverlay := TTimer.Create(Self);
    tClockOverlay.Enabled := false;
    tClockOverlay.Interval := 1000;
    tClockOverlay.OnTimer := @tClockOverlayTimer;
  end;
  wasOn := tClockOverlay.Enabled;
  tClockOverlay.Enabled := true;
  // During the swap the time is drawn by PaintClockSwap instead.
  lClock.Visible := full and not ClockSwapActive;

  if wasOn and (FClockOverlayMinute = MinuteOf(Now)) and (not ForceLayout) then
    Exit;
  FClockOverlayMinute := MinuteOf(Now);

  {$ifdef TrndiExt}
  // Also fall back when clockView exists but returned no text (undefined/'')
  clockText := callFuncWithBGReadings('clockView', [DateTimeToStr(Now)], ex);
  if (not ex) or (clockText = '') then
    clockText := FormatDateTime(FormatSettings.ShortTimeFormat, Now);
  {$else}
  clockText := FormatDateTime(FormatSettings.ShortTimeFormat, Now);
  {$endif}
  lClock.Caption := clockText;

  // Top-center band, same strip the age (left) and TIR (right) badges occupy;
  // the font mirrors the age badge so UpdateUIColors' color choices carry over.
  // A narrow window may leave less than a quarter between the two badges.
  room := ClientWidth div 4;
  if FAgoBadge.Visible then
    room := Min(room, ClientWidth - 2 * (FAgoBadge.Left + FAgoBadge.Width) - 8);
  if FTirBadge.Visible then
    room := Min(room, 2 * FTirBadge.Left - ClientWidth - 8);
  lClock.Width := Max(room, Scale96ToForm(40));
  lClock.Height := ClientHeight div 9;
  lClock.Top := TitleBarOffset + 1 + IfThen(pnOffRange.Visible, pnOffRange.Height, 3);
  lClock.Font.Assign(FAgoBadge.Font);
  ScaleLbl(lClock, taCenter, tlCenter, true); // force-shows the label
  lClock.Visible := full and not ClockSwapActive;
  lClock.Left := (ClientWidth - lClock.Width) div 2;
  lClock.BringToFront;

  if ClockSwapActive then
  begin
    HideArrowForClockSwap;
    lVal.Invalidate;
  end;
end;

procedure TfBG.tClockOverlayTimer(Sender: TObject);
begin
  UpdateClockOverlay;
end;

// The reading keeps the hero place for clockInterval, then the clock has it
// for clockDisplay. Same cycle in a window and in fullscreen.
procedure TfBG.tClockTimer(Sender: TObject);
begin
  tClock.Enabled := false;
  SetClockSwap(not FClockSwapOn);
  if FClockSwapOn then
    tClock.Interval := clockDisplay
  else
    tClock.Interval := clockInterval;
  tClock.Enabled := true;
end;

// The clock swap: the clock grows out of its slot at the top into the hero
// place while the reading shrinks into the slot, then the reverse. The
// reading is thus never off screen, which is what lets fullscreen take part.
// lVal only lends its canvas -- its caption stays the reading, so speech, the
// badge, the float window and alerts never pick up the time by mistake.
function TfBG.ClockSwapActive: boolean;
begin
  Result := Assigned(tClockSwap) and Assigned(lVal.OnOverridePaint);
end;

function TfBG.ClockSwapPosition: double;
var
  t: double;
begin
  t := Min(1.0, (GetTickCount64 - FClockSwapStart) / CLOCK_SWAP_MS);
  t := t * t * (3 - 2 * t);
  Result := FClockSwapFrom + (Ord(FClockSwapOn) - FClockSwapFrom) * t;
end;

procedure TfBG.SetClockSwap(AOn: boolean);
begin
  if AOn = FClockSwapOn then
    Exit;
  if AOn then
  begin
    // Nothing to trade with, or the stale card owns the hero.
    if firstboot or FShuttingDown or FShutdownScreen or FTrendDataStale
      or (Length(bgs) = 0) or (lVal.Caption = '') or (not lVal.Visible)
      or (WindowState = wsMinimized) then
      Exit;
    if tClockSwap = nil then
    begin
      tClockSwap := TTimer.Create(Self);
      tClockSwap.Enabled := false;
      tClockSwap.Interval := CLOCK_SWAP_TICK_MS;
      tClockSwap.OnTimer := @tClockSwapTimer;
    end;
  end;

  // A move still under way turns round where it is.
  if ClockSwapActive then
    FClockSwapFrom := ClockSwapPosition
  else
    FClockSwapFrom := 0;
  FClockSwapOn := AOn;
  FClockSwapStart := GetTickCount64;
  lVal.OnOverridePaint := @PaintClockSwap;
  UpdateClockOverlay(true);
  if ClockSwapActive then // UpdateClockOverlay stops it when main.clock is off
    tClockSwap.Enabled := true;
end;

procedure TfBG.StopClockSwap;
begin
  FClockSwapOn := false;
  if not ClockSwapActive then
    Exit;
  tClockSwap.Enabled := false;
  lVal.OnOverridePaint := nil;
  tClock.Interval := clockInterval;
  if FShuttingDown or FShutdownScreen then
    Exit;
  if RotatingArrow and Assigned(FTrendArrow) then
    FTrendArrow.Visible := not FTrendDataStale
  else
    lArrow.Visible := true;
  if Assigned(lClock) then
    lClock.Visible := IsFullscreenNow;
end;

procedure TfBG.HideArrowForClockSwap;
begin
  // A trend arrow behind the time would read as belonging to it.
  if not ClockSwapActive then
    Exit;
  lArrow.Visible := false;
  if Assigned(FTrendArrow) then
    FTrendArrow.Visible := false;
end;

procedure TfBG.tClockSwapTimer(Sender: TObject);
begin
  if FShuttingDown or FShutdownScreen then
  begin
    tClockSwap.Enabled := false;
    Exit;
  end;
  if GetTickCount64 - FClockSwapStart >= CLOCK_SWAP_MS then
  begin
    tClockSwap.Enabled := false;
    if not FClockSwapOn then
    begin
      StopClockSwap;
      Exit;
    end;
  end;
  lVal.Invalidate;
end;

// One frame. Sizes move geometrically, so the change looks even at both ends
// and both texts are modest when they pass; each swings out to its own side
// just far enough not to run through the other.
procedure TfBG.PaintClockSwap(Sender: TObject);
const
  REF_HEIGHT = 100; // Font height the texts are measured at
var
  c: TCanvas;
  pos, swing, sep: double;
  slotX, slotY, heroX, heroY, valH, clockH, valW, clockW: integer;
  heroH, slotH, clockHeroH: integer;
  clockText: string;

  // Sets AFont on the canvas, sized so a line of AText is AHeight tall.
  procedure UseFont(AFont: TFont; const AText: string; AHeight: integer);
  begin
    c.Font.Assign(AFont);
    c.Font.Height := -REF_HEIGHT;
    c.Font.Height := -Max(1, Round(REF_HEIGHT * AHeight /
      Max(1, c.TextHeight(AText))));
  end;

  function Mix(a, b: integer; t: double): integer;
  begin
    Result := Round(a + (b - a) * t);
  end;

  function MixSize(a, b: integer; t: double): integer;
  begin
    Result := Round(a * Power(b / a, t));
  end;

  function ClockFont: TFont;
  begin
    if pos < 0.5 then
      Result := lClock.Font
    else
      Result := lVal.Font;
  end;

begin
  if not Assigned(lClock) then
    Exit;
  c := lVal.Canvas;
  pos := ClockSwapPosition;
  clockText := lClock.Caption;

  if not lVal.Transparent then
  begin
    c.Brush.Style := bsSolid;
    c.Brush.Color := lVal.Color;
    c.FillRect(0, 0, lVal.Width, lVal.Height);
  end;

  c.Font.Assign(lVal.Font);
  heroH := Max(1, c.TextHeight(lVal.Caption));
  c.Font.Height := -REF_HEIGHT;
  // The time is usually the longer text, so it may have to be smaller.
  clockHeroH := Max(1, Min(heroH, Trunc(c.TextHeight(clockText) * 0.94 * lVal.Width /
    Max(1, TLabel.TabularTextWidth(c, clockText)))));
  c.Font.Assign(lClock.Font);
  slotH := Max(1, c.TextHeight(clockText));

  heroX := lVal.Width div 2;
  heroY := lVal.Height div 2;
  slotX := lClock.Left + lClock.Width div 2 - lVal.Left;
  slotY := lClock.Top + lClock.Height div 2 - lVal.Top;

  valH := MixSize(heroH, slotH, pos);
  clockH := MixSize(slotH, clockHeroH, pos);
  UseFont(lVal.Font, lVal.Caption, valH);
  valW := TLabel.TabularTextWidth(c, lVal.Caption);
  UseFont(ClockFont, clockText, clockH);
  clockW := TLabel.TabularTextWidth(c, clockText);

  // Flatter than a plain sine: they must stay apart until one is above the other.
  swing := Power(Max(0.0, Sin(Pi * pos)), 0.6);
  sep := ((valW + clockW) / 2 + Min(valH, clockH) / 3) * swing;

  UseFont(lVal.Font, lVal.Caption, valH);
  c.Font.Color := lVal.Font.Color;
  lVal.PaintTextCentered(Mix(heroX, slotX, pos) + Round(sep / 2),
    Mix(heroY, slotY, pos), lVal.Caption);

  UseFont(ClockFont, clockText, clockH);
  c.Font.Color := BlendColors(lVal.Font.Color, lClock.Font.Color, pos);
  // In a window the slot is empty at rest, so the time fades in from it.
  if not IsFullscreenNow then
    c.Font.Color := BlendColors(c.Font.Color, fBG.Color, Min(1.0, pos * 3));
  lVal.PaintTextCentered(Mix(slotX, heroX, pos) - Round(sep / 2),
    Mix(slotY, heroY, pos), clockText);
end;

procedure TfBG.tEdgesTimer(Sender: TObject);
begin

end;

procedure TfBG.tInitTimer(Sender: TObject);
begin
  tInit.Enabled := false;
  self.Width := self.Width + 1;
end;

procedure TfBG.tPingTimer(Sender: TObject);
begin
  if FShuttingDown then
    Exit;
  tPing.Enabled := false;
  if Sender = miDNS then
  begin
    if Assigned(FConnectivityThread) then
    begin
      if not FConnectivityThread.Finished then
      begin
        tPing.Enabled := true;
        Exit;
      end;
      SafeThreadJoin(FConnectivityThread);
      FreeAndNil(FConnectivityThread);
    end;
    FConnectivityThread := TConnectivityCheckThread.Create(Self, true)
  end
  else
  begin
    if Assigned(FPingThread) then
    begin
      if not FPingThread.Finished then
      begin
        tPing.Enabled := true;
        Exit;
      end;
      SafeThreadJoin(FPingThread);
      FreeAndNil(FPingThread);
    end;
    FPingThread := TConnectivityCheckThread.Create(Self, false);
  end;
end;

procedure TfBG.tResizeTimer(Sender: TObject);
var
  resizeWarnTint: TColor;
  resizeWarnAlpha: byte;
  resizeWarnLayout: TWarnLayout;
begin
  tResize.Enabled := false;

  // A minimized window cannot be measured. lVal carries OptimalFill, so its on
  // screen size is LCL's AdjustFontForOptimalFill result, not the Font.Size
  // ScaleLbl writes below -- and AdjustFontForOptimalFill measures through
  // GetDC(Parent.Handle), which has no live window context while the form sits
  // in the macOS Dock. It then bails out and leaves ScaleLbl's much smaller
  // value on the label. Deminiaturizing does not repair it: Cocoa reports
  // SIZE_RESTORED with unchanged bounds, TWinControl.WMSize skips the bounds
  // update, so no DoSetBounds and no second fill pass ever runs. Defer the
  // whole relayout to FormWindowStateChange instead.
  if WindowState = wsMinimized then
  begin
    FResizePending := true;
    Exit;
  end;

  if DraggingWin then
  begin
    if pnWarning.Visible then
    begin
      fixWarningPanel;
      GetWarnSeverityVisual(FWarnSeverity, resizeWarnTint, resizeWarnAlpha, resizeWarnLayout);
      ApplyAlphaControl(pnWarning, resizeWarnAlpha);
    end;
    Exit;
  end;

  // A relayout renders markers: drop the shared expanded-value state so the
  // layout pass sizes every dot as a circle again.
  FDotsExpanded := false;

  if not Assigned(api) then
  begin
    // No backend was created at boot — the window is showing the Setup
    // screen, whose layout still has to track the window size.
    if firstboot then
      LayoutSetupScreen;
    Exit;
  end;

  UpdateApiInformation;

  // Skip the dot/graph/TIR relayout when there's nothing to draw. Previously
  // this gate read `api.active`, which fired a synchronous HTTP fetch on every
  // resize tick — wrong place to do I/O. `bgs` already reflects the latest
  // applied readings; if it's empty we have nothing to lay out.
  if Length(bgs) = 0 then
  begin
    // The no-reading card is up exactly when bgs is empty, and it sizes both
    // itself and the '--' above it from the form. Without this a maximize or
    // restore left them at the old window's size and position.
    if pnWarning.Visible then
      fixWarningPanel;
    Exit;
  end;

  ResizeUIElements;

  UpdateTrendDots;

  fixWarningPanel;
end;

procedure TfBG.UpdateApiInformation;
begin
  // The thresholds are initCGMCore's placeholders until the boot worker has
  // connected; ApplyConnectedApi calls back in once they are real.
  if FBootConnectPending then
    Exit;
  miHi.Caption := Format(RS_HI_LEVEL, [api.cgmHi * BG_CONVERTIONS[un][mgdl]]);
  miLo.Caption := Format(RS_LO_LEVEL, [api.cgmLo * BG_CONVERTIONS[un][mgdl]]);

  if api.cgmRangeHi <> 500 then
    miRangeHi.Caption := Format(RS_RANGE_HI, [api.cgmRangeHi * BG_CONVERTIONS[un][mgdl]])
  else
    miRangeHi.Caption := RS_RANGE_HI_UNSUPPORTED;

  if api.cgmRangeLo <> 0 then
    miRangeLo.Caption := Format(RS_RANGE_LO, [api.cgmRangeLo * BG_CONVERTIONS[un][mgdl]])
  else
  begin
    miRangeLo.Caption := RS_RANGE_LO_UNSUPPORTED;
    // cgmRangeLo is still the disabled sentinel before the first fetch has
    // connected and pulled thresholds — the boot-time resize tick lands here
    // and must not clobber the user's ux.range_color preference. Only force
    // the feature off once the backend has actually delivered data and the
    // sentinel means "unsupported" rather than "not loaded yet".
    if api.active then
      UseRangeColor := false;
  end;
end;

procedure TfBG.nextProgressChange;
begin
  if not Assigned(pbNextProgress) then
    Exit;

  FTirBadge.Left := fBG.Width - FTirBadge.Width - pbNextProgress.Width - 5;
end;

procedure TfBG.SetAgoText(const AValue, ACaption: string);
begin
  if not Assigned(FAgoBadge) then
    Exit;
  FAgoBadge.RangeCaption := ACaption;
  FAgoBadge.SetState(-1, AValue, '');
  LayoutAgoBadge;
end;

procedure TfBG.LayoutAgoBadge;
var
  maxW, maxH, padding, lo, hi, mid, best, w, h: integer;
  scaleFactor: single;
  bmp: TBitmap;
begin
  if not Assigned(FAgoBadge) then
    Exit;

  // The same box ScaleLbl fitted lAgo into: half the width, a ninth of the
  // height, scaled by the ux.labels.lago.scale hook (see guides/Hacks.md).
  // The margin mirrors the TIR badge's on the other side — the progress
  // bar's width plus five — so the two sit the same distance from their
  // edges, and the age stays clear of the bar when it is on.
  padding := pbNextProgress.Width + 5;
  maxW := ClientWidth div 2 - padding - 4;
  maxH := ClientHeight div 9 - 4;
  scaleFactor := native.GetFloatSetting('ux.labels.' + LowerCase(FAgoBadge.Name) + '.scale', 1);
  if (scaleFactor > 0) and (scaleFactor <> 1) then
  begin
    maxW := Min(ClientWidth, Round(maxW * scaleFactor));
    maxH := Min(ClientHeight, Round(maxH * scaleFactor));
  end;

  bmp := TBitmap.Create;
  try
    bmp.SetSize(1, 1);
    // Largest point size whose value text fits the box — the band's font.
    // Only the value takes part: the caption under it sizes itself.
    if FAgoBadge.Caption <> '' then
    begin
      bmp.Canvas.Font.Assign(FAgoBadge.Font);
      best := 1;
      lo := 1;
      hi := 150;
      while lo <= hi do
      begin
        mid := (lo + hi) div 2;
        bmp.Canvas.Font.Size := mid;
        if (bmp.Canvas.TextWidth(FAgoBadge.Caption) <= maxW) and
          (bmp.Canvas.TextHeight(FAgoBadge.Caption) <= maxH) then
        begin
          best := mid;
          lo := mid + 1;
        end
        else
          hi := mid - 1;
      end;
      FAgoBadge.Font.Size := best;
    end;
    FAgoBadge.PreferredSize(bmp.Canvas, 0, w, h);
  finally
    bmp.Free;
  end;

  FAgoBadge.SetBounds(padding,
    TitleBarOffset + 1 + IfThen(pnOffRange.Visible, pnOffRange.Height, 3), w, h);
  // Re-shown here after the resize handler hid it, as ScaleLbl did.
  FAgoBadge.Visible := FAgoBadge.Caption <> '';
  FAgoBadge.BringToFront;

  // The TIR badge copies this font, so it has to follow a refit.
  LayoutTirBadge;
end;

procedure TfBG.LayoutTirBadge;
var
  w, h: integer;
begin
  if not Assigned(FTirBadge) then
    Exit;
  // Same face as the age badge on the other side of the band; the badge
  // derives its caption size from it. Measure on a temp TBitmap — a control
  // canvas outside paint SIGABRTs on Cocoa.
  FTirBadge.Font := FAgoBadge.Font;
  with TBitmap.Create do
  try
    SetSize(1, 1);
    // At most half the window: the "ago" label owns the other half of the
    // band, and the off-range banner sits between them.
    FTirBadge.PreferredSize(Canvas, ClientWidth div 2 - pbNextProgress.Width - 5, w, h);
  finally
    Free;
  end;
  {$ifdef LCLQt6}
  if isWSL then // isWSL is always false off Linux (base DetectWSL stub)
    w := 50;
  {$endif}
  FTirBadge.SetBounds(fBG.Width - w - pbNextProgress.Width - 5, TitleBarOffset, w, h);
  // The resize handler hides the badge along with the age badge while the window is
  // being resized; ScaleLbl used to force the label back on, so this layout
  // pass has to do the same — unless there is nothing to show (stale data).
  FTirBadge.Visible := FTirBadge.Caption <> '';
  FTirBadge.BringToFront;
end;

// The strip fits its own text to whatever box it gets, so this only decides
// how much of the corner the forecast may take: two rows' worth in full mode,
// the user-picked arrow size in short mode. ux.labels.lpredict.scale scales
// the box like it scaled the label (see guides/Hacks.md).
procedure TfBG.LayoutPredictionStrip;
const
  PRED_WIDTH_NUM: array[1..3] of integer = (6, 8, 9);
  PRED_HEIGHT_NUM: array[1..3] of integer = (2, 3, 4);
var
  size, w, h: integer;
  scaleFactor: single;
begin
  if not (Assigned(FPredictStrip) and FPredictStrip.Visible) then
    Exit;

  if PredictShortMode then
  begin
    size := Max(Min(PredictShortSize, 3), 1);
    // The largest short-prediction size gets a bold face so the glyph keeps
    // its weight at the bigger footprint.
    FPredictStrip.Bold := size >= 3;
    w := (ClientWidth * PRED_WIDTH_NUM[size]) div 12;
    h := (ClientHeight * PRED_HEIGHT_NUM[size]) div 12;
    // With the countdown and value the cell is two rows and about twice as
    // wide as a lone arrow — but not as tall as the arrow-only box, whose
    // full height would push the header up into the trend dots.
    if PredictShortShowValue then
    begin
      w := w * 2;
      h := (h * 2) div 3;
    end;
  end
  else
  begin
    FPredictStrip.Bold := false;
    w := (ClientWidth * 2) div 5;
    h := ClientHeight div 8;
  end;

  scaleFactor := native.GetFloatSetting('ux.labels.' + LowerCase(FPredictStrip.Name) + '.scale', 1);
  if scaleFactor > 0 then
  begin
    w := Min(ClientWidth, Round(w * scaleFactor));
    h := Min(ClientHeight, Round(h * scaleFactor));
  end;

  // Content hugs the corner unless the difference label is right-aligned
  // there too, in which case it centres within its box like the label did.
  if DIFF_ALIGN = taRightJustify then
    FPredictStrip.Alignment := taCenter
  else
    FPredictStrip.Alignment := taRightJustify;

  FPredictStrip.SetBounds(ClientWidth - w - 5, ClientHeight - h - 5, w, h);
end;

procedure TfBG.ResizeUIElements;
begin
  pnOffReading.Height := ClientHeight;
  pnOffReading.ClientWidth := ClientWidth div 35;

  // Everything anchored to the top edge sits below the drawn title bar when
  // one is active (TitleBarOffset is 0 otherwise).
  pnOffRange.Top := TitleBarOffset;
  pnOffRange.Height := ClientHeight div 10;

  pnOffRange.Font.Size := 7 + pnOffRange.Height div 5;

  CenterPanelToCaption(pnOffRange);
  pnOffRangeBar.Top := TitleBarOffset;
  pnOffRangeBar.Height := pnOffRange.Height div 4;
  pnOffRangeBar.Width := ClientWidth + 10;

  ScaleLbl(lVal);

  LayoutDeltaPill;

  LayoutAgoBadge;

  lArrow.Height := ClientHeight;
  lArrow.Width := ClientWidth;
  lArrow.left := 0;
  lArrow.top := 0;
  ScaleLbl(lArrow);
  // Keep the rotating arrow overlay tracking lArrow's bounds. ScaleLbl force-
  // shows lArrow, so re-hide the glyph while the vector arrow is active —
  // otherwise both the glyph and the rotating arrow draw ("two shafts").
  if Assigned(FTrendArrow) then
  begin
    FTrendArrow.BoundsRect := lArrow.BoundsRect;
    // Stale data has no current direction to point in. ApplyStaleDisplayState
    // hides the overlay when the outage starts; without this gate the next
    // resize would hand it straight back, since RotatingArrow alone says
    // nothing about whether the reading it points at is still current.
    if FTrendDataStale then
      FTrendArrow.Visible := false
    else
    if RotatingArrow then
    begin
      lArrow.Visible := false;
      FTrendArrow.Visible := true;
    end;
  end;

  LayoutTirBadge;

  lArrow.OptimalFill := true;

  pnMultiUser.Width := min(max(clientwidth div 30, 5), 50);
  pnMultiUser.Height := clientheight - TitleBarOffset;
  pnMultiUser.top := TitleBarOffset;
  pnMultiUser.left := 0;

  LayoutPredictionStrip;
  nextProgressChange;

  // The drawn title bar and its resize grips must stay above the controls the
  // BringToFront calls in this pass may have raised over them.
  if Assigned(FTitleBar) then
    FTitleBar.BringToFront;
  if Assigned(FWindowGrips) then
    FWindowGrips.EnsureOnTop;

  // Keep the fullscreen clock's band and font in step with the labels that
  // were just re-laid out (it mirrors lAgo's font).
  UpdateClockOverlay(true);
end;

function TfBG.DeltaChevronShown: boolean;
begin
  // Not from the caption: ProcessCurrentReading asks before it writes the
  // text, since the text loses its sign when the chevron carries it. High
  // contrast draws neither pill nor chevron, so the sign stays in the text.
  // A flat rate gets no glyph either: the dash that stood for it, beside a
  // magnitude stripped of its sign, read as a minus -- a rising "+0,2"
  // showed as "- 0,2". Flat keeps its signed text instead.
  Result := FDiffRateKnown and (not FTrendDataStale) and
    (not native.GetBoolSetting('main.high_contrast', false)) and
    (CalculateTrendFromDelta(FDiffRateMgdl) in [TdDoubleUp, TdSingleUp,
    TdFortyFiveUp, TdFortyFiveDown, TdSingleDown, TdDoubleDown]);
end;

// The delta used to run along the bottom edge, a window's height away from the
// number it qualifies. It now hangs just under the reading's baseline, so the
// two read as one group, and its box is shifted to leave room for the chevron
// PaintDeltaPill draws on its left -- the text plus glyph stay centred (or
// hug the chosen edge) as a unit. The box keeps the old strip's height so the
// fitted font size is unchanged.
procedure TfBG.LayoutDeltaPill;
var
  bmp: TBitmap;
  tm: TLCLTextMetric;
  th, asc, textTop, pillTop, gapBelow, chev, gap, bottomPad, reserve: integer;
begin
  lDiff.Height := (ClientHeight div 9) - 10;
  lDiff.Left := 0;
  // Chevron room is taken off the box *before* ScaleLbl fits the caption, or
  // the fit could use the full width and the shift below would push the box
  // past the client edge. The exact chevron size follows from the fitted
  // text height, which is not known yet; the box height bounds it (ScaleLbl
  // fits the text inside Height - 4), so reserve for that.
  reserve := 0;
  if DeltaChevronShown then
    reserve := Round(lDiff.Height * DELTA_CHEVRON_FRAC) +
      Max(3, lDiff.Height div 4) + 1;
  lDiff.Width := ClientWidth - reserve;
  pillTop := ClientHeight - lDiff.Height + 1;   // the old bottom strip, the fallback

  // Measure on a bitmap: a label's canvas is unsafe outside paint on Cocoa
  // (see ScaleLbl). The reading is a single line centred in lVal, so its
  // baseline is the centred line's top plus the font's ascent; when the
  // widgetset reports no metrics, four fifths of the line height is close for
  // every face the app ships with.
  bmp := TBitmap.Create;
  try
    bmp.SetSize(1, 1);
    bmp.Canvas.Font.Assign(lVal.Font);
    th := 0;
    if lVal.Caption <> '' then
      th := bmp.Canvas.TextHeight(lVal.Caption);
    if th > 0 then
    begin
      if bmp.Canvas.GetTextMetrics(tm) and (tm.Ascender > 0) and
        (tm.Ascender <= th) then
        asc := tm.Ascender
      else
        asc := Round(th * 0.8);
      textTop := lVal.Top + (lVal.Height - th) div 2;
      // The pill's upper padding reaches above the text box, so the gap
      // leaves room for it and a little air besides.
      gapBelow := Round(lDiff.Height * DELTA_PILL_PAD_Y) + Scale96ToForm(6);
      pillTop := textTop + asc + gapBelow;
      // Never off the bottom (the pill's lower padding needs its own room),
      // never up among the digits on a squat window.
      bottomPad := Round(lDiff.Height * DELTA_PILL_PAD_Y) + Scale96ToForm(4);
      pillTop := Min(pillTop, ClientHeight - lDiff.Height - bottomPad);
      pillTop := Max(pillTop, ClientHeight div 2);
    end;
  finally
    bmp.Free;
  end;
  lDiff.Top := pillTop;
  ScaleLbl(lDiff, DIFF_ALIGN, tlCenter, true, 10);

  // Chevron room, from the size ScaleLbl settled on. The label paints its
  // text centred/edge-aligned in its own box, so moving the box is how the
  // group (chevron + gap + text) ends up where the text alone used to be.
  if (not DeltaChevronShown) or (lDiff.Caption = '') then
    Exit;
  bmp := TBitmap.Create;
  try
    bmp.SetSize(1, 1);
    bmp.Canvas.Font.Assign(lDiff.Font);
    th := bmp.Canvas.TextHeight(lDiff.Caption);
  finally
    bmp.Free;
  end;
  chev := Round(th * DELTA_CHEVRON_FRAC);
  gap := Max(3, th div 4);
  // chev + gap <= reserve, so none of these leaves the client area.
  case lDiff.Alignment of
  taLeftJustify:
    lDiff.Left := lDiff.Left + chev + gap;
  taRightJustify:
    // Hand the reserved width back on the right so the text keeps its old
    // right margin; the chevron takes the room on the text's left.
    lDiff.Left := lDiff.Left + reserve;
  else
    // Centre the group, not the text: the box's centre sits half a chevron
    // right of the window's.
    lDiff.Left := (ClientWidth - lDiff.Width) div 2 + (chev + gap) div 2;
  end;
end;

procedure TfBG.ScaleLbl(ALabel: TLabel; customAl: TAlignment = taCenter;
customTl: TTextLayout = tlCenter; allowCustom: boolean = true; padding: integer = 0);
var
  Low, High, Mid, i, pW, pH: integer;
  MaxWidth, MaxHeight: integer;
  TextWidth, TextHeight: integer;
  OptimalSize: integer;
  scaleFactor: single;
  oldW, oldH: integer;
  bmp: TBitmap;
begin
  if not ALabel.Visible then
    ALabel.Visible := true;

  if ALabel.Caption = '' then
    Exit;

  if (ALabel.Width <= 0) or (ALabel.Height <= 0) then
  begin
    ALabel.Width := 250;
    ALabel.Height := 250;
  end;

  if allowCustom then
  begin
    scaleFactor := native.GetFloatSetting('ux.labels.' + LowerCase(ALabel.Name) + '.scale', 1);
    if scaleFactor <= 0 then
      scaleFactor := 1;
    if scaleFactor <> 1 then
    begin
      oldW := ALabel.Width;
      oldH := ALabel.Height;
      ALabel.Width  := round(oldW * scaleFactor);
      ALabel.Height := round(oldH * scaleFactor);
      ALabel.Left := ALabel.Left - (ALabel.Width - oldW) div 2;
      ALabel.Top  := ALabel.Top  - (ALabel.Height - oldH) div 2;
      if Assigned(ALabel.Parent) then
      begin
        pW := ALabel.Parent.ClientWidth;
        pH := ALabel.Parent.ClientHeight;

        if ALabel.Width > pW then
          ALabel.Width := pW;
        if ALabel.Height > pH then
          ALabel.Height := pH;

        if ALabel.Left < 0 then
          ALabel.Left := 0;
        if ALabel.Left + ALabel.Width > pW then
          ALabel.Left := Max(0, (pW - ALabel.Width) div 2);

        if ALabel.Top < 0 then
          ALabel.Top := 0;
        if ALabel.Top + ALabel.Height > pH then
          ALabel.Top := pH - ALabel.Height;
      end;
    end;
  end;

  ALabel.AutoSize := false;
  ALabel.WordWrap := false;
  ALabel.Alignment := customAl;
  ALabel.Layout := customTl;

  if ALabel.Font.Color = ALabel.Color then
    ALabel.Font.Color := clBlack;

  MaxWidth := ALabel.Width - 4;
  MaxHeight := ALabel.Height - 4;

  Low := 1;
  High := 150;
  OptimalSize := 1;

  // Measure on a temp TBitmap. TLabel.Canvas outside paint is unsafe on the
  // Cocoa widgetset (TCocoaContext.SetAntialiasing SIGABRTs on a nil ctx).
  bmp := TBitmap.Create;
  try
    bmp.SetSize(1, 1);
    bmp.Canvas.Font.Assign(ALabel.Font);

    while Low <= High do
    begin
      Mid := (Low + High) div 2;
      bmp.Canvas.Font.Size := Mid;

      // A tabular label paints its digits in equal cells, which run wider
      // than the proportional text whenever a narrow digit is in the number;
      // fit that width, or the cells will not fit and it falls back to
      // proportional exactly when it matters.
      if ALabel.TabularDigits then
        TextWidth := TLabel.TabularTextWidth(bmp.Canvas, ALabel.Caption)
      else
        TextWidth := bmp.Canvas.TextWidth(ALabel.Caption);
      TextHeight := bmp.Canvas.TextHeight(ALabel.Caption);

      if (TextWidth <= MaxWidth) and (TextHeight <= MaxHeight) then
      begin
        OptimalSize := Mid;
        Low := Mid + 1;
      end
      else
        High := Mid - 1;
    end;

    ALabel.Font.Size := OptimalSize;
    bmp.Canvas.Font.Size := OptimalSize;
    if ALabel.TabularDigits then
      TextWidth := TLabel.TabularTextWidth(bmp.Canvas, ALabel.Caption)
    else
      TextWidth := bmp.Canvas.TextWidth(ALabel.Caption);
    TextHeight := bmp.Canvas.TextHeight(ALabel.Caption);
    while ((TextWidth > MaxWidth) or (TextHeight > MaxHeight)) and (ALabel.Font.Size > 1) do
    begin
      i := ALabel.Font.Size;
      Dec(i);
      ALabel.Font.Size := i;
      bmp.Canvas.Font.Size := i;
      if ALabel.TabularDigits then
        TextWidth := TLabel.TabularTextWidth(bmp.Canvas, ALabel.Caption)
      else
        TextWidth := bmp.Canvas.TextWidth(ALabel.Caption);
      TextHeight := bmp.Canvas.TextHeight(ALabel.Caption);
    end;
  finally
    bmp.Free;
  end;

  oldW := ALabel.Width;
  ALabel.width := ALabel.Width - padding*2;
  if customAl <> taCenter then
    ALabel.left := ALabel.left + padding
  else
    ALabel.left := ALabel.left + ((oldW - ALabel.Width) div 2);

  ALabel.Refresh;
end;

// Update remote on timer
procedure TfBG.tMainTimer(Sender: TObject);
var
  wantMs: int64;
begin
  // Re-tune the repeating cadence from the newest reading's age on every tick.
  // SetNextUpdateTimer only runs on the fresh path (ApplyFetchedReadings bails
  // before it when data is stale), so without this the rapid-poll cadence
  // could neither engage during an outage nor stand down once the outage has
  // outgrown RAPID_POLL_MAX_OVERDUE_MS — the timer would just repeat whatever
  // interval was programmed last. Assigning Interval mid-tick restarts the
  // countdown from now, which is exactly the schedule FNextFetchAt records.
  if Length(bgs) > 0 then
  begin
    wantMs := NextFetchIntervalMs(lastReading.date);
    if tMain.Interval <> wantMs then
      tMain.Interval := wantMs;
  end;

  // tMain repeats, so the next attempt is one interval out from here. Recorded
  // for the stale card's countdown (a TTimer exposes no "time remaining");
  // SetNextUpdateTimer overwrites it with the resynced time if data lands.
  FNextFetchAt := IncMilliSecond(Now, tMain.Interval);
  updateReading;
  {$ifdef TrndiExt}
  callFuncWithBGReadings('updateCallback', [DateTimeToStr(Now)]);
  {$endif}
end;

// Fired by trndi.native when the OS reports a resume-from-sleep event.
// Always invoked on the main thread (platform units marshal via
// Application.QueueAsyncCall). Forces the next fetch to bypass the cache
// and kicks updateReading immediately. The network may not be ready yet
// (Wi-Fi reassociation takes a few seconds on resume); the fetch worker
// handles failures, and the existing tMain/tMissed cadence retries
// shortly after.
procedure TfBG.OnSystemWake;
begin
  if FShuttingDown then
    Exit;
  TrndiDLog('OnSystemWake: OS reported resume-from-sleep — forcing refresh');
  // The desktop theme may have flipped while asleep (scheduled dark mode);
  // the next setColorMode should ask again rather than trust the cache.
  TrndiNative.InvalidateThemeCache;
  FForceRefresh := true;
  {$ifdef TrndiExt}
  callFunc('wakeCallback', []);
  {$endif}
  if firstboot then
    Exit;
  updateReading;
end;

// Fired by trndi.native when the user clicks one of Trndi's notifications:
// bring the main window back. Invoked on the main thread. On Wayland the
// platform layer has already exported the server's activation token (when
// one was provided), so the focus request can actually take effect.
procedure TfBG.OnNoticeClick;
begin
  if FShuttingDown then
    Exit;
  if WindowState = wsMinimized then
    WindowState := wsNormal;
  Show;
  BringToFront;
end;

// Ticks once a second for as long as data is stale. The age and the retry
// countdown live on the status card, so this just asks the card to recompute
// its captions (and to re-lay out if the outage crossed an escalation
// boundary) — see RefreshStaleCard.
procedure TfBG.tMissedTimer(Sender: TObject);
begin
  if firstboot then
    exit;

  RefreshStaleCard;
  // The graph has to age with the card: without this the last dot stays parked
  // in the newest slot for the whole outage. Self-limiting — the call is a
  // no-op until the slot grid crosses an INTERVAL_MINUTES boundary.
  RefreshStaleTrendDots;
end;

procedure TfBG.tSetupTimer(Sender: TObject);
begin
  tSetup.Enabled := false;
  UpdateUIColors;
end;

{------------------------------------------------------------------------------
  RetireOneShotTimer
  ------------------
  Stand a fired one-shot timer down: disable it and drop the reference, but do
  not free it.

  Every caller runs from inside the timer's own OnTimer. Freeing a TTimer there
  destroys the widgetset timer object whose callback is still on the stack - on
  Qt6 that is a C++ hook whose slot is mid-execution - and control then returns
  into memory nobody owns. The platform units learned this the hard way in
  StopBadgeFlash; this is the same rule for the form's own timers.

  The reference is cleared because the create-once gates around these timers
  test it, and because a stale pointer to a retired timer is worth nothing.
  Freeing is left to the form, which owns every one of them.
 ------------------------------------------------------------------------------}
procedure TfBG.RetireOneShotTimer(var ATimer: TTimer);
begin
  if not Assigned(ATimer) then
    Exit;
  ATimer.Enabled := false;
  ATimer := nil;
end;

// Fires once shortly after the main form is shown. Performs the synchronous
// GitHub releases lookup off the FormShow critical path so the form's first
// paint isn't blocked by network latency.
procedure TfBG.tUpdateCheckTimer(Sender: TObject);
begin
  RetireOneShotTimer(tUpdateCheck);
  // Skip the blocking HTTPS call if the form is tearing down — the
  // ProcessMessages pumps inside ShutdownBackgroundThreads can otherwise
  // dispatch this WM_TIMER and stall shutdown on a synchronous network
  // call.
  if FShuttingDown then
    Exit;
  CheckForUpdates;
end;

// One-shot kiosk activation (--kiosk): enter fullscreen and hold the
// platform's keep-awake inhibition. Runs shortly after FormShow so the WM has
// finished mapping the window before DoFullScreen flips BorderStyle and
// WindowState. DoFullScreen is a toggle, so the fullscreen check keeps a
// double fire (or a window the WM already made fullscreen) from undoing it.
procedure TfBG.tKioskApplyTimer(Sender: TObject);
begin
  RetireOneShotTimer(tKioskApply);
  if FShuttingDown then
    Exit;
  if not IsFullscreenNow then
    DoFullScreen;
  if Assigned(native) then
    native.SetKeepAwake(true);
  TrndiDLog('Kiosk mode active: fullscreen + keep-awake');
end;

// Fires once after Application.Run has started pumping the message loop;
// kicks off the very first async glucose fetch. Spawning the TThread from
// inside FormCreate can leave the form's WM_PAINT queued behind a worker
// that starts its work (Sleep / network I/O) before the main thread has had
// a chance to enter Application.Run — symptom: form in taskbar, never drawn.
procedure TfBG.tBootFetchTimer(Sender: TObject);
const
  // 50 ms ticks; RequestAsyncFetch only declines for the few ms the previous
  // worker needs to unwind after its Synchronize, so this is never reached
  // unless the api is gone for good.
  MAX_BOOT_FETCH_TICKS = 40;
begin
  if FShuttingDown then
  begin
    RetireOneShotTimer(tBootFetch);
    Exit;
  end;
  Inc(FBootFetchAttempts);
  // Route through updateReading like every other fetch trigger, so the boot
  // fetch gets the same wrapper semantics (native.start, the refresh caption,
  // force-flag bookkeeping) instead of a bespoke direct call. Keep ticking
  // until a worker was actually started: the connect-failure retry re-arms
  // this timer right after the failed worker was reaped, and the request is
  // dropped while that worker is still tearing down.
  if updateReading(true) or (FBootFetchAttempts >= MAX_BOOT_FETCH_TICKS) then
    RetireOneShotTimer(tBootFetch);
end;

procedure TfBG.ArmBootFetch(const DelayMs: integer);
begin
  FBootFetchAttempts := 0;
  // RetireOneShotTimer drops the reference without freeing (the form owns
  // the object), so a re-arm after a retired timer creates a fresh one.
  if not Assigned(tBootFetch) then
  begin
    tBootFetch := TTimer.Create(Self);
    tBootFetch.OnTimer := @tBootFetchTimer;
  end;
  tBootFetch.Enabled := false;
  tBootFetch.Interval := DelayMs;
  tBootFetch.Enabled := true;
end;

{------------------------------------------------------------------------------
  Boot retry
  ----------
  A boot Connect that failed for a reason that looks transient does not go
  through the dialog / Settings / quit flow. The window stays up with the
  status card saying what went wrong and when the next attempt is due, the
  connection badge reads "Retrying", and tBootRetry counts the seconds down.
  Attempts back off 5 s, 10 s, 20 s, 40 s and then hold at a minute, so a
  server that is down for an hour is not hammered, while Wi-Fi coming up a few
  seconds after login is picked up almost at once. Refresh from the menu (or
  the keyboard) runs the attempt immediately.
 ------------------------------------------------------------------------------}
procedure TfBG.BeginBootRetry(const ErrorText: string);
const
  FIRST_DELAY_S = 5;
  MAX_DELAY_S = 60;
var
  delaySecs: integer;
begin
  Inc(FBootRetryAttempts);
  delaySecs := FIRST_DELAY_S;
  if FBootRetryAttempts > 1 then
    delaySecs := Min(MAX_DELAY_S, FIRST_DELAY_S shl Min(FBootRetryAttempts - 1, 4));
  FBootRetryAt := IncSecond(Now, delaySecs);
  FBootRetryPending := true;
  TrndiDLog(Format('Boot connect failed (attempt %d), retrying in %d s: %s',
    [FBootRetryAttempts, delaySecs, ErrorText]));

  FLastConnectionDetail := Trim(ErrorText);
  SetConnectionBadge(RS_CONN_RETRYING, RGBToColor(185, 60, 45));
  // The card's "extra" row carries the backend's own words; the headline and
  // countdown come from BuildStaleCardText's boot branch.
  showWarningPanel(Trim(ErrorText), wsCritical, false);
  WebPublishStatus;

  if not Assigned(tBootRetry) then
  begin
    tBootRetry := TTimer.Create(Self);
    tBootRetry.Interval := 1000;
    tBootRetry.OnTimer := @tBootRetryTimer;
  end;
  tBootRetry.Enabled := true;
end;

procedure TfBG.tBootRetryTimer(Sender: TObject);
begin
  if FShuttingDown then
  begin
    RetireOneShotTimer(tBootRetry);
    Exit;
  end;
  if not FBootRetryPending then
  begin
    RetireOneShotTimer(tBootRetry);
    Exit;
  end;
  if Now >= FBootRetryAt then
    RetryBootNow
  else
    RefreshStaleCard;
end;

procedure TfBG.RetryBootNow;
begin
  if not FBootRetryPending then
    Exit;
  RetireOneShotTimer(tBootRetry);
  FBootRetryPending := false;
  FBootRetryAt := 0;
  // The card stays up reading "Retrying now…" until the worker reports back.
  RefreshStaleCard;
  // The api object is kept: Connect is the whole of what failed, and every
  // backend's Connect starts over from its settings. FBootConnectPending is
  // still raised, so the boot fetch runs Connect first again.
  ArmBootFetch(50);
end;

procedure TfBG.ClearBootRetry;
var
  wasRetrying: boolean;
begin
  wasRetrying := FBootRetryPending or (FBootRetryAttempts > 0);
  RetireOneShotTimer(tBootRetry);
  FBootRetryPending := false;
  FBootRetryAt := 0;
  FBootRetryAttempts := 0;
  if wasRetrying then
  begin
    hideWarningPanel;
    FLastConnectionDetail := '';
  end;
end;

// Animates the braille-spinner glyph in lVal while the very first fetch is
// in flight. Self-stops on the first tick after FBootFetchPending clears,
// leaving whatever caption ApplyFetchedReadings wrote in place.
procedure TfBG.tBootSpinnerTimer(Sender: TObject);
const
  Frames: array[0..9] of string = (
    '⠋', '⠙', '⠹', '⠸', '⠼', '⠴', '⠦', '⠧', '⠇', '⠏'
  );
begin
  if FShuttingDown or (not FBootFetchPending) then
  begin
    StopBootSpinner;
    Exit;
  end;
  FBootSpinnerFrame := (FBootSpinnerFrame + 1) mod Length(Frames);
  lVal.Caption := Frames[FBootSpinnerFrame];
end;

// Halts the spinner timer and lands lVal on a "loaded" glyph so the brief
// post-fetch UI work in ApplyResult doesn't leave the spinner stranded
// mid-cycle. Called by ApplyResult right before the heavy main-thread work
// (PlaceTrendDots / FinalizeUIUpdate) starts; ProcessCurrentReading
// overwrites the caption with the real value moments later.
procedure TfBG.StopBootSpinner;
begin
  RetireOneShotTimer(tBootSpinner);
  // Length() returns BYTES — a single braille glyph is 3 UTF-8 bytes, so
  // <= 3 matches the spinner cycle state without matching real readings.
  if (lVal.Caption = '') or (Length(lVal.Caption) <= 3) then
  begin
    lVal.Caption := '⠿';
    // Force the "loaded" glyph onto the screen before ApplyResult continues
    // into the heavy main-thread work below — otherwise ProcessCurrentReading
    // overwrites the caption with the real value before any paint runs and
    // the spinner is left visibly stranded mid-cycle.
    lVal.Refresh;
  end;
end;

// QueueAsyncCall target — invokes the resize handler on the next message
// loop iteration. Lets ApplyResult return so lVal/lArrow/lDiff paint the
// new value before the trend-dot + graph relayout runs.
procedure TfBG.DeferredPostFetchResize({%H-}Data: PtrInt);
begin
  if FShuttingDown then
    Exit;
  tResizeTimer(Self);
end;

// Fired by TCustomForm.Resizing whenever the window state changes. Runs the
// relayout that tResizeTimer refused to do while the form was minimized, now
// that there is a real window to measure against.
procedure TfBG.FormWindowStateChange(Sender: TObject);
begin
  if FShuttingDown or (WindowState = wsMinimized) then
    Exit;
  if not FResizePending then
    Exit;
  FResizePending := false;
  tResizeTimer(Self);
end;

procedure TfBG.tSwapTimer(Sender: TObject);
var
  c: TColor;
begin
  if fsStrikeOut in Lval.Font.Style then
  begin
    lArrow.Visible := true;
    Exit;
  end;

  tSwap.Enabled := false;
  if ClockSwapActive then
    UpdateUIColors
  else
  if lVal.font.color <> lArrow.font.color then
  begin
    lArrow.BringToFront;
    c := lArrow.Font.Color;
    lArrow.Font.color := lVal.Font.color;
    lVal.Font.color := c;
  end
  else
  begin
    UpdateUIColors;
    lArrow.SendToBack;
    lVal.BringToFront;
    lArrow.SendToBack;
  end;
  tSwap.Enabled := true;
end;

// Size the touch menu to cover the window. The panel aligns itself with
// alTop/alClient/alBottom, so only the fixed bands need explicit sizes: the two
// full-width buttons take a fifth of the height each, and the remainder splits
// into two equal rows of finger-sized buttons.
procedure TfBG.LayoutTouchMenu;
var
  bandHeight, colWidth: integer;
begin
  pnTouchMenu.SetBounds(0, 0, Width, Height);
  // Set before the per-button Font.Size assignments below: those flip
  // ParentFont off, freezing whatever colour was inherited at that point.
  pnTouchMenu.Font.Color := clBlack;

  bandHeight := Height div 5;
  bTouchSettings.Height := bandHeight;
  bMenuPanelClose.Height := bandHeight;

  // pnTouchContents (alClient) gets what is left; row 1 takes half of it and
  // row 2, being alClient itself, absorbs the rest.
  pnTouchRow1.Height := (Height - (2 * bandHeight)) div 2;

  // The last button on each row is alClient and takes the leftover width.
  colWidth := Width div 3;
  bTouchFull.Width := colWidth;
  bTouchRefresh.Width := colWidth;
  bTouchExit.Width := Width div 2;

  bTouchSettings.Font.Size := lDiff.Font.Size;
  bTouchFull.Font.Size := lDiff.Font.Size;
  bTouchRefresh.Font.Size := lDiff.Font.Size;
  bTouchHistory.Font.Size := lDiff.Font.Size;
  bTouchExit.Font.Size := lDiff.Font.Size;
  bTouchMenu.Font.Size := lDiff.Font.Size;
  bMenuPanelClose.Font.Size := lDiff.Font.Size;
end;

// Handle a touch screen's long touch
procedure TfBG.tTouchTimer(Sender: TObject);
var
  p: TPoint;
  touchDuration: integer;
begin
  tTouch.Enabled := false;
  if IsTouched and HasTouch and (StartTouch > 0) then
  begin
    touchDuration := MilliSecondsBetween(Now, StartTouch);
    if touchDuration >= 450 then
    begin
      p := Mouse.CursorPos;
      if SecondsBetween(Now, last_popup) > 2 then
      begin
        last_popup := now;
        // The gesture became a menu, not a window move: drop the pending drag
        // so the finger sliding over the menu doesn't drag the window along,
        // and so the release doesn't trigger a relayout behind it.
        DraggingWin := false;
        DragStarted := false;
        LongPressFired := true;
        if ((not native.HasTouchScreen) or semiTouchMode) then
        begin
          sleep(100);
          Application.ProcessMessages;
          pmSettings.PopUp(p.X, p.Y);
        end
        else
        begin
          TouchMenuMouseDownFired := false; // Nothing is pending on a fresh menu
          LayoutTouchMenu;
          pnTouchMenu.Show;
          pnTouchMenu.BringToFront;
          bMenuPanelClose.SetFocus;
        end;
      end;
    end;
  end;
end;
