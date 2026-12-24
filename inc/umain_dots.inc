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
 *)
(* Trend dot creation, layout, painting and interaction for TfBG.
   Extracted from units/forms/umain.pp.
   Included in the implementation section of umain.pp only.
*)
(* MODIFICATION NOTICE (2026-12-13): The hover is dropped when the grid
   shifts, and the hover label and the expanded value labels are kept inside
   the trend surface. *)
(* MODIFICATION NOTICE (2026-08-27): Dot state now lives in the TTrendSlot
   model (TrendSlots/PredictionSlots on TfBG) instead of being encoded into
   the controls' Caption/Hint/Tag/Font.Color; Hint is written as the hover
   tooltip only and is never parsed back. Click-expansion is the shared
   FDotsExpanded flag rather than a caption swap. *)
(* MODIFICATION NOTICE (2026-08-27, second pass): The per-dot TPaintBox
   controls are gone. The whole trend renders on one client-sized surface
   (TTrendSurface) that is mouse-transparent outside the dots via CM_HITTEST;
   UpdateTrendDots computes every slot's box in one pass (grid, diameter,
   value-Y, DOT_ADJUST, keep-in-view) into FTrendLayout/FPredictLayout,
   replacing the ResizeDot/SetDotWidth/SetPointHeight/CenterShift/TopOffset/
   dotsInView control-mutation cascade. Clicks, hover hints and the popup
   menu's dot entry go through DotHitAt. *)
(* MODIFICATION NOTICE (2026-09-20): A placement that advanced the slot anchor
   no longer snaps the row one column left: UpdateTrendDots keeps the boxes it
   is replacing and StartTrendSlide eases every reading from its old box to
   its new one over TREND_SLIDE_MS (tTrendSlide / ApplyTrendSlideFrame), with
   arriving readings entering from the right. Any other relayout while the
   slide runs just moves its finish line. *)
(* MODIFICATION NOTICE (2026-09-25): Every history dot is drawn on a knockout
   halo in the backdrop color (TrendBackdropColorAt, DOT_HALO_FRACTION) so a
   dot crossing the reading's digits or the arrow glyph keeps a clean edge.
   The settings previews draw the same halo. Older history dots (and the
   connecting line and gap rings with them) fade toward the backdrop by slot
   age (DotAgeKeep, ux.dot_fade) and shrink with it (DotAgeDiameter) so the
   newest reading dominates. The
   connecting line runs through the dots as a monotone cubic curve
   (SmoothTrace) instead of straight segments. The Display-tab preview
   shows the delta as the pill under the reading, like the live window.
   Gap markers are drawn by DrawGapMarker as a dotted ring of round beads,
   each with a hairline knockout, at full strength whatever the slot's age. *)
(* MODIFICATION NOTICE (2026-10-28): Hovering a history reading draws it as
   a larger disc with the value inside (FHoverDotIx, ActiveHoverDot,
   PaintHoverDot) instead of the tooltip. The hit box stays the dot's own;
   the surface clears the hover on mouse leave and on press. Predictions
   keep the tooltip. Expanded value text is centred on its dot's centre
   instead of anchored at the dot's top-left, so the values follow the
   trace. *)
(* MODIFICATION NOTICE (2026-10-29): Hovering a prediction × draws it as a
   hollow ring in the mark's color with the forecast value inside
   (FHoverPredictIx, ActivePredictHover), so a forecast reads as different
   from the solid disc of a measured reading. Replaces the forecast tooltip. *)
(* MODIFICATION NOTICE (2026-12-08): The hovered mark keeps its size: it gets
   a ring and a label above it carrying the value and its time (PaintHoverDot,
   DrawCapsule), filled for a reading and hollow for a forecast, instead of
   growing into a disc that covered its neighbours. A click no longer swaps
   the dots for their value text: dots and line stay and every reading gets
   its value beside it (PaintDotLabels), so the layout is the same expanded
   or not and hovering works in both states. The surface's tooltip is gone. *)
(* MODIFICATION NOTICE (2026-12-19): A long press on a dot opens the touch menu
   like one on the reading does, and its release does not toggle the values. *)
(* MODIFICATION NOTICE (2026-12-21): With the connecting line on, the history
   dots can draw small or not at all (ux.dot_line_dots, LineDotDiameter) so
   the trace reads as a line. The newest reading keeps its full dot, gap rings
   are unchanged, and the hit boxes stay the full layout boxes, so hover and
   clicks work on hidden dots too. The settings preview follows the pick.
   With small or hidden dots the line's stroke also has a floor from the
   window height (TrendLineStrokePx), so a dense trend's tiny dots no longer
   make even the thick line a hairline. *)
(* MODIFICATION NOTICE (2026-12-24): With the connecting line on, a missing
   reading is a dotted stretch of the line (DrawTrendTrace) instead of a ring:
   on a dense trend the line is about as thick as that ring is wide, so the
   ring's beads merged with it. The settings preview does the same. *)
(* MODIFICATION NOTICE (2026-09-27): TrendSurfacePaint paints the delta pill
   (PaintDeltaPill) before the trace, so the pill lies over the reading and a
   decimal comma's tail no longer covers its chevron. The settings preview
   draws no dash for a flat rate and keeps the text's sign, like the window. *)

// Stroke width in pixels for the connecting line at dot diameter ADiameter,
// per the thin/normal/thick pick (ux.dot_line_width). Proportional to the
// dots, so the chosen weight holds up across window sizes; the floors keep
// each step distinguishable even at the smallest dots. With small or hidden
// dots (ADotsMode 1/2, ux.dot_line_dots) the line no longer has to stay under
// the dots, so it also gets a floor from the surface height AHeight: many
// dots make tiny dots, and the thick line would otherwise be a hairline.
// Takes the step and mode as parameters so the settings preview can render
// the dialog's unsaved picks.
function TrendLineStrokePx(ADiameter, AStep, AHeight, ADotsMode: integer): integer;
begin
  case AStep of
  1:
    Result := Max(1, ADiameter div 10);
  3:
    Result := Max(3, ADiameter div 4);
  else
    Result := Max(2, ADiameter div 6);
  end;
  if ADotsMode in [1, 2] then
    case AStep of
    1:
      Result := Max(Result, AHeight div 300);
    3:
      Result := Max(Result, AHeight div 90);
    else
      Result := Max(Result, AHeight div 150);
    end;
end;

// The diameter a history dot draws at while the connecting line is on, per the
// normal/small/hidden pick (ux.dot_line_dots, 0..2). ADiameter is the dot's
// already age-shrunk size, AStrokePx the line's stroke width. Small keeps half the dot but never shrinks it
// below a bead visibly wider than the line; hidden returns 0. The newest
// reading always keeps its dot: it marks where the trace ends, i.e. now.
// Only the paint shrinks -- the layout box, and with it the hit box, is the
// same in every mode.
function LineDotDiameter(ADiameter, AStrokePx, ADotsMode: integer;
  ANewest: boolean): integer;
begin
  if ANewest then
    Exit(ADiameter);
  case ADotsMode of
  1:
    Result := Min(ADiameter, Max(Round(ADiameter * 0.5),
      AStrokePx + 4));
  2:
    Result := 0;
  else
    Result := ADiameter;
  end;
end;

// Ring marking the newest reading's dot. Rim it in a contrasting tone of its
// range color; a same-color ring over a solid disc would be invisible. The
// step is taken in the same direction the dot itself was pushed (away from the
// background) rather than from the dot's own lightness: a ring lightened off
// an already-dark dot lands back on a light background and the rim dissolves
// into it.
//
// Classic keeps its own rim rule (a plain black/white pick off the dot's
// lightness): the mode exists to reproduce the old look, and the
// background-directed step is part of what changed.
// Outline mode already rims every dot, so a rim is no longer what marks the
// newest reading — a heavier one is. Same pole, so the field of dots still
// reads as one set.
//
// Extracted from DotPaint so the settings-dialog preview renders the fresh
// marker through the same rule.
procedure TfBG.FreshDotRing(AMode: TDotColorMode; ADotColor,
  ABackground: TColor; ADiameter: integer; out ARingColor: TColor;
  out ARingWidth: integer);
begin
  if AMode = dcmOutline then
    ARingWidth := Max(2, ADiameter div 7)
  else
    ARingWidth := Max(2, ADiameter div 12);
  if AMode = dcmOutline then
    ARingColor := DotOutlineColor(ABackground)
  else
  if AMode = dcmClassic then
    ARingColor := GetTextColorForBackground(ADotColor)
  else
  if AMode = dcmMono then
  begin
    // Stepping away from the background is what the branch below does, and in
    // this mode the dot is already standing there. The only tone left that the
    // disc cannot swallow is the other pole.
    if ADotColor = clBlack then
      ARingColor := clWhite
    else
      ARingColor := clBlack;
  end
  else
  if IsLightColor(ABackground) then
    ARingColor := DarkenColor(ADotColor, 0.45)
  else
    ARingColor := LightenColor(ADotColor, 0.55);
end;

// The trend surface is transparent to the mouse everywhere except over a
// visible dot: LCL's ControlAtPos asks each control CM_HITTEST before routing
// a mouse message to it, so a "miss" here sends the event to whatever sits
// beneath (the labels, the form) exactly as if the surface did not exist.
// The point arrives control-relative; the surface sits at (0,0) client-sized,
// so it is also a form-client point.
procedure TTrendSurface.CMHitTest(var Message: TCMHitTest);
begin
  if Assigned(FOnHitTest)
    and FOnHitTest(MkPoint(Message.XPos, Message.YPos)) then
    Message.Result := 1
  else
    Message.Result := 0;
end;

// The slot whose laid-out box contains P (surface/client coords). Transient
// use only — the pointer aims into a dynamic array that InitTrendModel
// reallocates. History slots win over prediction slots on overlap.
function TfBG.DotHitAt(const P: TPoint; out AIsPredict: boolean;
  out AIndex: integer): PTrendSlot;
var
  i: integer;
begin
  Result := nil;
  AIsPredict := false;
  AIndex := -1;
  for i := 1 to Min(High(TrendSlots), High(FTrendLayout)) do
    if (i <= High(FTrendVisible)) and FTrendVisible[i]
      // Types-qualified: MacOSAll's QuickDraw PtInRect (args swapped)
      // shadows the RTL one on Darwin, like Point/Rect elsewhere in here.
      and Types.PtInRect(FTrendLayout[i], P) then
    begin
      AIndex := i;
      Exit(@TrendSlots[i]);
    end;
  for i := 0 to Min(High(PredictionSlots), High(FPredictLayout)) do
    if (i <= High(FPredictVisible)) and FPredictVisible[i]
      and Types.PtInRect(FPredictLayout[i], P) then
    begin
      AIsPredict := true;
      AIndex := i;
      Exit(@PredictionSlots[i]);
    end;
end;

function TfBG.TrendSurfaceHit(const P: TPoint): boolean;
var
  isPredict: boolean;
  ix: integer;
begin
  Result := DotHitAt(P, isPredict, ix) <> nil;
end;

function TfBG.TrendBackdropColorAt(AY: integer): TColor;
var
  i: integer;
begin
  // The gradient's tone at this row (quantised, see BACKDROP_GRADIENT_STEPS)
  // is the base the bands composite onto.
  Result := BackdropColorAt(AY, true);
  // Same order and the same "over" composite DrawRangeBands uses, so a band
  // listed inside an earlier one deepens it here too. The few edge-gradient
  // rows are ignored: a halo straddling a band edge is off by a shade nobody
  // can see.
  for i := Low(FPaintedBands) to High(FPaintedBands) do
    if (AY >= FPaintedBands[i].Top) and (AY <= FPaintedBands[i].Bottom) then
      Result := BlendColors(FPaintedBands[i].Color, Result,
        FPaintedBands[i].Alpha / 255.0);
end;

// The knockout halo under a history dot: a disc in the backdrop color a
// little wider than the dot, drawn first so the dot's own edge lands on a
// clean field whatever the digits, arrow or connecting line put there.
procedure DrawDotHalo(ACanvas: TCanvas; ADiameter, ALeft, ATop: integer;
  ABackdrop: TColor);
var
  halo: integer;
begin
  halo := Max(DOT_HALO_MIN_PX, Round(ADiameter * DOT_HALO_FRACTION));
  DrawSmoothCircle(ACanvas, ADiameter + 2 * halo, ABackdrop, clNone, 0,
    ALeft - halo, ATop - halo);
end;

// A history slot's age as a fraction: 0 for the newest slot, 1 for slot 1,
// linear in between. 0 everywhere with the fade off.
function DotAgeFrac(ASlotIx, ANewestIx: integer): double;
begin
  if (not TrendDotFade) or (ANewestIx <= 1) then
    Exit(0.0);
  Result := EnsureRange((ANewestIx - ASlotIx) / (ANewestIx - 1), 0.0, 1.0);
end;

// How much of a history marker's own color survives the age fade: 1.0 for the
// newest slot, falling linearly to 1 - DOT_AGE_FADE_MAX at slot 1. Shared by
// the live surface and the Display-tab preview. Always 1.0 with the fade off.
function DotAgeKeep(ASlotIx, ANewestIx: integer): double;
begin
  Result := 1.0 - DOT_AGE_FADE_MAX * DotAgeFrac(ASlotIx, ANewestIx);
end;

// The diameter an aged marker draws at inside its ADiameter layout box: the
// newest keeps the full box, the oldest loses DOT_AGE_SHRINK_MAX of it. Never
// below the smallest legible dot.
function DotAgeDiameter(ADiameter, ASlotIx, ANewestIx: integer): integer;
begin
  Result := Max(MIN_DOT_DIAMETER_PX, Round(ADiameter *
    (1.0 - DOT_AGE_SHRINK_MAX * DotAgeFrac(ASlotIx, ANewestIx))));
  Result := Min(Result, ADiameter);
end;

// Bend the connecting line: expand the dot centres into a curve through them.
// Fritsch-Carlson monotone cubic Hermite in x: the trace is a value over time
// with x increasing left to right, and a monotone spline never overshoots a
// dot -- a Catmull-Rom would dip below a low or arc above a high between two
// readings, drawing glucose that was never measured. Every original point is
// kept, and each sub-point takes the colour of the nearer original so
// DrawSmoothPolyline's mid-segment colour break lands where it did before.
// A segment whose x does not advance (a mid-slide collision) stays straight.
// AOutSegs holds, per output point, the index of the original at or before it.
procedure SmoothTrace(const APts: array of TPoint; const ACols: array of TColor;
  out AOutPts: TPointArray; out AOutCols: TColorArray;
  out AOutSegs: TIntegerDynArray);
const
  PX_PER_STEP = 6;   // one sub-point per this many pixels of x
  MAX_STEPS = 12;
var
  n, i, k, steps, count: integer;
  h, delta, m: array of double;
  t, t2, t3, h00, h10, h01, h11, y: double;
begin
  n := Length(APts);
  SetLength(AOutPts, 0);
  SetLength(AOutCols, 0);
  SetLength(AOutSegs, 0);
  if n < 2 then
    Exit;

  SetLength(h, n - 1);
  SetLength(delta, n - 1);
  SetLength(m, n);
  for i := 0 to n - 2 do
  begin
    h[i] := APts[i + 1].X - APts[i].X;
    if h[i] > 0 then
      delta[i] := (APts[i + 1].Y - APts[i].Y) / h[i]
    else
      delta[i] := 0;
  end;
  // Endpoint tangents follow their one segment; interior tangents are the
  // weighted harmonic mean of the two slopes, zero at a local extremum so the
  // curve turns flat through a peak or trough instead of overshooting it.
  m[0] := delta[0];
  m[n - 1] := delta[n - 2];
  for i := 1 to n - 2 do
    if (delta[i - 1] * delta[i] <= 0) or (h[i - 1] <= 0) or (h[i] <= 0) then
      m[i] := 0
    else
      m[i] := 3 * (h[i - 1] + h[i]) /
        ((2 * h[i] + h[i - 1]) / delta[i - 1] + (h[i] + 2 * h[i - 1]) / delta[i]);

  // Upper bound first, trimmed to what was written.
  SetLength(AOutPts, (n - 1) * MAX_STEPS + 1);
  SetLength(AOutCols, Length(AOutPts));
  SetLength(AOutSegs, Length(AOutPts));
  count := 0;
  for i := 0 to n - 2 do
  begin
    AOutPts[count] := APts[i];
    AOutCols[count] := ACols[i];
    AOutSegs[count] := i;
    Inc(count);
    if h[i] <= 0 then
      Continue;
    steps := EnsureRange(Round(h[i] / PX_PER_STEP), 2, MAX_STEPS);
    for k := 1 to steps - 1 do
    begin
      t := k / steps;
      t2 := t * t;
      t3 := t2 * t;
      h00 := 2 * t3 - 3 * t2 + 1;
      h10 := t3 - 2 * t2 + t;
      h01 := -2 * t3 + 3 * t2;
      h11 := t3 - t2;
      y := h00 * APts[i].Y + h10 * h[i] * m[i] + h01 * APts[i + 1].Y +
        h11 * h[i] * m[i + 1];
      AOutPts[count] := MkPoint(Round(APts[i].X + t * h[i]), Round(y));
      if t < 0.5 then
        AOutCols[count] := ACols[i]
      else
        AOutCols[count] := ACols[i + 1];
      AOutSegs[count] := i;
      Inc(count);
    end;
  end;
  AOutPts[count] := APts[n - 1];
  AOutCols[count] := ACols[n - 1];
  AOutSegs[count] := n - 1;
  Inc(count);
  SetLength(AOutPts, count);
  SetLength(AOutCols, count);
  SetLength(AOutSegs, count);
end;

// The connecting line through APts. AGapBacks runs parallel to APts: clNone
// for a point the line is solid through, else the backdrop color at a missing
// reading, whose stretch -- from the reading before it to the one after -- is
// drawn as round beads in the gap's color. The beads follow the same curve as
// the solid line, are as thick as it, and are spaced evenly so the pattern
// meets the solid line's round ends. Like the gap ring's, each has a hairline
// knockout so it stays legible over the digits. Without gaps this is the
// plain cached polyline.
procedure DrawTrendTrace(ACanvas: TCanvas; const APts: array of TPoint;
  const ACols, AGapBacks: array of TColor; AStroke: integer);
var
  curvePts: TPointArray;
  curveCols: TColorArray;
  segs: TIntegerDynArray;
  solid, beads, knock: array of TSmoothStroke;
  i, j, first, last, n, k, bead, nSolid, nBeads: integer;
  hasGap: boolean;
  len, pos, target, segLen, t, mx, my: double;

  function IsGap(AIx: integer): boolean;
  begin
    Result := (AIx >= 0) and (AIx <= High(APts)) and
      (AGapBacks[AIx] <> clNone);
  end;

  // Is the curve piece from output point AIx to the next part of a gap?
  function IsDotted(AIx: integer): boolean;
  begin
    Result := IsGap(segs[AIx]) or IsGap(segs[AIx] + 1);
  end;

  function PieceLength(AIx: integer): double;
  begin
    Result := Sqrt(Sqr(double(curvePts[AIx + 1].X - curvePts[AIx].X)) +
      Sqr(double(curvePts[AIx + 1].Y - curvePts[AIx].Y)));
  end;

  procedure AddSolid(AX1, AY1, AX2, AY2: double; AColor: TColor);
  begin
    if nSolid > High(solid) then
      SetLength(solid, nSolid * 2 + 16);
    solid[nSolid].X1 := AX1;
    solid[nSolid].Y1 := AY1;
    solid[nSolid].X2 := AX2;
    solid[nSolid].Y2 := AY2;
    solid[nSolid].Color := AColor;
    Inc(nSolid);
  end;

  procedure AddBead(AX, AY: double; AGapIx: integer);
  begin
    if nBeads > High(beads) then
    begin
      SetLength(beads, nBeads * 2 + 16);
      SetLength(knock, Length(beads));
    end;
    beads[nBeads].X1 := AX;
    beads[nBeads].Y1 := AY;
    beads[nBeads].X2 := AX;
    beads[nBeads].Y2 := AY;
    beads[nBeads].Color := ACols[AGapIx];
    knock[nBeads] := beads[nBeads];
    knock[nBeads].Color := AGapBacks[AGapIx];
    Inc(nBeads);
  end;

begin
  if Length(APts) < 2 then
    Exit;
  SmoothTrace(APts, ACols, curvePts, curveCols, segs);

  hasGap := false;
  for i := 0 to High(APts) do
    hasGap := hasGap or IsGap(i);
  if not hasGap then
  begin
    DrawSmoothPolyline(ACanvas, curvePts, curveCols, AStroke);
    Exit;
  end;

  solid := nil;
  beads := nil;
  knock := nil;
  nSolid := 0;
  nBeads := 0;
  bead := Max(2, AStroke);

  // A reading next to a gap gets its own round end, so one that sits alone
  // between two gaps still shows when its dot is hidden.
  for i := 0 to High(APts) do
    if (not IsGap(i)) and (IsGap(i - 1) or IsGap(i + 1)) then
      AddSolid(APts[i].X, APts[i].Y, APts[i].X, APts[i].Y, ACols[i]);

  first := 0;
  while first < High(curvePts) do
  begin
    if not IsDotted(first) then
    begin
      // Color break halfway, as DrawSmoothPolyline does it.
      mx := (curvePts[first].X + curvePts[first + 1].X) / 2.0;
      my := (curvePts[first].Y + curvePts[first + 1].Y) / 2.0;
      AddSolid(curvePts[first].X, curvePts[first].Y, mx, my, curveCols[first]);
      AddSolid(mx, my, curvePts[first + 1].X, curvePts[first + 1].Y,
        curveCols[first + 1]);
      Inc(first);
      Continue;
    end;

    // The whole dotted run is curve points first..last.
    last := first;
    len := 0;
    while (last < High(curvePts)) and IsDotted(last) do
    begin
      len := len + PieceLength(last);
      Inc(last);
    end;

    // n even steps of about two beads. The run's ends are readings, which the
    // solid line already marks, unless the trace itself starts or ends in a gap.
    n := Max(2, Round(len / (bead * 2)));
    j := first;
    pos := 0;
    for k := 0 to n do
    begin
      if (k = 0) and not IsGap(segs[first]) then
        Continue;
      if (k = n) and not IsGap(segs[last]) then
        Continue;
      target := len * k / n;
      segLen := PieceLength(j);
      while (j < last - 1) and (pos + segLen < target) do
      begin
        pos := pos + segLen;
        Inc(j);
        segLen := PieceLength(j);
      end;
      if segLen > 0 then
        t := EnsureRange((target - pos) / segLen, 0.0, 1.0)
      else
        t := 0;
      i := segs[j];
      if not IsGap(i) then
        Inc(i);
      AddBead(curvePts[j].X + t * (curvePts[j + 1].X - curvePts[j].X),
        curvePts[j].Y + t * (curvePts[j + 1].Y - curvePts[j].Y), i);
    end;
    first := last;
  end;

  SetLength(solid, nSolid);
  SetLength(beads, nBeads);
  SetLength(knock, nBeads);
  // Knockouts first, so they never nick the solid line's ends.
  if nBeads > 0 then
    DrawSmoothStrokes(ACanvas, knock, bead + 2);
  if nSolid > 0 then
    DrawSmoothStrokes(ACanvas, solid, AStroke);
  if nBeads > 0 then
    DrawSmoothStrokes(ACanvas, beads, bead);
end;

// A missing reading's marker: a dotted ring, ASize across, in AColor. The
// open centre keeps it from passing for a measurement; the dots make it read
// as "placeholder" the way a dotted outline does. Round beads rather than
// dashes: at trend-dot sizes a dashed circle only fits a handful of dashes
// and reads as a loose cluster of specks, while evenly spaced beads still
// trace a clear circle. Each bead is a zero-length capsule stroke, which the
// stroke rasterizer draws as an antialiased disc at sub-pixel positions, so
// the spacing stays even where snapped circles would wobble. The bead count
// follows the circumference so the gaps stay about a bead wide at every size.
// The knockout is a hairline around each bead -- the same beads drawn first,
// one pixel wider on each side, in ABackdrop -- so over the digits and the
// arrow the dots keep a clean edge while the ring's inside stays open: a gap
// has nothing to show, so it should not cover what is behind it either. The
// hairline stays one pixel at every size: a knockout that scaled with the
// bead merged into a fat scalloped outline over a large digit, and a smooth
// annulus under the beads turned the ring into a solid donut. Uncached: the
// beads are few and tiny.
procedure DrawGapMarker(ACanvas: TCanvas; ASize: integer; AColor, ABackdrop: TColor;
  ALeft, ATop: integer);
const
  PITCH_PER_BEAD = 1.9;   // bead + gap, in bead diameters, along the circle
var
  beads: array of TSmoothStroke;
  bead, n, i: integer;
  r, cx, cy, a: double;
begin
  if ASize < 4 then
    Exit;

  bead := Max(2, Round(ASize / 5.5));
  r := (ASize - bead) / 2.0;          // the beads' centre line
  cx := ALeft + ASize / 2.0;
  cy := ATop + ASize / 2.0;
  n := EnsureRange(Round(2 * Pi * r / (bead * PITCH_PER_BEAD)), 6, 16);

  SetLength({%H-}beads, n);
  for i := 0 to n - 1 do
  begin
    // Start half a pitch past the top so the pattern is symmetric about it.
    a := -Pi / 2 + (i + 0.5) * (2 * Pi / n);
    beads[i].X1 := cx + r * cos(a);
    beads[i].Y1 := cy + r * sin(a);
    beads[i].X2 := beads[i].X1;
    beads[i].Y2 := beads[i].Y1;
    beads[i].Color := ABackdrop;
  end;
  // Knockout first: each bead one hairline wider, in the backdrop tone.
  DrawSmoothStrokes(ACanvas, beads, bead + 2);
  for i := 0 to n - 1 do
    beads[i].Color := AColor;
  DrawSmoothStrokes(ACanvas, beads, bead);
end;

// A filled capsule (a rectangle with fully rounded ends), AWidth by AHeight
// at (ALeft, ATop): one round-capped stroke as thick as the capsule is high.
procedure DrawCapsule(ACanvas: TCanvas; ALeft, ATop, AWidth, AHeight: integer;
  AColor: TColor);
var
  s: array[0..0] of TSmoothStroke;
begin
  if AHeight < 1 then
    Exit;
  AWidth := Max(AWidth, AHeight);
  s[0].X1 := ALeft + AHeight / 2.0;
  s[0].Y1 := ATop + AHeight / 2.0;
  s[0].X2 := ALeft + AWidth - AHeight / 2.0;
  s[0].Y2 := s[0].Y1;
  s[0].Color := AColor;
  DrawSmoothStrokes(ACanvas, s, AHeight);
end;

procedure TfBG.TrendSurfacePaint(Sender: TObject);
var
  cnv: TCanvas;
  fontn: string;
  slot: PTrendSlot;
  r: TRect;
  ix, d, dd, ageOff, ringWidth, xSize, xOff, xThick, nPts, hoverIx,
    hoverPredIx: integer;
  dotColor, ringColor, backdrop: TColor;
  xAlpha, keep: double;
  linePts: TPointArray;
  lineCols, gapBacks: TColorArray;
begin
  if FTrendSurface = nil then
    Exit;
  cnv := FTrendSurface.Canvas;
  fontn := '';
  hoverIx := ActiveHoverDot;
  hoverPredIx := ActivePredictHover;

  // The delta pill first: over the reading (this surface sits in front of
  // lVal), under the trace and dots. See PaintDeltaPill.
  PaintDeltaPill(cnv);

  // The optional connecting line (ux.dot_line): consecutive visible history
  // slots joined center to center, drawn first so the dots sit on top of it.
  // Through a missing reading the line is dotted, at the interpolated height
  // on the straight line between the flanking readings — and the
  // prediction × marks stay unconnected: a forecast is not a trace.
  if TrendLineEnabled then
  begin
    SetLength({%H-}linePts, Length(FTrendLayout));
    SetLength({%H-}lineCols, Length(FTrendLayout));
    SetLength({%H-}gapBacks, Length(FTrendLayout));
    nPts := 0;
    for ix := 1 to Min(High(TrendSlots), High(FTrendLayout)) do
      if FTrendVisible[ix] then
      begin
        r := FTrendLayout[ix];
        linePts[nPts] := MkPoint(r.Left + r.Width div 2,
          r.Top + r.Height div 2);
        // The line wears the dots' own colors — through the same mode
        // pipeline as the dots, softened toward the window so the trace
        // stays quieter than the readings it connects. A gap slot has no
        // reading and thus no range color: its stretch of line takes the
        // same background-derived tone as the gap ring drawn without the line.
        if TrendSlots[ix].kind = dkGap then
          lineCols[nPts] := BlendColors(GetTextColorForBackground(fBG.Color),
            fBG.Color, GAP_DOT_BLEND)
        else
          lineCols[nPts] := BlendColors(DotDisplayColor(TrendSlots[ix].ident,
            DotBandPartner(TrendSlots[ix].ident), fBG.Color, lVal.Font.Color,
            DotColorMode), fBG.Color, TREND_LINE_BLEND);
        backdrop := TrendBackdropColorAt(linePts[nPts].Y);
        gapBacks[nPts] := clNone;
        // A dotted gap keeps full strength, as the gap ring does. The rest of
        // the trace ages with the dots it connects, toward the tone under it.
        if TrendSlots[ix].kind = dkGap then
          gapBacks[nPts] := backdrop
        else
          lineCols[nPts] := BlendColors(lineCols[nPts], backdrop,
            DotAgeKeep(ix, ACTIVE_DOTS));
        Inc(nPts);
      end;
    SetLength(linePts, nPts);
    SetLength(lineCols, nPts);
    SetLength(gapBacks, nPts);
    DrawTrendTrace(cnv, linePts, lineCols, gapBacks,
      TrendLineStrokePx(FTrendDotDiameter, TrendLineWidthStep,
      FTrendSurface.Height, TrendLineDots));
  end;

  for ix := 1 to Min(High(TrendSlots), High(FTrendLayout)) do
  begin
    if not FTrendVisible[ix] then
      Continue;
    // The hovered reading is drawn last, at full strength (PaintHoverDot).
    if ix = hoverIx then
      Continue;
    slot := @TrendSlots[ix];
    r := FTrendLayout[ix];

    d := r.Width;
    if d < 2 then
      Continue;

    // Age fade: every marker in this slot blends this far toward the backdrop
    // at its own height (the halo's color), so old dots recede on the band
    // exactly as they do on the plain window.
    backdrop := TrendBackdropColorAt(r.Top + d div 2);
    keep := DotAgeKeep(ix, ACTIVE_DOTS);
    // ...and draws smaller, centred in the same box, so the trace's centre
    // line (and the hit box) stay where the layout put them.
    dd := DotAgeDiameter(d, ix, ACTIVE_DOTS);
    ageOff := (d - dd) div 2;

    if slot^.kind = dkGap then
    begin
      // The line's own dotted stretch marks it (DrawTrendTrace).
      if TrendLineEnabled then
        Continue;
      // A gap marker: a dotted ring at the trace's interpolated height,
      // slightly smaller than the data dots, drawn from the window tone -- a
      // gap has no reading and thus no range color. It says "a reading
      // should be here", so unlike the dots it neither fades nor shrinks
      // with age: a missing reading is a status, not a value, and has to be
      // as findable at the left edge as at the right. Its knockout rim is
      // the backdrop at its own row, band tint included.
      xSize := Max(MIN_DOT_DIAMETER_PX, Round(d * 0.8));
      xOff  := (d - xSize) div 2;
      DrawGapMarker(cnv, xSize,
        BlendColors(GetTextColorForBackground(fBG.Color), fBG.Color,
        GAP_DOT_BLEND), backdrop, r.Left + xOff, r.Top + xOff);
      Continue;
    end;

    // Small or hidden dots on the line, centred in the same box.
    if TrendLineEnabled then
    begin
      dd := LineDotDiameter(dd, TrendLineStrokePx(FTrendDotDiameter,
        TrendLineWidthStep, FTrendSurface.Height, TrendLineDots), TrendLineDots,
        ix = ACTIVE_DOTS);
      if dd < 1 then
        Continue;
      ageOff := (d - dd) div 2;
    end;

    // DetermineColorForReading stored the dot's range color; separating it
    // from the background is this side's job, because only here is the
    // background final (see the note there). fBG.Color is the reference even
    // inside a range band: the bands composite at a low alpha and only ever
    // darken, so a dot cleared against the untinted color is cleared against
    // the band too.
    dotColor := DotDisplayColor(slot^.ident, DotBandPartner(slot^.ident),
      fBG.Color, lVal.Font.Color, DotColorMode);

    // The newest reading carries the fresh ring while the data is fresh —
    // derived here rather than stored, so a freshness flip repaints right.
    if (ix = ACTIVE_DOTS) and FLatestIsFresh then
      FreshDotRing(DotColorMode, dotColor, fBG.Color, dd, ringColor, ringWidth)
    else
    if DotColorMode = dcmOutline then
    begin
      // The rim is the whole visibility budget in this mode: the fill is the
      // untouched range color and may be the window's own color exactly. Thin,
      // because it has to sit inside dots that get small on a dense trend
      // without eating the color it exists to protect.
      ringWidth := Max(1, dd div 14);
      ringColor := DotOutlineColor(fBG.Color);
    end
    else
    begin
      ringWidth := 0;
      ringColor := dotColor;
    end;

    // Fade after the ring pick: FreshDotRing and the outline rim derive from
    // the unfaded dot, and the newest slot keeps everything anyway.
    dotColor := BlendColors(dotColor, backdrop, keep);
    if ringWidth > 0 then
      ringColor := BlendColors(ringColor, backdrop, keep);

    // The halo takes the backdrop at the dot's centre row, so it is invisible
    // on the plain window and on the band alike, and only shows as a knockout
    // where a digit or the arrow runs under the dot.
    DrawDotHalo(cnv, dd, r.Left + ageOff, r.Top + ageOff, backdrop);
    DrawSmoothCircle(cnv, dd, dotColor, ringColor, ringWidth,
      r.Left + ageOff, r.Top + ageOff);
  end;

  // Prediction × marks in the trailing slots.
  for ix := 0 to Min(High(PredictionSlots), High(FPredictLayout)) do
  begin
    if not FPredictVisible[ix] then
      Continue;
    // The hovered forecast is drawn last, at full strength (PaintHoverDot).
    if ix = hoverPredIx then
      Continue;
    slot := @PredictionSlots[ix];
    r := FPredictLayout[ix];
    d := r.Width;
    if d < 2 then
      Continue;

    dotColor := DotDisplayColor(slot^.ident, DotBandPartner(slot^.ident),
      fBG.Color, lVal.Font.Color, DotColorMode);
    // A × is strokes, not a disc, and nothing rims it — so the one mode that
    // leaves the fill unlifted has to lift it here or the forecast mark
    // disappears on the window its own range owns.
    if DotColorMode = dcmOutline then
      dotColor := EnsureContrast(dotColor, fBG.Color, DOT_MIN_CONTRAST);

    // Uncertainty is opacity: the × fades as the engine's confidence in the
    // forecast drops, and steps down once more per horizon slot so the
    // 15-minute mark always reads as less certain than the 5-minute one.
    // PREDICTION_ALPHA_MIN keeps the mark findable even at zero confidence;
    // clicking the dot still shows the exact percentage.
    xAlpha := (PREDICTION_ALPHA_MIN + (1.0 - PREDICTION_ALPHA_MIN)
      * EnsureRange(PredictionConfidence, 0.0, 1.0))
      * (1.0 - ix * PREDICTION_HORIZON_FADE);

    // Compact × (multiplication-sign) shape: shorter, thinner strokes inset
    // from the slot edges, centred in the same square a history dot would
    // occupy. Drawn rather than typeset so we don't depend on a font that
    // ships the glyph at consistent metrics across platforms.
    xSize := Max(MIN_DOT_DIAMETER_PX, Round(d * 0.6));
    xOff  := (d - xSize) div 2;
    xThick := Max(2, xSize div 8);
    // A forecast at or below the low threshold is the one prediction that
    // must not fade into the background: full opacity and a heavier stroke,
    // whatever the confidence fade would otherwise have done to it, so an
    // incoming low stands out at a glance.
    if slot^.lowPredict then
    begin
      xAlpha := 1.0;
      xThick := Max(3, xSize div 5);
    end;
    DrawSmoothX(cnv, xSize, dotColor, xThick, r.Left + xOff, r.Top + xOff,
      xAlpha);
  end;

  // Clicked: every reading's value beside its dot.
  if FDotsExpanded and not privacyMode then
    PaintDotLabels(cnv, hoverIx);

  // The hovered mark and its label on top of everything.
  if hoverIx > 0 then
    PaintHoverDot(cnv, @TrendSlots[hoverIx], FTrendLayout[hoverIx], false,
      fontn);
  if hoverPredIx >= 0 then
    PaintHoverDot(cnv, @PredictionSlots[hoverPredIx],
      FPredictLayout[hoverPredIx], true, fontn);
end;

function TfBG.ActiveHoverDot: integer;
begin
  Result := 0;
  if (FHoverDotIx < 1) or privacyMode then
    Exit;
  if (FHoverDotIx > High(TrendSlots)) or (FHoverDotIx > High(FTrendLayout))
    or (FHoverDotIx > High(FTrendVisible)) then
    Exit;
  if FTrendVisible[FHoverDotIx]
    and (TrendSlots[FHoverDotIx].kind = dkReading)
    and (TrendSlots[FHoverDotIx].text <> '') then
    Result := FHoverDotIx;
end;

function TfBG.ActivePredictHover: integer;
var
  i: integer;
begin
  Result := -1;
  if (FHoverPredictIx < 1) or privacyMode then
    Exit;
  i := FHoverPredictIx - 1;
  if (i > High(PredictionSlots)) or (i > High(FPredictLayout))
    or (i > High(FPredictVisible)) then
    Exit;
  if FPredictVisible[i] and (PredictionSlots[i].kind = dkPredict)
    and (PredictionSlots[i].text <> '') then
    Result := i;
end;

// The hovered mark: drawn where it sits and at its own size, at full strength
// (no age fade or shrink, no confidence fade -- those are for the glance, not
// for the value someone asked for), inside a ring in the window's text color.
// The value stands in a label above it together with the time it belongs to;
// the label goes below instead when there is no room above, and slides
// sideways to stay inside the window while its pointer stays on the mark.
// A reading's label is filled. A forecast's is hollow -- an outline around
// the backdrop -- so a predicted value cannot pass for a measured one.
procedure TfBG.PaintHoverDot(ACanvas: TCanvas; ASlot: PTrendSlot;
  const ARect: TRect; APredict: boolean; AFontName: string);
const
  HOVER_FONT_MIN_PX = 11;
  HOVER_TIME_FONT_MIN_PX = 9;
var
  d, cx, cy, fh, tw, th, tw2, th2, h, w, padX, sep, ringW, ringGap, ringDia,
    ringOff, pillL, pillT, nx, n, bw, xSize, xOff, xThick, ringWidth: integer;
  below: boolean;
  timeText: string;
  ink, textCol, pillBack, dotColor, ringColor, backdrop: TColor;
  notch: array[0..2] of TPoint;
begin
  d := ARect.Width;
  if d < 2 then
    Exit;
  cx := ARect.Left + d div 2;
  cy := ARect.Top + ARect.Height div 2;
  backdrop := TrendBackdropColorAt(cy);
  ink := EnsureContrast(lVal.Font.Color, fBG.Color, DOT_TEXT_MIN_CONTRAST);
  dotColor := DotDisplayColor(ASlot^.ident, DotBandPartner(ASlot^.ident),
    fBG.Color, lVal.Font.Color, DotColorMode);

  // The ring, on a knockout so it keeps its edge over the reading's digits.
  ringW := Max(2, d div 8);
  ringGap := Max(1, d div 10);
  ringOff := ringGap + ringW;
  ringDia := d + 2 * ringOff;
  DrawDotHalo(ACanvas, ringDia, ARect.Left - ringOff, ARect.Top - ringOff,
    backdrop);
  DrawSmoothCircle(ACanvas, ringDia, clNone, ink, ringW,
    ARect.Left - ringOff, ARect.Top - ringOff);

  if APredict then
  begin
    // The × as TrendSurfacePaint draws it, minus the fade.
    xSize := Max(MIN_DOT_DIAMETER_PX, Round(d * 0.6));
    xOff := (d - xSize) div 2;
    xThick := Max(2, xSize div 8);
    if ASlot^.lowPredict then
      xThick := Max(3, xSize div 5);
    DrawSmoothX(ACanvas, xSize,
      EnsureContrast(dotColor, backdrop, DOT_TEXT_MIN_CONTRAST), xThick,
      ARect.Left + xOff, ARect.Top + xOff, 1.0);
  end
  else
  begin
    if DotColorMode = dcmOutline then
    begin
      ringWidth := Max(1, d div 14);
      ringColor := DotOutlineColor(fBG.Color);
    end
    else
    begin
      ringWidth := 0;
      ringColor := dotColor;
    end;
    DrawSmoothCircle(ACanvas, d, dotColor, ringColor, ringWidth, ARect.Left,
      ARect.Top);
  end;

  // Measure: the value in bold, the time a step smaller beside it.
  if FontTXTInList(AFontName) then
    ACanvas.Font.Name := AFontName;
  timeText := FormatDateTime('hh:nn', ASlot^.time);
  // The type follows the dot, and with only a dot or two on the trend that
  // makes a label wider than the window: step it down until it fits.
  fh := Max(HOVER_FONT_MIN_PX, Round(d * 0.8));
  repeat
    ACanvas.Font.Height := -Max(HOVER_TIME_FONT_MIN_PX, Round(fh * 0.8));
    ACanvas.Font.Style := [];
    tw2 := ACanvas.TextWidth(timeText);
    th2 := ACanvas.TextHeight(timeText);
    ACanvas.Font.Height := -fh;
    ACanvas.Font.Style := [fsBold];
    tw := ACanvas.TextWidth(ASlot^.text);
    th := ACanvas.TextHeight(ASlot^.text);

    h := th + Max(4, th div 4);
    padX := h div 2;
    sep := Max(3, fh div 3);
    w := 2 * padX + tw + sep + tw2;
    if (w <= FTrendSurface.Width - 4) or (fh <= HOVER_FONT_MIN_PX) then
      Break;
    fh := Max(HOVER_FONT_MIN_PX, fh * 4 div 5);
  until false;
  n := Max(3, h div 5);   // the pointer's reach

  pillT := ARect.Top - ringOff - n - 2 - h;
  below := pillT < 2;
  if below then
    pillT := ARect.Bottom + ringOff + n + 2;
  // A dot too tall to leave room on either side: the label goes over it
  // rather than off the surface.
  if pillT + h > FTrendSurface.Height - 2 then
    pillT := Max(2, FTrendSurface.Height - 2 - h);
  pillL := EnsureRange(cx - w div 2, 2, Max(2, FTrendSurface.Width - 2 - w));
  nx := EnsureRange(cx, pillL + padX, Max(pillL + padX, pillL + w - padX));

  if below then
  begin
    notch[0] := MkPoint(nx - n, pillT + 1);
    notch[1] := MkPoint(nx, pillT - n);
    notch[2] := MkPoint(nx + n, pillT + 1);
  end
  else
  begin
    notch[0] := MkPoint(nx - n, pillT + h - 1);
    notch[1] := MkPoint(nx + n, pillT + h - 1);
    notch[2] := MkPoint(nx, pillT + h + n);
  end;
  DrawSmoothConvexPolygon(ACanvas, notch, ink);
  DrawCapsule(ACanvas, pillL, pillT, w, h, ink);
  if APredict then
  begin
    // Hollow: the backdrop again inside an outline, heavier for a forecast
    // low like the × itself.
    bw := Max(1, h div 12);
    if ASlot^.lowPredict then
      bw := Max(2, h div 8);
    pillBack := TrendBackdropColorAt(pillT + h div 2);
    DrawCapsule(ACanvas, pillL + bw, pillT + bw, w - 2 * bw, h - 2 * bw, pillBack);
    textCol := EnsureContrast(ink, pillBack, DOT_TEXT_MIN_CONTRAST);
  end
  else
  begin
    pillBack := ink;
    textCol := EnsureContrast(fBG.Color, ink, DOT_TEXT_MIN_CONTRAST);
  end;

  ACanvas.Brush.Style := bsClear;
  ACanvas.Font.Color := textCol;
  ACanvas.TextOut(pillL + padX, pillT + (h - th) div 2, ASlot^.text);
  ACanvas.Font.Height := -Max(HOVER_TIME_FONT_MIN_PX, Round(fh * 0.8));
  ACanvas.Font.Style := [];
  ACanvas.Font.Color := BlendColors(textCol, pillBack, 0.75);
  ACanvas.TextOut(pillL + padX + tw + sep, pillT + (h - th2) div 2, timeText);
end;

// Clicked: every reading's value beside its dot, the dots and the line left
// as they are so the curve keeps its shape while it is read. A value goes on
// the side the curve leaves free -- above a dot that sits at or above the
// midpoint of its neighbours, below one in a dip -- and flips if that would
// put it outside the window. Each stands on a chip in the backdrop color, the
// labels' counterpart to the dots' knockout halo, so it stays readable over
// the reading's digits and the line. When the values are wider than the dots
// are apart, only every second (third, ...) dot is labelled, counted from the
// newest. The hovered dot is skipped: its label (PaintHoverDot) says more.
procedure TfBG.PaintDotLabels(ACanvas: TCanvas; AHoverIx: integer);
const
  LABEL_FONT_MIN_PX = 10;
var
  fontn: string;
  vis: array of integer;
  i, ix, nVis, d, tw, th, h, w, maxW, pitch, step, gap, cx, cy, pillT,
  pillL: integer;
  above: boolean;
  mid: double;
  r: TRect;

  function CentreY(AVisIx: integer): integer;
  begin
    Result := FTrendLayout[vis[AVisIx]].Top
      + FTrendLayout[vis[AVisIx]].Height div 2;
  end;

begin
  d := FTrendDotDiameter;
  if d < 2 then
    Exit;

  SetLength({%H-}vis, Length(FTrendLayout));
  nVis := 0;
  for ix := 1 to Min(High(TrendSlots), High(FTrendLayout)) do
    if (ix <= High(FTrendVisible)) and FTrendVisible[ix] then
    begin
      vis[nVis] := ix;
      Inc(nVis);
    end;
  if nVis = 0 then
    Exit;

  if FontTXTInList(fontn) then
    ACanvas.Font.Name := fontn;
  // The type follows the dot, which follows the window's width: in a wide,
  // low window it is held to what the surface's height can show.
  ACanvas.Font.Height := -Max(LABEL_FONT_MIN_PX,
    Min(Round(d * 0.6), FTrendSurface.Height div 2));
  ACanvas.Font.Style := [fsBold];
  ACanvas.Brush.Style := bsClear;

  // How far apart the dots are, and how wide the widest value is.
  maxW := 0;
  pitch := MaxInt;
  for i := 0 to nVis - 1 do
  begin
    if TrendSlots[vis[i]].kind = dkReading then
      maxW := Max(maxW, ACanvas.TextWidth(TrendSlots[vis[i]].text));
    if i > 0 then
      pitch := Min(pitch, FTrendLayout[vis[i]].Left
        - FTrendLayout[vis[i - 1]].Left);
  end;
  th := ACanvas.TextHeight('0');
  h := th;
  step := 1;
  if (pitch > 0) and (pitch < MaxInt) then
    step := Max(1, Math.Ceil((maxW + 4) / pitch));
  gap := Max(2, d div 6);

  for i := nVis - 1 downto 0 do
  begin
    ix := vis[i];
    if ((nVis - 1 - i) mod step <> 0) or (ix = AHoverIx)
      or (TrendSlots[ix].kind <> dkReading) or (TrendSlots[ix].text = '') then
      Continue;
    r := FTrendLayout[ix];
    cx := r.Left + r.Width div 2;
    cy := r.Top + r.Height div 2;

    // Y grows downward: a centre at or above its neighbours' midpoint is a
    // crest (or a straight run), so the room is above it.
    if nVis = 1 then
      mid := cy
    else
    if i = 0 then
      mid := CentreY(1)
    else
    if i = nVis - 1 then
      mid := CentreY(i - 1)
    else
      mid := (CentreY(i - 1) + CentreY(i + 1)) / 2.0;
    above := cy <= mid + 1;

    if above then
      pillT := r.Top - gap - h
    else
      pillT := r.Bottom + gap;
    if pillT < 0 then
      pillT := r.Bottom + gap
    else
    if pillT + h > FTrendSurface.Height then
      pillT := r.Top - gap - h;
    // A dot too tall to leave room on either side: over it, not off the
    // surface.
    pillT := EnsureRange(pillT, 0, Max(0, FTrendSurface.Height - h));

    tw := ACanvas.TextWidth(TrendSlots[ix].text);
    w := tw + h div 2;
    // Centred on the dot, but kept on the surface: the newest reading sits
    // closer to the edge than half a label.
    pillL := EnsureRange(cx - w div 2, 0, Max(0, FTrendSurface.Width - w));
    DrawCapsule(ACanvas, pillL, pillT, w, h,
      TrendBackdropColorAt(pillT + h div 2));
    ACanvas.Brush.Style := bsClear;
    ACanvas.Font.Color := EnsureContrast(lVal.Font.Color,
      TrendBackdropColorAt(pillT + h div 2), DOT_TEXT_MIN_CONTRAST);
    ACanvas.TextOut(pillL + (w - tw) div 2, pillT + (h - th) div 2,
      TrendSlots[ix].text);
  end;
  ACanvas.Font.Style := [];
end;

procedure TfBG.TrendSurfaceMouseDown(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: integer);
begin
  // Remember which dot the press landed on: release must hit the same dot to
  // count as a click (mirrors the old per-control Click semantics).
  DotHitAt(MkPoint(X, Y), FDownIsPredict, FDownDotIx);
  LongPressMouseDown(Sender, Button, Shift, X, Y);
  // A press ends the hover: a touch tap never sends a mouse leave.
  if (FHoverDotIx <> 0) or (FHoverPredictIx <> 0) then
  begin
    FHoverDotIx := 0;
    FHoverPredictIx := 0;
    FTrendSurface.Invalidate;
  end;
end;

procedure TfBG.TrendSurfaceMouseUp(Sender: TObject; Button: TMouseButton;
  Shift: TShiftState; X, Y: integer);
var
  slot: PTrendSlot;
  isPredict, isDot: boolean;
  ix: integer;
  H, M, S, MS: word;
begin
  LongPressMouseUp(Sender, Button, Shift, X, Y);
  if (Button <> mbLeft) or LongPressFired then
    Exit;
  slot := DotHitAt(MkPoint(X, Y), isPredict, ix);
  if (slot = nil) or (isPredict <> FDownIsPredict) or (ix <> FDownDotIx) then
    Exit;

  // Show how much the prediction engine trusts the forecast behind the ×.
  if slot^.kind = dkPredict then
  begin
    ShowMessage(Format(RS_PREDICTION_CONFIDENCE, [PredictionConfidence * 100]));
    Exit;
  end;

  DecodeTime(slot^.time, H, M, S, MS);

  // A gap marker has no reading behind it: nothing to expand, and its
  // synthetic placement value must not reach the JS bridge. Explain the hole
  // instead — the slot carries its nominal time.
  if slot^.kind = dkGap then
  begin
    ShowMessage(Format(RS_UX_GAP_HERE, [H, M]));
    Exit;
  end;

  // All readings show or hide their values together (PaintDotLabels);
  // privacy mode keeps the values hidden, so the view state stays put there.
  if not privacyMode then
    FDotsExpanded := not FDotsExpanded;
  UpdateTrendDots;
  isDot := not FDotsExpanded;

  {$ifdef TrndiExt}
  callFunc('dotClicked',[
    isDot,
    slot^.value * BG_CONVERTIONS[mgdl][mmol],
    slot^.value,
    // The bridge's historical time encoding — keep it stable for extensions.
    H * 100 + M
    ]);
  {$endif}
end;

// Hover: the reading or forecast under the cursor gets a ring and a label
// with its value and time (PaintHoverDot), whether or not the values are
// showing. Between dots the surface is hit-transparent, so leaving a dot
// leaves the control and the next dot re-arms the hover like the per-dot
// controls did.
procedure TfBG.TrendSurfaceMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: integer);
var
  slot: PTrendSlot;
  isPredict: boolean;
  ix, newHover, newPredHover: integer;
begin
  if FTrendSurface = nil then
    Exit;
  if IsTouched and PastDragSlop(X, Y) then
    StopLongPress;
  slot := DotHitAt(MkPoint(X, Y), isPredict, ix);
  newHover := 0;
  newPredHover := 0;
  if (slot <> nil) and isPredict and (slot^.kind = dkPredict)
    and (slot^.text <> '') and not privacyMode then
    newPredHover := ix + 1
  else
  if (slot <> nil) and not isPredict and (slot^.kind = dkReading)
    and (slot^.text <> '') and not privacyMode then
    newHover := ix;

  if (newHover <> FHoverDotIx) or (newPredHover <> FHoverPredictIx) then
  begin
    FHoverDotIx := newHover;
    FHoverPredictIx := newPredHover;
    FTrendSurface.Invalidate;
  end;
end;

procedure TfBG.TrendSurfaceMouseLeave(Sender: TObject);
begin
  if (FTrendSurface <> nil) and ((FHoverDotIx <> 0)
    or (FHoverPredictIx <> 0)) then
  begin
    FHoverDotIx := 0;
    FHoverPredictIx := 0;
    FTrendSurface.Invalidate;
  end;
end;

// The sample strip under the settings dialog's dot-coloring options: three
// miniature Trndi windows (in-range, high, low), each with a rising trend that
// visits every range band and a hero reading behind it. Every color runs
// through the same pipeline as the live dots — DotDisplayColor, FreshDotRing,
// DotOutlineColor — so the preview cannot drift from what the mode really
// does. ATheme carries the dialog's current picker colors, which may be
// unsaved; that is the point, the preview answers "what would this look like"
// before the user commits.
// Identity/partner colors per range band (0 = low .. 4 = high), exactly as
// DetermineColorForReading assigns them, with partners per DotBandPartner —
// in-range is the inverted pair, the text half is the identity. Shared by
// both settings-dialog previews so they cannot disagree.
procedure PreviewBandColors(const ATheme: TTrndiTheme; ABand: integer;
  out AIdent, APartner: TColor);
begin
  case ABand of
  0:
  begin
    AIdent := ATheme.ColorLow;
    APartner := ATheme.ColorLowText;
  end;
  1:
  begin
    AIdent := ATheme.ColorRangeLow;
    APartner := ATheme.ColorRangeLowText;
  end;
  2:
  begin
    AIdent := ATheme.ColorOkText;
    APartner := ATheme.ColorOk;
  end;
  3:
  begin
    AIdent := ATheme.ColorRangeHigh;
    APartner := ATheme.ColorRangeHighText;
  end;
  else
  begin
    AIdent := ATheme.ColorHigh;
    APartner := ATheme.ColorHighText;
  end;
  end;
end;

procedure TfBG.RenderDotModePreview(ACanvas: TCanvas; const ARect: TRect;
  AModeIndex: integer; const ATheme: TTrndiTheme);
const
  // The digits exist to show dcmAuto's digit-avoidance, so any number works;
  // no locale separator, to stay unit- and locale-neutral.
  SAMPLE_VALUE = '123';
  GAP = 4; // between window swatches
  PAD = 6; // swatch-internal margin
var
  mode: TDotColorMode;
  winBgs: array[0..2] of TColor;
  i, j, d, x, y, ringWidth, swW, swH: integer;
  sw: TRect;
  valColor, dotColor, ringColor, ident, partner: TColor;
begin
  mode := DotColorModeFromSetting(AModeIndex);

  // One miniature window per background the app actually paints with a trend
  // on it: in-range, high, low.
  winBgs[0] := ATheme.ColorOk;
  winBgs[1] := ATheme.ColorHigh;
  winBgs[2] := ATheme.ColorLow;

  swW := (ARect.Width - 2 * GAP) div 3;
  swH := ARect.Height;
  if (swW < 2 * PAD + 8) or (swH < 2 * PAD + 8) then
    Exit;
  d := Max(MIN_DOT_DIAMETER_PX, Min(swH div 3, (swW - 2 * PAD) div 7));

  for i := 0 to 2 do
  begin
    // Classes.Rect: on macOS the MacOSAll unit's QuickDraw Rect type shadows
    // the RTL function, turning a bare Rect(a,b,c,d) into a failed typecast.
    sw := Classes.Rect(ARect.Left + i * (swW + GAP), ARect.Top,
      ARect.Left + i * (swW + GAP) + swW, ARect.Top + swH);
    if i = 2 then // absorb the integer-division remainder
      sw.Right := ARect.Right;
    ACanvas.Brush.Style := bsSolid;
    ACanvas.Brush.Color := winBgs[i];
    ACanvas.FillRect(sw);

    // The hero reading, colored as UpdateUIColors would color it on this
    // window, so dcmAuto's digit-avoidance is part of what the preview shows.
    valColor := GetTextColorForBackground(winBgs[i]);
    ACanvas.Font.Color := valColor;
    ACanvas.Font.Height := -(swH * 3 div 5);
    ACanvas.Font.Style := [fsBold];
    ACanvas.Brush.Style := bsClear;
    ACanvas.TextOut(sw.Left + (sw.Width - ACanvas.TextWidth(SAMPLE_VALUE)) div 2,
      sw.Top + (swH - ACanvas.TextHeight(SAMPLE_VALUE)) div 2, SAMPLE_VALUE);

    // Oldest to newest, climbing through the bands; the newest dot carries the
    // fresh ring like the live graph's does.
    for j := 0 to 4 do
    begin
      PreviewBandColors(ATheme, j, ident, partner);
      dotColor := DotDisplayColor(ident, partner, winBgs[i], valColor, mode);
      if j = 4 then
        FreshDotRing(mode, dotColor, winBgs[i], d, ringColor, ringWidth)
      else
      if mode = dcmOutline then
      begin
        // Same rim rule as DotPaint's non-fresh outline branch.
        ringWidth := Max(1, d div 14);
        ringColor := DotOutlineColor(winBgs[i]);
      end
      else
      begin
        ringWidth := 0;
        ringColor := dotColor;
      end;
      x := sw.Left + PAD + j * (sw.Width - 2 * PAD - d) div 4;
      y := sw.Top + PAD + (4 - j) * (swH - 2 * PAD - d) div 4;
      DrawDotHalo(ACanvas, d, x, y, winBgs[i]);
      DrawSmoothCircle(ACanvas, d, dotColor, ringColor, ringWidth, x, y);
    end;
  end;
end;

// The Display tab's miniature main window: one full mock of the live screen —
// ago text, TIR, trend dots, reading, arrow and delta — drawn with the fonts
// being picked in the dialog and the colors currently in the pickers, in the
// range state the dialog's switcher selects. Every color comes from the same
// functions the live UI uses (UpdateUIColors' rules, DotDisplayColor,
// FreshDotRing), so the preview cannot drift from what saving would produce.
// The captions are read from the live labels, so the mock shows the user's
// actual current reading rather than canned data.
procedure TfBG.RenderDisplayPreview(ACanvas: TCanvas; const ARect: TRect;
  AModeIndex: integer; const ATheme: TTrndiTheme;
  const AData: TDisplayPreviewData; out AZones: TDisplayPreviewZones);
const
  PAD = 6;
  DOT_COUNT = 10; // matches the default trend window
  clGoodGreen = $00005900; // keep in sync with UpdateUIColors
var
  mode: TDotColorMode;
  bg, valColor, subColor, arrowColor, tirColor: TColor;
  dotColor, ringColor, ident, partner: TColor;
  valText, arrowText, agoText, diffText, tirText: string;
  w, h, i, d, dd, ageOff, x, y, tw, th, ringWidth, r, cols, gs: integer;
  valTop, valTh, chev, gap, padX, padY, pillH, cy, ccx: integer;
  diffTrend: BGTrend;
  linePts: TPointArray;
  lineCols, gapBacks: TColorArray;
  capsule: array[0..0] of TSmoothStroke;
  pts: array[0..2] of TPoint;

function HasDigit(const s: string): boolean;
  var
    c: char;
  begin
    Result := false;
    for c in s do
      if c in ['0'..'9'] then
        exit(true);
  end;

  // The dialog's separator field applies to the reading on save; showing it
  // in the mock is the point of previewing.
function SwapSep(const s: string): string;
  begin
    Result := s;
    if AData.DecimalSep <> '' then
    begin
      Result := StringReplace(Result, ',', AData.DecimalSep, [rfReplaceAll]);
      Result := StringReplace(Result, '.', AData.DecimalSep, [rfReplaceAll]);
    end;
  end;

procedure SetPreviewFont(const AName: string; AHeight: integer;
  const AStyle: TFontStyles);
  begin
    if AName <> '' then
      ACanvas.Font.Name := AName
    else
      ACanvas.Font.Name := 'default';
    ACanvas.Font.Height := -AHeight;
    ACanvas.Font.Style := AStyle;
  end;

begin
  AZones.ValRect := Classes.Rect(0, 0, 0, 0);
  AZones.ArrowRect := Classes.Rect(0, 0, 0, 0);
  AZones.AgoRect := Classes.Rect(0, 0, 0, 0);

  w := ARect.Width;
  h := ARect.Height;
  if (w < 40) or (h < 30) then
    Exit;

  mode := DotColorModeFromSetting(AModeIndex);

  case AData.State of
  1:
    bg := ATheme.ColorHigh;
  2:
    bg := ATheme.ColorLow;
  else
    bg := ATheme.ColorOk;
  end;

  // The same rules UpdateUIColors applies to the live labels.
  valColor := GetTextColorForBackground(bg);
  subColor := GetTextColorForBackground(bg, 0.6, 0.4);
  arrowColor := LightenColor(bg, 0.5);

  // Live captions, with fallbacks for the states that have none (first run,
  // rotating-arrow overlay active).
  valText := lVal.Caption;
  if not HasDigit(valText) then
    valText := '5.5';
  valText := SwapSep(valText);
  arrowText := lArrow.Caption;
  if (arrowText = '') or (arrowText = 'lArrow') then
    arrowText := '→';
  agoText := FAgoBadge.Caption;
  if (agoText = '') or (agoText = 'lAgo') then
    agoText := '10 min';
  diffText := lDiff.Caption;
  if (diffText = '') or (diffText = 'lDiff') then
    diffText := '0.0';
  diffText := SwapSep(diffText);
  tirText := FTirBadge.Caption;

  ACanvas.Brush.Style := bsSolid;
  ACanvas.Brush.Color := bg;
  ACanvas.FillRect(ARect);
  ACanvas.Brush.Style := bsClear;

  // Ago readout, top-left like the live window.
  SetPreviewFont(AData.AgoFont, Max(11, h div 9), []);
  ACanvas.Font.Color := subColor;
  ACanvas.TextOut(ARect.Left + PAD, ARect.Top + PAD div 2 + 2, agoText);

  // TIR, top-right, with UpdateUIColors' good/bad tinting when the live
  // label carries the percentage in its hint.
  if tirText <> '' then
  begin
    tirColor := subColor;
    if TryStrToInt(FTirBadge.Hint, r) then
      if r < bad_tir then
        tirColor := GetAdjustedColorForBackground(clMaroon, bg, 0.6, 0.4, true)
      else
      if r >= good_tir then
        tirColor := GetAdjustedColorForBackground(clGoodGreen, bg, 0.6, 0.4, true);
    ACanvas.Font.Color := tirColor;
    ACanvas.TextOut(ARect.Left + w - ACanvas.TextWidth(tirText) - PAD,
      ARect.Top + PAD div 2 + 2, tirText);
  end;

  // Arrow before reading: on the live window lArrow spans the whole client
  // area with the glyph centered (ScaleLbl fits it to the full window) and
  // sits behind lVal — a big faint glyph under the number, not a row of its
  // own. Mirror that: centered on the box, sized near its height.
  SetPreviewFont(AData.ArrowFont, (h * 4) div 5, [fsBold]);
  ACanvas.Font.Color := arrowColor;
  tw := ACanvas.TextWidth(arrowText);
  th := ACanvas.TextHeight(arrowText);
  ACanvas.TextOut(ARect.Left + (w - tw) div 2,
    ARect.Top + (h - th) div 2, arrowText);

  // The hero reading, centered on the window like the live lVal.
  SetPreviewFont(AData.ValFont, (h * 2) div 5, []);
  ACanvas.Font.Color := valColor;
  tw := ACanvas.TextWidth(valText);
  valTh := ACanvas.TextHeight(valText);
  valTop := ARect.Top + (h - valTh) div 2;
  ACanvas.TextOut(ARect.Left + (w - tw) div 2, valTop, valText);

  // Delta: the pill under the reading's baseline, honoring the saved lDiff
  // alignment -- the same capsule, tint, padding and chevron PaintDeltaPill
  // draws live.
  SetPreviewFont('', Max(10, h div 11), []);
  tw := ACanvas.TextWidth(diffText);
  th := ACanvas.TextHeight(diffText);
  // Direction from the live rate, as DeltaChevronShown decides it: a chevron
  // only for a real rise or fall; flat, or no rate known, keeps the sign in
  // the text and takes no chevron room.
  if FDiffRateKnown then
    diffTrend := CalculateTrendFromDelta(FDiffRateMgdl)
  else
    diffTrend := TdFlat;
  if diffTrend in [TdDoubleUp, TdSingleUp, TdFortyFiveUp,
    TdFortyFiveDown, TdSingleDown, TdDoubleDown] then
  begin
    chev := Round(th * DELTA_CHEVRON_FRAC);
    gap := Max(3, th div 4);
  end
  else
  begin
    chev := 0;
    gap := 0;
  end;
  padX := Round(th * DELTA_PILL_PAD_X);
  padY := Round(th * DELTA_PILL_PAD_Y);
  pillH := th + 2 * padY;
  case lDiff.Alignment of
  taLeftJustify:
    x := ARect.Left + PAD + chev + gap;
  taRightJustify:
    x := ARect.Left + w - tw - PAD;
  else
    x := ARect.Left + (w - tw + chev + gap) div 2;
  end;
  cy := Min(valTop + Round(valTh * 0.8) + padY + pillH div 2,
    ARect.Bottom - pillH div 2 - 2);
  capsule[0].X1 := x - gap - chev - padX + pillH / 2;
  capsule[0].X2 := Max(capsule[0].X1, x + tw + padX - pillH / 2);
  capsule[0].Y1 := cy;
  capsule[0].Y2 := cy;
  capsule[0].Color := BlendColors(valColor, bg, DELTA_PILL_TINT);
  DrawSmoothStrokes(ACanvas, capsule, pillH);
  ccx := x - gap - chev div 2;
  if diffTrend in [TdDoubleUp, TdSingleUp, TdFortyFiveUp] then
  begin
    pts[0] := MkPoint(ccx, cy - chev div 2);
    pts[1] := MkPoint(ccx - chev div 2, cy + chev div 2);
    pts[2] := MkPoint(ccx + chev div 2, cy + chev div 2);
    DrawSmoothConvexPolygon(ACanvas, pts, subColor);
  end
  else
  if diffTrend in [TdFortyFiveDown, TdSingleDown, TdDoubleDown] then
  begin
    pts[0] := MkPoint(ccx - chev div 2, cy - chev div 2);
    pts[1] := MkPoint(ccx + chev div 2, cy - chev div 2);
    pts[2] := MkPoint(ccx, cy + chev div 2);
    DrawSmoothConvexPolygon(ACanvas, pts, subColor);
  end;
  ACanvas.Font.Color := subColor;
  ACanvas.TextOut(x, cy - th div 2, diffText);

  // A rising trend visiting every range band, sized and slotted like the live
  // dots (0.6 of the slot width, clamped), newest on the right carrying the
  // fresh ring when the option previews it. Prediction slots compress the
  // history to the left, exactly as TrendColumnCount does on the main window.
  cols := DOT_COUNT;
  if AData.PredictDots then
    Inc(cols, PREDICTION_DOT_COUNT);
  d := Max(MIN_DOT_DIAMETER_PX, Min(h div 8, (w * 6) div (cols * 10)));

  // The connecting line, when the option previews it: the climb's dot
  // centers joined in the dots' own softened colors, with the same
  // mid-segment color breaks and under-the-dots order as the live surface,
  // so ticking the box shows exactly what the graph will do. The gap slot's
  // stretch is dotted in the gap-ring tone, like the live line's.
  if AData.TrendLine then
  begin
    SetLength({%H-}linePts, DOT_COUNT);
    SetLength({%H-}lineCols, DOT_COUNT);
    SetLength({%H-}gapBacks, DOT_COUNT);
    for i := 0 to DOT_COUNT - 1 do
    begin
      linePts[i] := MkPoint(
        ARect.Left + Round((i + 0.5) * w / cols),
        ARect.Top + PAD + (((DOT_COUNT - 1 - i) * (h - 2 * PAD - d))
        div (DOT_COUNT - 1) * 3) div 4 + d div 2);
      if AData.GapRing and (i = DOT_COUNT div 2) then
        lineCols[i] := BlendColors(GetTextColorForBackground(bg), bg,
          GAP_DOT_BLEND)
      else
      begin
        PreviewBandColors(ATheme, i div 2, ident, partner);
        lineCols[i] := BlendColors(DotDisplayColor(ident, partner, bg,
          valColor, mode), bg, TREND_LINE_BLEND);
      end;
      gapBacks[i] := clNone;
      if AData.GapRing and (i = DOT_COUNT div 2) then
        gapBacks[i] := bg
      else
        lineCols[i] := BlendColors(lineCols[i], bg,
          DotAgeKeep(i + 1, DOT_COUNT));
    end;
    DrawTrendTrace(ACanvas, linePts, lineCols, gapBacks,
      TrendLineStrokePx(d, AData.LineWidth, h, AData.LineDots));
  end;

  for i := 0 to DOT_COUNT - 1 do
  begin
    x := ARect.Left + Round((i + 0.5) * w / cols) - d div 2;
    // Compress the climb into the upper ~3/4 so the delta row stays readable.
    y := ARect.Top + PAD + (((DOT_COUNT - 1 - i) * (h - 2 * PAD - d))
      div (DOT_COUNT - 1) * 3) div 4;

    // The live surface's age shrink, slot 1 oldest.
    dd := DotAgeDiameter(d, i + 1, DOT_COUNT);
    ageOff := (d - dd) div 2;

    // One mid-trend slot renders as a sensor gap when the option is on: the
    // line's dotted stretch when the line is drawn, otherwise the
    // same dotted ring the live surface draws (unfaded, unshrunk), at the
    // height the climb passes through anyway (the preview's trace is linear).
    if AData.GapRing and (i = DOT_COUNT div 2) then
    begin
      if AData.TrendLine then
        Continue;
      gs := Max(MIN_DOT_DIAMETER_PX, Round(d * 0.8));
      DrawGapMarker(ACanvas, gs,
        BlendColors(GetTextColorForBackground(bg), bg, GAP_DOT_BLEND), bg,
        x + (d - gs) div 2, y + (d - gs) div 2);
      Continue;
    end;

    // The live surface's small or hidden dots on the line.
    if AData.TrendLine then
    begin
      dd := LineDotDiameter(dd, TrendLineStrokePx(d, AData.LineWidth, h,
        AData.LineDots), AData.LineDots,
        i = DOT_COUNT - 1);
      if dd < 1 then
        Continue;
      ageOff := (d - dd) div 2;
    end;

    PreviewBandColors(ATheme, i div 2, ident, partner);
    dotColor := DotDisplayColor(ident, partner, bg, valColor, mode);
    if (i = DOT_COUNT - 1) and AData.FreshRing then
      FreshDotRing(mode, dotColor, bg, dd, ringColor, ringWidth)
    else
    if mode = dcmOutline then
    begin
      // Same rim rule as DotPaint's non-fresh outline branch.
      ringWidth := Max(1, dd div 14);
      ringColor := DotOutlineColor(bg);
    end
    else
    begin
      ringWidth := 0;
      ringColor := dotColor;
    end;
    // The live surface's age fade, slot 1 oldest.
    dotColor := BlendColors(dotColor, bg, DotAgeKeep(i + 1, DOT_COUNT));
    if ringWidth > 0 then
      ringColor := BlendColors(ringColor, bg, DotAgeKeep(i + 1, DOT_COUNT));
    DrawDotHalo(ACanvas, dd, x + ageOff, y + ageOff, bg);
    DrawSmoothCircle(ACanvas, dd, dotColor, ringColor, ringWidth,
      x + ageOff, y + ageOff);
  end;

  // Prediction × marks in the trailing slots, colored through the same
  // pipeline as DotPaint's dkPredict branch and carrying the same
  // per-horizon fade (at full confidence — the preview has no engine to ask).
  // Flat, at the newest dot's height: the preview forecasts "steady".
  if AData.PredictDots then
  begin
    PreviewBandColors(ATheme, 4, ident, partner);
    dotColor := DotDisplayColor(ident, partner, bg, valColor, mode);
    if mode = dcmOutline then
      dotColor := EnsureContrast(dotColor, bg, DOT_MIN_CONTRAST);
    gs := Max(MIN_DOT_DIAMETER_PX, Round(d * 0.6));
    y := ARect.Top + PAD; // the climb's endpoint (i = DOT_COUNT - 1)
    for i := 0 to PREDICTION_DOT_COUNT - 1 do
    begin
      x := ARect.Left + Round((DOT_COUNT + i + 0.5) * w / cols) - d div 2;
      DrawSmoothX(ACanvas, gs, dotColor, Max(2, gs div 8),
        x + (d - gs) div 2, y + (d - gs) div 2,
        1.0 - i * PREDICTION_HORIZON_FADE);
    end;
  end;

  // Click targets for the dialog's font pickers: ago strip on top, reading
  // band in the middle, arrow band below it. The glyph and the number overlap
  // visually (as on the live window), so the arrow's target is the lower part
  // of the glyph, clear of the digits.
  // Anchored on ARect like every draw call above, so the zones stay aligned
  // with what was painted even if the box is ever given a non-origin rect.
  AZones.AgoRect := Classes.Rect(ARect.Left, ARect.Top,
    ARect.Left + w div 2, ARect.Top + h div 5);
  AZones.ValRect := Classes.Rect(ARect.Left, ARect.Top + h div 5,
    ARect.Left + w, ARect.Top + (h * 3) div 5);
  AZones.ArrowRect := Classes.Rect(ARect.Left, ARect.Top + (h * 3) div 5,
    ARect.Left + w, ARect.Top + (h * 9) div 10);
end;

procedure TfBG.BuildDotWindowMenu;
const
  WindowSizes: array[0..4] of integer = (6, 10, 18, 24, 36);
var
  i: integer;
  item: TMenuItem;
begin
  if not Assigned(FDotWindowMenu) then
  begin
    FDotWindowMenu := TMenuItem.Create(pmSettings);
    FDotWindowMenu.Caption := RS_UX_TREND_WINDOW;
    miSplit4.Parent.Insert(miSplit4.MenuIndex, FDotWindowMenu);
    for i := 0 to High(WindowSizes) do
    begin
      item := TMenuItem.Create(FDotWindowMenu);
      item.Caption := Format(RS_UX_TREND_WINDOW_FMT,
        [WindowSizes[i] * INTERVAL_MINUTES, WindowSizes[i]]);
      item.Tag := WindowSizes[i];
      item.RadioItem := true;
      item.OnClick := @miDotWindowClick;
      FDotWindowMenu.Add(item);
    end;
  end;
  for i := 0 to FDotWindowMenu.Count - 1 do
    FDotWindowMenu.Items[i].Checked :=
      FDotWindowMenu.Items[i].Tag = ACTIVE_DOTS;
end;

procedure TfBG.miDotWindowClick(Sender: TObject);
var
  i: integer;
  newCount: integer;
  ownerMenu: TMenuItem;
begin
  if not (Sender is TMenuItem) then Exit;
  newCount := TMenuItem(Sender).Tag;
  if (newCount < 1) or (newCount > MAX_DOT_COUNT) then Exit;

  ownerMenu := TMenuItem(Sender).Parent;
  if Assigned(ownerMenu) then
    for i := 0 to ownerMenu.Count - 1 do
      ownerMenu.Items[i].Checked := false;
  TMenuItem(Sender).Checked := true;

  ApplyTrendDotCount(newCount);
end;

// Free and clear the trend-dot controls so CreateTrendDots can rebuild them at
// a new ACTIVE_DOTS count. The array is 1-based (index 0 unused). Callers must
// follow up with CreateTrendDots, which also re-points the named lDotN aliases.
// (Re)allocate the slot model for the current ACTIVE_DOTS and make sure the
// trend surface exists. History slots come back zeroed (dkEmpty) for
// PlaceTrendDots to refill; prediction slots survive dot-count changes, so
// they are only allocated when missing.
procedure TfBG.InitTrendModel;
begin
  SetLength(TrendSlots, 0); // force zero-init of the re-allocated slots
  SetLength(TrendSlots, ACTIVE_DOTS + 1);
  SetLength(FTrendLayout, ACTIVE_DOTS + 1);
  SetLength(FTrendVisible, 0);
  SetLength(FTrendVisible, ACTIVE_DOTS + 1);

  if Length(PredictionSlots) <> PREDICTION_DOT_COUNT then
  begin
    SetLength(PredictionSlots, PREDICTION_DOT_COUNT);
    SetLength(FPredictLayout, PREDICTION_DOT_COUNT);
    SetLength(FPredictVisible, PREDICTION_DOT_COUNT);
  end;

  if FTrendSurface = nil then
  begin
    FTrendSurface := TTrendSurface.Create(Self);
    with FTrendSurface do
    begin
      Parent := Self;
      AutoSize := false;
      SetBounds(0, 0, Self.ClientWidth, Self.ClientHeight);
      OnHitTest := @TrendSurfaceHit;
      OnPaint := @TrendSurfacePaint;
      OnMouseDown := @TrendSurfaceMouseDown;
      OnMouseUp := @TrendSurfaceMouseUp;
      OnMouseMove := @TrendSurfaceMouseMove;
      OnMouseLeave := @TrendSurfaceMouseLeave;
      PopupMenu := pmSettings;
      Visible := true;
    end;
  end;

  TrndiDLog(Format('Trend model initialized: %d slots (%d min window)',
    [ACTIVE_DOTS, ACTIVE_DOTS * INTERVAL_MINUTES]));
end;

// Apply a new main-trend dot count: persist it, resize the slot model and
// reflow the graph. Shared by the trend-window submenu and the manual
// "Set Dot Count" service-menu entry.
procedure TfBG.ApplyTrendDotCount(newCount: integer);
begin
  if (newCount < 1) or (newCount > MAX_DOT_COUNT) then Exit;

  native.SetSetting('ux.dot_count', newCount);
  ACTIVE_DOTS := newCount;
  if MAX_MIN < ACTIVE_DOTS * INTERVAL_MINUTES + 10 then
    MAX_MIN := ACTIVE_DOTS * INTERVAL_MINUTES + 10;

  // MAX_RESULT is a reading count, not minutes. Scale by the API's reporting
  // interval so backends that report more often than every INTERVAL_MINUTES
  // still produce enough readings to fill all dot slots.
  if Assigned(api) then
    MAX_RESULT := Max(MAX_RESULT,
      ACTIVE_DOTS * Max(1, (INTERVAL_MINUTES + api.getReportingInterval - 1)
                   div api.getReportingInterval))
  else if MAX_RESULT < ACTIVE_DOTS then
    MAX_RESULT := ACTIVE_DOTS;

  InitTrendModel;

  // Force PlaceTrendDots to reprocess even though bgs hasn't changed.
  FLastReadingsHash := 0;

  if Length(bgs) > 0 then
    PlaceTrendDots(bgs);
  UpdateTrendDots;
end;

// Wheel-driven dot-count adjustment: each notch up adds a trend dot, each
// notch down removes one. ApplyTrendDotCount rebuilds the slot model and
// re-places the readings, so the apply is debounced through tDotScroll — a
// fast flick lands as one rebuild at the final count instead of one per
// notch. Wired as
// fBG.OnMouseWheel; the LCL bubbles wheel events unhandled by the child
// labels/panels up to the form, so scrolling works anywhere over the window.
procedure TfBG.FormMouseWheel(Sender: TObject; Shift: TShiftState;
  WheelDelta: integer; MousePos: TPoint; var Handled: boolean);
const
  WHEEL_NOTCH = 120; // Standard delta per detent; touchpads send fractions
  DEBOUNCE_MS = 200;
var
  steps: integer;
begin
  Handled := true;

  // Accumulate sub-notch deltas (smooth-scrolling touchpads) and pull out the
  // whole notches gathered so far. FPC's div truncates toward zero, so the
  // arithmetic is symmetric in both scroll directions.
  Inc(FDotScrollAccum, WheelDelta);
  steps := FDotScrollAccum div WHEEL_NOTCH;
  if steps = 0 then
    Exit;
  Dec(FDotScrollAccum, steps * WHEEL_NOTCH);

  if FDotScrollTarget = 0 then
    FDotScrollTarget := ACTIVE_DOTS;
  FDotScrollTarget := EnsureRange(FDotScrollTarget + steps, 1, MAX_DOT_COUNT);

  // Say what the wheel is doing. The count is saved as a setting, so a stray
  // touchpad scroll used to reconfigure the history with nothing on screen to
  // show that anything had happened, let alone what.
  ShowInlineNotice(TrendWindowNotice(FDotScrollTarget));

  if tDotScroll = nil then
  begin
    tDotScroll := TTimer.Create(Self);
    tDotScroll.Enabled := false;
    tDotScroll.Interval := DEBOUNCE_MS;
    tDotScroll.OnTimer := @tDotScrollTimer;
  end;
  // Restart the debounce window on every notch
  tDotScroll.Enabled := false;
  tDotScroll.Enabled := true;
end;

// Debounce expiry: apply the accumulated wheel target in a single rebuild.
procedure TfBG.tDotScrollTimer(Sender: TObject);
var
  newCount: integer;
begin
  tDotScroll.Enabled := false;
  newCount := FDotScrollTarget;
  FDotScrollTarget := 0;
  FDotScrollAccum := 0;
  if (newCount > 0) and (newCount <> ACTIVE_DOTS) then
    ApplyTrendDotCount(newCount);
end;

// Mark empty trend slots that provably sit between two real readings as
// sensor gaps. The gap slot carries a linearly interpolated value so the
// shared layout pipeline (UpdateTrendDots → SetPointHeight → AdjustGraph)
// places it where the trace would pass; the dkGap kind keeps that synthetic
// value out of tooltips, click-expansion and the JS bridge. An empty slot
// only becomes a gap when readings on both sides prove one is missing
// between them: interior emptiness always qualifies, and a leading run (the
// oldest slots) qualifies when the caller found a reading beyond the
// window's left edge — AOlderPos/AOlderVal then anchor the interpolation at
// that reading's fractional slot position (≤ 0), so the leading gaps ride
// the true time span instead of pretending the outside reading sits one slot
// away. Trailing emptiness (an outage marching the trace left) is never a
// gap — the stale UI owns that story. Runs at the end of every placement
// pass, which fully rebuilds slot state first, so stale gap markers from the
// previous pass cannot survive here.
procedure TfBG.MarkTrendGaps(AHasOlder: boolean; AOlderPos, AOlderVal: double;
  AAnchor: TDateTime);
var
  ix, g: integer;
  prevPos, vPrev, vNext: double;
  havePrev: boolean;

  // A slot counts as filled only when it holds a real reading: gap slots are
  // excluded by kind so a previous pass's markers can't seed new ones.
  function ParseSlot(i: integer; out v: double): boolean;
  begin
    v := 0;
    Result := TrendSlots[i].kind = dkReading;
    if Result then
      v := TrendSlots[i].value;
  end;

begin
  // Optional, like the fresh ring (ux.dot_fresh). Placement rebuilt every
  // slot before this runs, so turning the option off simply leaves the empty
  // slots hidden — no stale markers to clean up.
  if not native.GetBoolSetting('ux.dot_gaps', true) then
    Exit;

  // The left anchor starts as the caller's outside-the-window reading (if
  // any) and becomes each filled slot in turn.
  havePrev := AHasOlder;
  prevPos := AOlderPos;
  vPrev := AOlderVal;

  for ix := 1 to High(TrendSlots) do
  begin
    if not ParseSlot(ix, vNext) then
      Continue;

    if havePrev then
      // Floor(prevPos) + 1 is the first whole slot right of the anchor; for a
      // filled-slot anchor that is simply the next slot.
      for g := Max(1, Math.Floor(prevPos) + 1) to ix - 1 do
      begin
        TrendSlots[g].kind := dkGap;
        // Interpolated in mmol like every slot value; linear in slot
        // position, which is linear in time on the fixed slot grid.
        TrendSlots[g].value := vPrev + (vNext - vPrev) * (g - prevPos)
          / (ix - prevPos);
        // A gap has no reading: no text, so tooltips and click-expansion
        // can never surface the synthetic value.
        TrendSlots[g].text := '';
        // The slot's nominal reading time, so the popup menu and the click
        // message can say *when* the reading is missing.
        TrendSlots[g].time :=
          IncMinute(AAnchor, -INTERVAL_MINUTES * (ACTIVE_DOTS - g));
      end;

    havePrev := true;
    prevPos := ix;
    vPrev := vNext;
  end;
end;

// Keep the graph honest for the duration of an outage. Dot slots are anchored
// to wall-clock INTERVAL_MINUTES boundaries, so with no new reading arriving the
// trace has to march left and leave the newest slots empty — otherwise the last
// dot sits in the "now" column for the whole outage and the graph reads as live
// while the card underneath says there is no data. The fresh path gets this for
// free from ApplyFetchedReadings; the stale path never reached PlaceTrendDots.
//
// Called once a second from tMissed, so the work has to be conditional:
// PlaceTrendDots exits untouched until the slot grid or the readings move and
// reports which of the two happened, so the relayout below runs only on the
// ticks that actually moved a dot.
//
// The relayout is this function's own job. On the fresh path PlaceTrendDots
// is followed by an immediate relayout and FinalizeUpdate's deferred resize;
// nothing schedules those during an outage.
procedure TfBG.RefreshStaleTrendDots;
begin
  if firstboot or FShuttingDown then
    Exit;
  if Length(bgs) = 0 then
    Exit;

  if not PlaceTrendDots(bgs) then
    Exit;

  UpdateTrendDots;
end;

// The whole layout pipeline in one pass: for every slot, the column grid
// gives the X, the value gives the Y (SetPointHeight's formula, centred on
// the diameter), DOT_ADJUST shifts the row, and the keep-in-view correction
// pulls the trace back inside the window. The results land in
// FTrendLayout/FPredictLayout for the surface's paint and hit test.
procedure TfBG.UpdateTrendDots;
var
  cw, ch, cols, stride, ix, d, pd, y, da, pass, slideBy: integer;
  infos: array of TDotInfo;
  prevLayout: array of TRect;
  prevVisible: array of boolean;

  // SetPointHeight's value→Top mapping, minus the control: 10% padding at
  // both edges, values clamped to the API's representable range, +Y down.
  function ValueTop(v: single): integer;
  var
    Padding, UsableHeight, Position: integer;
  begin
    Padding := Round(ch * 0.1);
    UsableHeight := ch - (Padding * 2);
    if v < BG_API_MIN then
      v := BG_API_MIN
    else if v > BG_API_MAX then
      v := BG_API_MAX;
    Position := Padding + Round((v - BG_API_MIN) / (BG_API_MAX - BG_API_MIN)
      * UsableHeight);
    Result := (ch - Position) - 1;
  end;

  // Centered X of grid column aix (1-based over the full history+prediction
  // grid) for a box adiam wide, clamped inside the window.
  function SlotLeft(aix, adiam: integer): integer;
  var
    leftPx, rightPx: integer;
  begin
    leftPx := Round((aix - 1) * cw / cols);
    rightPx := Round(aix * cw / cols);
    if rightPx > cw then rightPx := cw;
    Result := Max(0, Min(leftPx + (rightPx - leftPx - adiam) div 2, cw - adiam));
  end;

begin
  if (FTrendSurface = nil) or FShuttingDown then
    Exit;

  // The boxes on screen right now — mid-slide ones included, so a second
  // step that lands while the row is still moving continues from where the
  // dots are, not from where they were meant to be.
  prevLayout := Copy(FTrendLayout);
  prevVisible := Copy(FTrendVisible);
  slideBy := FTrendSlideBy;
  FTrendSlideBy := 0;
  // The grid moved: a saved hover index now names a different reading, which
  // would take the ring without being under the pointer. Drop it; the next
  // mouse move picks up whatever is there.
  if slideBy > 0 then
  begin
    FHoverDotIx := 0;
    FHoverPredictIx := 0;
  end;

  cw := ClientWidth;
  ch := ClientHeight;
  FTrendSurface.SetBounds(0, 0, cw, ch);

  cols := Max(TrendColumnCount, 1);
  stride := DotStride;
  // 0.6 of the slot width matches the visible disc area of the legacy ● glyph
  // at 85% slot width. A history dot the narrow-window clamp kept also owns
  // the columns of the dots it stands in for (the stride factor), so it grows
  // into that room rather than sitting at the floor with wide gaps. The floor
  // has to stay below 0.6 * MIN_DOT_COLUMN_PX or dots overlap at the very
  // width the clamp considers acceptable.
  d := Max(MIN_DOT_DIAMETER_PX, Round(Max(1, cw div cols) * stride * 0.6));
  FTrendDotDiameter := d;
  // Prediction dots keep single-column sizing: their count is fixed and they
  // stay one column apart.
  pd := Max(MIN_DOT_DIAMETER_PX, Round(Max(1, cw div cols) * 0.6));

  // Guard against a model/layout size mismatch mid-transition.
  if Length(FTrendLayout) <> Length(TrendSlots) then
    SetLength(FTrendLayout, Length(TrendSlots));
  if Length(FTrendVisible) <> Length(TrendSlots) then
    SetLength(FTrendVisible, Length(TrendSlots));

  for ix := 1 to High(TrendSlots) do
  begin
    FTrendVisible[ix] := (TrendSlots[ix].kind <> dkEmpty)
      and DotSlotVisible(ix);
    y := ValueTop(TrendSlots[ix].value) - (d div 2)
      + Round(ch * DOT_ADJUST);
    FTrendLayout[ix] := Classes.Rect(SlotLeft(ix, d), y,
      SlotLeft(ix, d) + d, y + d);
  end;

  if Length(FPredictLayout) <> Length(PredictionSlots) then
    SetLength(FPredictLayout, Length(PredictionSlots));
  if Length(FPredictVisible) <> Length(PredictionSlots) then
    SetLength(FPredictVisible, Length(PredictionSlots));
  for ix := 0 to High(PredictionSlots) do
  begin
    FPredictVisible[ix] := PredictionDotsActive
      and (PredictionSlots[ix].kind = dkPredict);
    y := ValueTop(PredictionSlots[ix].value) - (pd div 2)
      + Round(ch * DOT_ADJUST);
    FPredictLayout[ix] := Classes.Rect(SlotLeft(ACTIVE_DOTS + ix + 1, pd), y,
      SlotLeft(ACTIVE_DOTS + ix + 1, pd) + pd, y + pd);
  end;

  // Keep-in-view: when the trace sticks out of the window (extreme values,
  // DOT_ADJUST), shift the whole row — history probes the overflow, the
  // prediction dots ride along so they stay on the same value axis. Two
  // rounds, like the control-based layout always ran: the first shift can
  // push the other edge out.
  SetLength({%H-}infos, Max(0, Length(TrendSlots) - 1));
  for pass := 1 to 2 do
  begin
    for ix := 1 to High(TrendSlots) do
    begin
      infos[ix - 1].Top := FTrendLayout[ix].Top;
      infos[ix - 1].Height := FTrendLayout[ix].Height;
      infos[ix - 1].Visible := FTrendVisible[ix];
    end;
    da := DotsInViewFromInfos(infos, ch);
    if da = 0 then
      break;
    for ix := 1 to High(TrendSlots) do
      Types.OffsetRect(FTrendLayout[ix], 0, -da);
    for ix := 0 to High(PredictionSlots) do
      Types.OffsetRect(FPredictLayout[ix], 0, -da);
  end;

  // Reading slots only: a gap slot's value is synthetic and has no text, so
  // the reference label stays blank rather than quoting an interpolation.
  if (Length(TrendSlots) > 1) and FTrendVisible[1]
    and (TrendSlots[1].kind = dkReading) then
  begin
    lRef.Top     := FTrendLayout[1].Top;
    lRef.Caption := TrendSlots[1].text;
  end
  else
    lRef.Caption := '';

  // Keep the trace above the labels among the non-windowed controls (the
  // clock/arrow swaps raise lVal now and then); windowed surfaces like the
  // warning card and the buttons stay on top regardless.
  FTrendSurface.BringToFront;

  // A placement that stepped the anchor on slides the row from the boxes
  // captured above. Every other relayout (resize, a settings change, the
  // deferred post-fetch pass that follows a placement within the slide's
  // own lifetime) keeps a running slide going toward the fresh layout
  // rather than cutting it short — the resting boxes just moved.
  if slideBy > 0 then
    StartTrendSlide(prevLayout, prevVisible, slideBy)
  else
  if Assigned(tTrendSlide) and tTrendSlide.Enabled then
  begin
    if Length(FTrendSlideTo) = Length(FTrendLayout) then
    begin
      FTrendSlideTo := Copy(FTrendLayout);
      ApplyTrendSlideFrame;
    end
    else
      tTrendSlide.Enabled := false;
  end;

  FTrendSurface.Invalidate;

  if pnWarning.Visible then
    pnWarning.Refresh;
end;

// Reading-arrival slide. A new reading (or the clock crossing a slot
// boundary) moves every reading one slot left, and until now the row simply
// snapped there between two frames. Instead, each history slot eases from
// the box its reading was drawn in before the placement — the slot AShiftBy
// columns to its right in the previous layout — to the box UpdateTrendDots
// just gave it, so the eye can follow the readings stepping on and sees the
// time pass. Readings with no previous box (the arrival itself, or one that
// was hidden by the narrow-window stride) start AShiftBy columns to the
// right of their new box, which is where their column was. Only the history
// row moves: the forecast marks stay in their fixed columns and simply take
// their new values. Interpolating FTrendLayout itself, rather than a paint-
// time offset, keeps the connecting line, the fresh ring, the hit test and
// the popup menu's dots-in-view probe all on the moving boxes for free.
procedure TfBG.StartTrendSlide(const APrev: array of TRect;
  const APrevVisible: array of boolean; AShiftBy: integer);
var
  ix, src, colW: integer;
begin
  // A whole window's worth of shift (an outage, a wake from sleep) has no
  // readings in common with the last frame, so there is nothing to follow.
  if (FTrendSurface = nil) or FShuttingDown or (WindowState = wsMinimized)
    or (AShiftBy >= ACTIVE_DOTS) or (Length(FTrendLayout) < 2) then
    Exit;

  colW := Round(ClientWidth / Max(TrendColumnCount, 1));
  FTrendSlideTo := Copy(FTrendLayout);
  SetLength(FTrendSlideFrom, Length(FTrendLayout));
  for ix := 1 to High(FTrendLayout) do
  begin
    src := ix + AShiftBy;
    if (src <= High(APrev)) and (src <= High(APrevVisible))
      and APrevVisible[src] and (APrev[src].Width > 0) then
      FTrendSlideFrom[ix] := APrev[src]
    else
    begin
      FTrendSlideFrom[ix] := FTrendSlideTo[ix];
      Types.OffsetRect(FTrendSlideFrom[ix], AShiftBy * colW, 0);
    end;
  end;

  if tTrendSlide = nil then
  begin
    tTrendSlide := TTimer.Create(Self);
    tTrendSlide.Enabled := false;
    tTrendSlide.Interval := TREND_SLIDE_TICK_MS;
    tTrendSlide.OnTimer := @tTrendSlideTimer;
  end;
  FTrendSlideStart := GetTickCount64;
  ApplyTrendSlideFrame;   // frame 0: the row where it was
  tTrendSlide.Enabled := true;
end;

// One frame of the slide: FTrendLayout takes the eased mix of the start and
// resting boxes. Ease-out cubic, like the progress bar's drain — the row
// leaves quickly and settles softly. Past the end the resting boxes are
// written exactly (no rounding residue) and the tick stands down.
procedure TfBG.ApplyTrendSlideFrame;
var
  ix: integer;
  t: double;

  function Mix(a, b: integer): integer;
  begin
    Result := a + Round((b - a) * t);
  end;

begin
  if (Length(FTrendSlideTo) <> Length(FTrendLayout))
    or (Length(FTrendSlideFrom) <> Length(FTrendLayout)) then
  begin
    if Assigned(tTrendSlide) then
      tTrendSlide.Enabled := false;
    Exit;
  end;

  t := (GetTickCount64 - FTrendSlideStart) / TREND_SLIDE_MS;
  if t >= 1.0 then
  begin
    t := 1.0;
    if Assigned(tTrendSlide) then
      tTrendSlide.Enabled := false;
  end
  else
    t := 1 - (1 - t) * (1 - t) * (1 - t);

  for ix := 1 to High(FTrendLayout) do
    FTrendLayout[ix] := Classes.Rect(
      Mix(FTrendSlideFrom[ix].Left, FTrendSlideTo[ix].Left),
      Mix(FTrendSlideFrom[ix].Top, FTrendSlideTo[ix].Top),
      Mix(FTrendSlideFrom[ix].Right, FTrendSlideTo[ix].Right),
      Mix(FTrendSlideFrom[ix].Bottom, FTrendSlideTo[ix].Bottom));
end;

procedure TfBG.tTrendSlideTimer(Sender: TObject);
begin
  if FShuttingDown or (FTrendSurface = nil) then
  begin
    tTrendSlide.Enabled := false;
    Exit;
  end;
  ApplyTrendSlideFrame;
  FTrendSurface.Invalidate;
end;

// Total horizontal trend slots: the history dots plus prediction slots when
// the dot view is active (so history compresses to free room on the right).
function TfBG.TrendColumnCount: integer;
begin
  Result := ACTIVE_DOTS;
  if PredictionDotsActive then
    Inc(Result, PREDICTION_DOT_COUNT);
end;

// Slot-skip factor for the current window width — see TrendDotStride. Plain
// integer math on the live ClientWidth, so callers just recompute it instead
// of caching a value that every resize would invalidate.
function TfBG.DotStride: integer;
begin
  Result := TrendDotStride(fBG.ClientWidth, Max(TrendColumnCount, 1));
end;

// True when the trend slot at ix (1-based; ACTIVE_DOTS is the newest) is
// rendered at the current window width. Slots this hides keep their reading
// and their Hint — only Visible is withheld — so widening the window brings
// them straight back on the next resize pass.
function TfBG.DotSlotVisible(ix: integer): boolean;
begin
  Result := TrendDotVisibleInStride(ix, ACTIVE_DOTS, DotStride);
end;

// True when predictions should be drawn as hollow dots on the trend rather
// than written into the forecast strip. Requires the slots to exist.
function TfBG.PredictionDotsActive: boolean;
begin
  Result := PredictGlucoseReading and PredictDotMode
    and (Length(PredictionSlots) = PREDICTION_DOT_COUNT);
end;

// Take the forecast marks off the trend (stale data, predictions disabled).
// Clears the slots — RenderPredictionDots refills them when a fresh forecast
// arrives — and relayouts so the marks disappear immediately.
procedure TfBG.HidePredictionDots;
var
  i: integer;
begin
  for i := 0 to High(PredictionSlots) do
  begin
    PredictionSlots[i].kind := dkEmpty;
    PredictionSlots[i].text := '';
    PredictionSlots[i].lowPredict := false;
  end;
  UpdateTrendDots;
end;
