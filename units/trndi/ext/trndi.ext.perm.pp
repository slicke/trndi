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
 * - 2026-12-19: ExtUnaskedUses and ExtUnaskedHint: what an
 *   extension uses that its @perms leaves out, and the hint its error gets.
 * - 2026-12-19: Its guards taken in any spacing and quotes, and only on
 *   Trndi itself (MyTrndi.net?. guards nothing).
 *)

unit trndi.ext.perm;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, StrUtils,
  slicke.sha256;

type
  {** Coarse permission groups. data/ui/timers are baseline (granted without prompt);
      net/exec/settings must be declared in the extension manifest and approved. }
  TExtPermGroup = (epData, epUI, epTimers, epNet, epExec, epSettings);
  TExtPermSet = set of TExtPermGroup;

  {** Parsed manifest from an extension's leading /* ... */ comment block.
      @name and @copyright are preferred; the historical first-line and (c)
      forms remain supported for existing extensions. }
  TExtManifest = record
    DisplayName: string;
    Author: string;
    Version: string;
    Description: string;
    Homepage: string;
    License: string;
    Requested: TExtPermSet;
    IsValid: boolean;
    ErrorMessage: string;
  end;

  {** A part of the API that a promptable permission gives, and the name
      the "trndi" module exports it under ('' for none). }
  TExtUsePerm = record
    Name: string;
    Perm: TExtPermGroup;
    Export: string;
  end;

const
  {** Always granted, no prompt. }
  PermBaseline: TExtPermSet = [epData, epUI, epTimers];
  {** Must appear in @perms and be approved by the user. }
  PermPromptable: TExtPermSet = [epNet, epExec, epSettings];
  {** Human-readable names. Order matches TExtPermGroup. }
  PermGroupName: array[TExtPermGroup] of string =
    ('data', 'ui', 'timers', 'net', 'exec', 'settings');
  PermGroupDesc: array[TExtPermGroup] of string =
    ('Read glucose data and app info',
     'Show dialogs, play sounds, change visual settings',
     'Schedule timers',
     'Make network requests (fetch)',
     'Run external programs (runCMD)',
     'Read/write Trndi settings and CGM thresholds');

  {** What a promptable permission gives, which ExtUnaskedUses looks for:
      the Trndi members and globals that are not there without it. A new
      gated function or namespace adds its line here. }
  ExtUsePerms: array[0..7] of TExtUsePerm = (
    (Name: 'Trndi.net'; Perm: epNet; Export: 'net'),
    (Name: 'runCMD'; Perm: epExec; Export: ''),
    (Name: 'Trndi.storage'; Perm: epSettings; Export: 'storage'),
    (Name: 'Trndi.getSetting'; Perm: epSettings; Export: ''),
    (Name: 'Trndi.setSetting'; Perm: epSettings; Export: ''),
    (Name: 'Trndi.setTimeAndRange'; Perm: epSettings; Export: ''),
    (Name: 'Trndi.setOverrideThresholdMinutes'; Perm: epSettings; Export: ''),
    (Name: 'setLimits'; Perm: epSettings; Export: ''));
  {** The Trndi.api.capabilities flag that tells a script it has the
      permission, '' for a baseline group. }
  PermCapability: array[TExtPermGroup] of string =
    ('', '', '', 'network', 'exec', 'storage');

{** Parse the leading /* ... */ block from an extension source. A UTF-8 BOM
    and a single compiler-emitted "use strict"; prologue line are tolerated
    before it. Invalid directives make IsValid False and explain the reason
    in ErrorMessage. }
function ParseExtManifest(const Script: string): TExtManifest;

{** SHA-256 hex digest of the script source. Used to detect edits and force re-prompt. }
function HashScript(const Script: string): string;

{** Stable extension id derived from the file path. Lower-case basename, no extension. }
function ExtIdFromPath(const FileName: string): string;

{** Convert a permission set to comma-separated names, baseline excluded. }
function PermSetToCSV(const s: TExtPermSet): string;

{** Parse "net, exec, settings" into a set. Unknown names are ignored.
    ParseExtManifest validates permission names for extension manifests. }
function CSVToPermSet(const s: string): TExtPermSet;

{** Map a name like "net" to epNet. Returns False if unknown. }
function ParsePermName(const s: string; out g: TExtPermGroup): boolean;

{** What Script uses that Requested (@perms) does not give, as
    "runCMD needs exec" lines, '' for nothing: the names of ExtUsePerms, and
    what it imports by name from "trndi". A use the script guards is taken
    to be meant and left out: typeof Trndi.net, Trndi.net?., or anywhere in
    the script permissions.has("net") or capabilities.network, with any
    whitespace between their parts and any quotes. Text alone:
    a use in a comment or a string counts too. }
function ExtUnaskedUses(const Script: string; const Requested: TExtPermSet): string;

{** Msg with a hint at the end of its first line when that line is an
    error for a missing name (a TypeError about undefined or not a function,
    or a ReferenceError) and Unasked (ExtUnaskedUses) is not empty; else Msg. }
function ExtUnaskedHint(const Msg, Unasked: string): string;

resourcestring
  RS_EXT_UNASKED_HINT = ', perhaps as %s, which its @perms leaves out';

implementation

function ParsePermName(const s: string; out g: TExtPermGroup): boolean;
var
  gi: TExtPermGroup;
  lc: string;
begin
  Result := False;
  lc := LowerCase(Trim(s));
  for gi := Low(TExtPermGroup) to High(TExtPermGroup) do
    if PermGroupName[gi] = lc then
    begin
      g := gi;
      Exit(True);
    end;
end;

function IsIdentChar(c: char): boolean;
begin
  Result := c in ['A'..'Z', 'a'..'z', '0'..'9', '_', '$'];
end;

{ Whether Script has Word with no identifier character on either side of
  it, and no dot before it: obj.runCMD is some other object's runCMD. }
function HasWord(const Script, Word: string): boolean;
var
  at, after: integer;
begin
  at := Pos(Word, Script);
  while at > 0 do
  begin
    after := at + Length(Word);
    if ((at = 1) or not (IsIdentChar(Script[at - 1]) or (Script[at - 1] = '.'))) and
      ((after > Length(Script)) or not IsIdentChar(Script[after])) then
      Exit(True);
    at := PosEx(Word, Script, at + 1);
  end;
  Result := False;
end;

function IsSpaceChar(c: char): boolean;
begin
  Result := c in [' ', #9, #10, #11, #12, #13];
end;

{ Whether Script has Parts one after the other from At, with any
  whitespace between them, and some where two identifiers meet; the
  last, when it ends in an identifier, with none following it. }
function MatchesAt(const Script: string; At: integer; const Parts: array of string): boolean;
var
  i, start: integer;
  part, last: string;
begin
  Result := False;
  for i := 0 to High(Parts) do
  begin
    part := Parts[i];
    start := At;
    while (At <= Length(Script)) and IsSpaceChar(Script[At]) do
      Inc(At);
    if (i > 0) and (At = start) and IsIdentChar(Parts[i - 1][Length(Parts[i - 1])]) and
      IsIdentChar(part[1]) then
      Exit;
    if Copy(Script, At, Length(part)) <> part then
      Exit;
    Inc(At, Length(part));
  end;
  last := Parts[High(Parts)];
  Result := (At > Length(Script)) or not IsIdentChar(last[Length(last)]) or
    not IsIdentChar(Script[At]);
end;

{ Whether Script has Parts (see MatchesAt) where the first begins a name
  of its own: no identifier character before it, nor a dot unless
  DotBefore (Trndi.api.capabilities is reached through others). }
function HasSequence(const Script: string; const Parts: array of string;
  DotBefore: boolean = False): boolean;
var
  at: integer;
begin
  at := Pos(Parts[0], Script);
  while at > 0 do
  begin
    if ((at = 1) or not (IsIdentChar(Script[at - 1]) or
      (not DotBefore and (Script[at - 1] = '.')))) and MatchesAt(Script, at, Parts) then
      Exit(True);
    at := PosEx(Parts[0], Script, at + 1);
  end;
  Result := False;
end;

{ Name (Trndi.net, runCMD) as the parts HasSequence takes: Trndi . net. }
function NameParts(const Name: string): TStringArray;
var
  dot: integer;
begin
  dot := Pos('.', Name);
  if dot = 0 then
    Result := [Name]
  else
    Result := Concat([Copy(Name, 1, dot - 1), '.'], NameParts(Copy(Name, dot + 1, MaxInt)));
end;

{ Whether Script guards Name: typeof Name, typeof(Name) or Name?. }
function HasUseGuard(const Script, Name: string): boolean;
var
  parts: TStringArray;
begin
  parts := NameParts(Name);
  Result := HasSequence(Script, Concat(['typeof'], parts)) or
    HasSequence(Script, Concat(['typeof', '('], parts)) or
    HasSequence(Script, Concat(parts, ['?.']));
end;

{ Whether Script asks permissions.has for Perm, or reads capabilities.Cap
  (Cap not ''), in any spacing and quotes. }
function HasPermGuard(const Script, Perm, Cap: string): boolean;
const
  Quotes = '"''`';
var
  i: integer;
  arg: string;
begin
  for i := 1 to Length(Quotes) do
  begin
    arg := Quotes[i] + Perm + Quotes[i];
    if HasSequence(Script, ['Trndi', '.', 'permissions', '.', 'has', '(', arg, ')']) or
      HasSequence(Script, ['permissions', '.', 'has', '(', arg, ')']) then
      Exit(True);
  end;
  Result := (Cap <> '') and HasSequence(Script, ['capabilities', '.', Cap], True);
end;

// The names Script imports from "trndi" with import Trndi, { a, b as c }.
function TrndiImports(const Script: string): TStringArray;
var
  at, open, close, i, j: integer;
  rest, item: string;
  items: TStringArray;
begin
  Result := nil;
  at := Pos('import', Script);
  while at > 0 do
  begin
    open := PosEx('{', Script, at);
    close := PosEx('}', Script, open + 1);
    if (open = 0) or (close = 0) then
      Break;
    // Only what lies between import and its brace: no ; or other import.
    if Pos(';', Copy(Script, at, open - at)) = 0 then
    begin
      rest := TrimLeft(Copy(Script, close + 1, 40));
      if (Copy(rest, 1, 4) = 'from') and
        ((Pos('"trndi"', Copy(rest, 5, 20)) > 0) or (Pos('''trndi''', Copy(rest, 5, 20)) > 0)) then
      begin
        items := Copy(Script, open + 1, close - open - 1).Split([',']);
        for i := 0 to High(items) do
        begin
          item := Trim(items[i]);
          // The name before "as", after any blank: a tab or a line break too.
          for j := 1 to Length(item) do
            if item[j] in [' ', #9, #10, #13] then
            begin
              item := Copy(item, 1, j - 1);
              Break;
            end;
          if item <> '' then
            Result := Concat(Result, [item]);
        end;
      end;
    end;
    at := PosEx('import', Script, at + 6);
  end;
end;

function ExtUnaskedUses(const Script: string; const Requested: TExtPermSet): string;
var
  use: TExtUsePerm;
  imports: TStringArray;
  name, perm: string;
  used: boolean;
begin
  Result := '';
  imports := TrndiImports(Script);
  for use in ExtUsePerms do
  begin
    if use.Perm in Requested then
      Continue;
    perm := PermGroupName[use.Perm];
    if HasPermGuard(Script, perm, PermCapability[use.Perm]) then
      Continue;
    if HasUseGuard(Script, use.Name) then
      Continue;
    used := HasWord(Script, use.Name);
    if use.Export <> '' then
      for name in imports do
        used := used or (name = use.Export);
    if not used then
      Continue;
    if Result <> '' then
      Result := Result + LineEnding;
    Result := Result + use.Name + ' needs ' + perm;
  end;
end;

function ExtUnaskedHint(const Msg, Unasked: string): string;
var
  eol: integer;
  first: string;
begin
  Result := Msg;
  if Unasked = '' then
    Exit;
  eol := Pos(#10, Msg);
  if eol = 0 then
    eol := Length(Msg) + 1;
  first := TrimRight(Copy(Msg, 1, eol - 1));
  if ((Pos('TypeError', first) > 0) and ((Pos('undefined', first) > 0) or
    (Pos('not a function', first) > 0))) or (Pos('ReferenceError', first) > 0) then
    Result := first + Format(RS_EXT_UNASKED_HINT,
      [StringReplace(Unasked, LineEnding, ', ', [rfReplaceAll])]) + Copy(Msg, eol, MaxInt);
end;

function PermSetToCSV(const s: TExtPermSet): string;
var
  g: TExtPermGroup;
begin
  Result := '';
  for g := Low(TExtPermGroup) to High(TExtPermGroup) do
    if g in s then
    begin
      if Result <> '' then Result := Result + ',';
      Result := Result + PermGroupName[g];
    end;
end;

function CSVToPermSet(const s: string): TExtPermSet;
var
  parts: TStringArray;
  i: integer;
  g: TExtPermGroup;
begin
  Result := [];
  parts := s.Split([',', ' ', #9], TStringSplitOptions.ExcludeEmpty);
  for i := 0 to High(parts) do
    if ParsePermName(parts[i], g) then
      Include(Result, g);
end;

function HashScript(const Script: string): string;
var
  digest: TSHA256Digest;
  i: integer;
const
  HexChars: array[0..15] of char = '0123456789abcdef';
begin
  digest := SHA256String(Script);
  SetLength(Result, SizeOf(digest) * 2);
  for i := 0 to SizeOf(digest) - 1 do
  begin
    Result[1 + i * 2]     := HexChars[digest[i] shr 4];
    Result[2 + i * 2 + 0] := HexChars[digest[i] and $0F];
  end;
end;

function ExtIdFromPath(const FileName: string): string;
var
  base: string;
begin
  base := ExtractFileName(FileName);
  if LowerCase(ExtractFileExt(base)) = '.js' then
    base := Copy(base, 1, Length(base) - 3);
  Result := LowerCase(base);
end;

{ Strip leading "*" decoration from a manifest body line. }
function StripLineDecoration(const line: string): string;
var
  s: string;
begin
  s := Trim(line);
  if (Length(s) >= 1) and (s[1] = '*') then
    s := Trim(Copy(s, 2, MaxInt));
  Result := s;
end;

function ParseExtManifest(const Script: string): TExtManifest;
const
  STRICT_DQ = '"use strict"';
  STRICT_SQ = '''use strict''';
var
  s, body: string;
  startIdx, endIdx: integer;
  prologueLen: integer;
  lines, parts: TStringArray;
  i, j: integer;
  trimmed, lc, value: string;
  haveName: boolean;
  g: TExtPermGroup;

  function DirectiveValue(const Directive: string; out AValue: string): boolean;
  var
    rest: string;
  begin
    Result := False;
    if Copy(lc, 1, Length(Directive)) <> Directive then Exit;
    rest := Copy(trimmed, Length(Directive) + 1, MaxInt);
    if (rest <> '') and not (rest[1] in [' ', #9]) then Exit;
    AValue := Trim(rest);
    Result := True;
  end;

  procedure AddError(const Msg: string);
  begin
    Result.IsValid := False;
    if Result.ErrorMessage <> '' then
      Result.ErrorMessage := Result.ErrorMessage + sLineBreak;
    Result.ErrorMessage := Result.ErrorMessage + Msg;
  end;

begin
  Result.DisplayName := '';
  Result.Author := '';
  Result.Version := '';
  Result.Description := '';
  Result.Homepage := '';
  Result.License := '';
  Result.Requested := [];
  Result.IsValid := True;
  Result.ErrorMessage := '';

  s := Script;
  if s = '' then Exit;
  if Copy(s, 1, 3) = #$EF#$BB#$BF then
    Delete(s, 1, 3); // Permit UTF-8 files saved with a BOM.

  // Permit a compiler-emitted strict-mode prologue before the manifest.
  // TypeScript (unconditionally since 6.0) and Babel prepend '"use strict";'
  // when emitting a plain script, which would otherwise push the manifest off
  // byte one and silently strip a compiled extension of its name and perms.
  prologueLen := 0;
  if Copy(s, 1, Length(STRICT_DQ)) = STRICT_DQ then
    prologueLen := Length(STRICT_DQ)
  else if Copy(s, 1, Length(STRICT_SQ)) = STRICT_SQ then
    prologueLen := Length(STRICT_SQ);
  if prologueLen > 0 then
  begin
    Delete(s, 1, prologueLen);
    if (s <> '') and (s[1] = ';') then
      Delete(s, 1, 1);
    // Consume exactly one line ending (CRLF, CR or LF): the prologue excuses
    // its own line only. A blank line after it is still rejected, as it
    // would be in a file without one.
    if Copy(s, 1, 2) = #13#10 then
      Delete(s, 1, 2)
    else if (s <> '') and (s[1] in [#13, #10]) then
      Delete(s, 1, 1);
  end;

  startIdx := Pos('/*', s);
  if startIdx <> 1 then Exit;
  endIdx := PosEx('*/', s, startIdx + 2);
  if endIdx = 0 then Exit;

  body := Copy(s, startIdx + 2, endIdx - startIdx - 2);
  lines := body.Split([#13, #10], TStringSplitOptions.None);
  haveName := False;
  for i := 0 to High(lines) do
  begin
    trimmed := StripLineDecoration(lines[i]);
    if trimmed = '' then Continue;
    lc := LowerCase(trimmed);

    if DirectiveValue('@name', value) then
    begin
      Result.DisplayName := value;
      haveName := value <> '';
    end
    else if DirectiveValue('@copyright', value) then
      Result.Author := value
    else if DirectiveValue('@version', value) then
      Result.Version := value
    else if DirectiveValue('@description', value) then
      Result.Description := value
    else if DirectiveValue('@homepage', value) then
      Result.Homepage := value
    else if DirectiveValue('@license', value) then
      Result.License := value
    else if DirectiveValue('@perms', value) then
    begin
      parts := value.Split([',', ' ', #9], TStringSplitOptions.ExcludeEmpty);
      for j := 0 to High(parts) do
        if ParsePermName(parts[j], g) then
          Include(Result.Requested, g)
        else
          AddError('Unknown permission: ' + parts[j]);
    end
    else if (Pos('(c)', lc) = 1) or (Pos('copyright', lc) = 1) then
    begin
      if Result.Author = '' then Result.Author := trimmed;
    end
    else if trimmed[1] = '@' then
      AddError('Unknown manifest directive: ' + trimmed)
    else if not haveName then
    begin
      Result.DisplayName := trimmed;
      haveName := True;
    end;
  end;
end;

end.
