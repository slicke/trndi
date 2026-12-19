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
 *   from use of this software.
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
 * - 2026-12-19: Tests for ExtUnaskedUses and ExtUnaskedHint, and for its
 *   guards in any spacing and only on Trndi itself.
 * - 2026-12-19: Tests for uses and imports in any spacing.
 *)

unit ext_manifest_tests;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry, trndi.ext.perm;

type
  TExtensionManifestTests = class(TTestCase)
  published
    procedure TestExplicitManifest;
    procedure TestLegacyManifest;
    procedure TestUnknownPermissionIsRejected;
    procedure TestUnknownDirectiveIsRejected;
    procedure TestBaselinePermissionIsAccepted;
    procedure TestAsteriskDecorationIsStripped;
    procedure TestManifestMustStartTheFile;
    procedure TestUtf8BomIsAccepted;
    procedure TestUseStrictPrologueIsSkipped;
    procedure TestBlankLineAfterPrologueIsRejected;
    procedure TestUnaskedUses;
    procedure TestUnaskedUsesGuarded;
    procedure TestUnaskedHint;
  end;

implementation

procedure TExtensionManifestTests.TestExplicitManifest;
var
  manifest: TExtManifest;
begin
  manifest := ParseExtManifest('/*' + LineEnding +
    '@name Example extension' + LineEnding +
    '@copyright (c) Example author' + LineEnding +
    '@version 1.2.3' + LineEnding +
    '@description Demonstrates manifests' + LineEnding +
    '@homepage https://example.com/extension' + LineEnding +
    '@license MIT' + LineEnding +
    '@perms net, settings' + LineEnding +
    '*/');

  AssertTrue('manifest should be valid', manifest.IsValid);
  AssertEquals('name', 'Example extension', manifest.DisplayName);
  AssertEquals('copyright', '(c) Example author', manifest.Author);
  AssertEquals('version', '1.2.3', manifest.Version);
  AssertEquals('description', 'Demonstrates manifests', manifest.Description);
  AssertEquals('homepage', 'https://example.com/extension', manifest.Homepage);
  AssertEquals('license', 'MIT', manifest.License);
  AssertTrue('net requested', epNet in manifest.Requested);
  AssertTrue('settings requested', epSettings in manifest.Requested);
end;

procedure TExtensionManifestTests.TestLegacyManifest;
var
  manifest: TExtManifest;
begin
  manifest := ParseExtManifest('/* Legacy extension' + LineEnding +
    '(c) Existing author' + LineEnding + '@perms exec */');

  AssertTrue('legacy manifest should remain valid', manifest.IsValid);
  AssertEquals('legacy name', 'Legacy extension', manifest.DisplayName);
  AssertEquals('legacy author', '(c) Existing author', manifest.Author);
  AssertTrue('exec requested', epExec in manifest.Requested);
end;

procedure TExtensionManifestTests.TestUnknownPermissionIsRejected;
var
  manifest: TExtManifest;
begin
  manifest := ParseExtManifest('/*' + LineEnding + '@name Invalid' + LineEnding +
    '@perms net, netwerk' + LineEnding + '*/');

  AssertFalse('unknown permissions must reject the manifest', manifest.IsValid);
  AssertTrue('error identifies the unknown permission',
    Pos('netwerk', manifest.ErrorMessage) > 0);
end;

procedure TExtensionManifestTests.TestUnknownDirectiveIsRejected;
var
  manifest: TExtManifest;
begin
  manifest := ParseExtManifest('/*' + LineEnding + '@name Invalid' + LineEnding +
    '@auther Nobody' + LineEnding + '*/');

  AssertFalse('unknown directives must reject the manifest', manifest.IsValid);
  AssertTrue('error identifies the unknown directive',
    Pos('@auther', manifest.ErrorMessage) > 0);
end;

procedure TExtensionManifestTests.TestBaselinePermissionIsAccepted;
var
  manifest: TExtManifest;
begin
  // Baseline groups are always granted; naming them is pointless but legal.
  manifest := ParseExtManifest('/*' + LineEnding + '@name Baseline' + LineEnding +
    '@perms timers, net' + LineEnding + '*/');

  AssertTrue('baseline permission names must not reject the manifest',
    manifest.IsValid);
  AssertTrue('timers requested', epTimers in manifest.Requested);
  AssertTrue('net requested', epNet in manifest.Requested);
end;

procedure TExtensionManifestTests.TestAsteriskDecorationIsStripped;
var
  manifest: TExtManifest;
begin
  manifest := ParseExtManifest('/*' + LineEnding + ' * @name Decorated' + LineEnding +
    ' * @perms net' + LineEnding + ' */');

  AssertTrue('decorated manifest should be valid', manifest.IsValid);
  AssertEquals('decorated name', 'Decorated', manifest.DisplayName);
  AssertTrue('net requested', epNet in manifest.Requested);
end;

procedure TExtensionManifestTests.TestManifestMustStartTheFile;
var
  manifest: TExtManifest;
begin
  // A block that does not open the file yields no manifest at all - and no
  // error, so the extension loads nameless and without permissions.
  manifest := ParseExtManifest('#!/usr/bin/env node' + LineEnding +
    '/*' + LineEnding + '@name Too late' + LineEnding + '@perms net' + LineEnding + '*/');

  AssertTrue('a missing manifest is not an error', manifest.IsValid);
  AssertEquals('no name is picked up', '', manifest.DisplayName);
  AssertTrue('no permissions are requested', manifest.Requested = []);
end;

procedure TExtensionManifestTests.TestUtf8BomIsAccepted;
var
  manifest: TExtManifest;
begin
  manifest := ParseExtManifest(#$EF#$BB#$BF + '/* @name BOM extension */');

  AssertTrue('manifest after BOM should be valid', manifest.IsValid);
  AssertEquals('name after BOM', 'BOM extension', manifest.DisplayName);
end;

procedure TExtensionManifestTests.TestUseStrictPrologueIsSkipped;
var
  manifest: TExtManifest;
begin
  // TypeScript (6.0+ unconditionally) and Babel prepend a strict-mode
  // prologue when compiling an extension to a plain script; the manifest
  // right after it must still be found.
  manifest := ParseExtManifest('"use strict";' + LineEnding +
    '/*' + LineEnding + '@name Compiled' + LineEnding + '@perms net' + LineEnding + '*/');
  AssertTrue('manifest after "use strict"; should be valid', manifest.IsValid);
  AssertEquals('name after prologue', 'Compiled', manifest.DisplayName);
  AssertTrue('net requested after prologue', epNet in manifest.Requested);

  // Single quotes and CRLF line endings are tolerated too.
  manifest := ParseExtManifest('''use strict'';'#13#10'/* @name Compiled2 */');
  AssertTrue('single-quoted prologue accepted', manifest.IsValid);
  AssertEquals('name after single-quoted prologue', 'Compiled2', manifest.DisplayName);

  // The prologue only excuses itself, nothing else before the manifest.
  manifest := ParseExtManifest('"use strict"; var x = 1;' + LineEnding +
    '/* @name Too late */');
  AssertEquals('code between prologue and manifest still disqualifies it',
    '', manifest.DisplayName);
end;

procedure TExtensionManifestTests.TestBlankLineAfterPrologueIsRejected;
var
  manifest: TExtManifest;
begin
  // The prologue excuses exactly one line ending. Two in a row is a blank
  // line before the manifest, which disqualifies it just as it would in a
  // file without a prologue - for LF, CRLF and CR alike.
  manifest := ParseExtManifest('"use strict";'#10#10'/* @name Too late */');
  AssertEquals('blank LF line after prologue disqualifies the manifest',
    '', manifest.DisplayName);

  manifest := ParseExtManifest('"use strict";'#13#10#13#10'/* @name Too late */');
  AssertEquals('blank CRLF line after prologue disqualifies the manifest',
    '', manifest.DisplayName);

  manifest := ParseExtManifest('"use strict";'#13#13'/* @name Too late */');
  AssertEquals('blank CR line after prologue disqualifies the manifest',
    '', manifest.DisplayName);

  // A single line ending of any flavour remains fine.
  manifest := ParseExtManifest('"use strict";'#13'/* @name CR only */');
  AssertEquals('single CR after prologue accepted', 'CR only', manifest.DisplayName);
  manifest := ParseExtManifest('"use strict";'#10'/* @name LF only */');
  AssertEquals('single LF after prologue accepted', 'LF only', manifest.DisplayName);
end;

procedure TExtensionManifestTests.TestUnaskedUses;
begin
  AssertEquals('nothing used', '', ExtUnaskedUses('Trndi.on("reading", f);', []));
  AssertEquals('net used, not asked', 'Trndi.net needs net',
    ExtUnaskedUses('Trndi.net.fetch(url);', []));
  AssertEquals('net used and asked', '',
    ExtUnaskedUses('Trndi.net.fetch(url);', [epNet]));
  AssertEquals('a global', 'runCMD needs exec', ExtUnaskedUses('runCMD("ls");', []));
  AssertEquals('another object''s runCMD', '', ExtUnaskedUses('tool.runCMD("ls");', []));
  AssertEquals('a longer name', '', ExtUnaskedUses('Trndi.netStatus();', []));
  AssertEquals('two at once', 'Trndi.net needs net' + LineEnding +
    'Trndi.storage needs settings',
    ExtUnaskedUses('Trndi.storage.get("k"); Trndi.net.fetch(u);', []));
  AssertEquals('imported from the module', 'Trndi.net needs net',
    ExtUnaskedUses('import Trndi, { data, net as n } from "trndi";', []));
  AssertEquals('imported from elsewhere', '',
    ExtUnaskedUses('import { net } from "./lib/net.js";', []));
  AssertEquals('a tab before as', 'Trndi.net needs net',
    ExtUnaskedUses('import {net'#9'as n} from "trndi";', []));
  AssertEquals('a line break before as', 'Trndi.net needs net',
    ExtUnaskedUses('import {' + LineEnding + '  net' + LineEnding + '  as n' + LineEnding +
    '} from "trndi";', []));
  AssertEquals('many blanks after from', 'Trndi.net needs net',
    ExtUnaskedUses('import { net } from' + StringOfChar(' ', 60) + '"trndi";', []));
  AssertEquals('another module before trndi', '',
    ExtUnaskedUses('import { net } from "./n.js"; import "trndi";', []));
  AssertEquals('blanks around the dot', 'Trndi.net needs net',
    ExtUnaskedUses('Trndi . net.fetch(u);', []));
  AssertEquals('a chain broken over lines', 'Trndi.net needs net',
    ExtUnaskedUses('Trndi' + LineEnding + '  .net' + LineEnding + '  .fetch(u);', []));
  AssertEquals('another object with blanks', '', ExtUnaskedUses('MyTrndi . net.fetch(u);', []));
end;

procedure TExtensionManifestTests.TestUnaskedUsesGuarded;
begin
  AssertEquals('typeof', '',
    ExtUnaskedUses('if (typeof Trndi.net !== "undefined") Trndi.net.fetch(u);', []));
  AssertEquals('optional chaining', '', ExtUnaskedUses('Trndi.net?.fetch(u);', []));
  AssertEquals('permissions.has', '',
    ExtUnaskedUses('if (Trndi.permissions.has("exec")) runCMD("ls");', []));
  AssertEquals('capabilities', '',
    ExtUnaskedUses('if (Trndi.api.capabilities.storage) Trndi.storage.get("k");', []));
  AssertEquals('typeof another name guards nothing', 'Trndi.net needs net',
    ExtUnaskedUses('typeof Trndi.netStatus; Trndi.net.fetch(u);', []));
  AssertEquals('a guard for another permission', 'runCMD needs exec',
    ExtUnaskedUses('if (Trndi.permissions.has("net")) runCMD("ls");', []));
  AssertEquals('has with spaces', '',
    ExtUnaskedUses('if (Trndi.permissions.has( "exec" )) runCMD("ls");', []));
  AssertEquals('has in single quotes', '',
    ExtUnaskedUses('if (Trndi.permissions.has(''exec'')) runCMD("ls");', []));
  AssertEquals('has of a longer name', 'runCMD needs exec',
    ExtUnaskedUses('if (Trndi.permissions.has("execute")) runCMD("ls");', []));
  AssertEquals('a tab after typeof', '',
    ExtUnaskedUses('if (typeof'#9'Trndi.net !== "undefined") Trndi.net.fetch(u);', []));
  AssertEquals('typeof in brackets', '',
    ExtUnaskedUses('if (typeof(Trndi.net) !== "undefined") Trndi.net.fetch(u);', []));
  AssertEquals('typeofTrndi is a name of its own', 'Trndi.net needs net',
    ExtUnaskedUses('typeofTrndi.net; Trndi.net.fetch(u);', []));
  AssertEquals('?. on another object', 'Trndi.net needs net',
    ExtUnaskedUses('const MyTrndi = {}; MyTrndi.net?.fetch(u); Trndi.net.fetch(u);', []));
  AssertEquals('?. of a member named Trndi', 'Trndi.net needs net',
    ExtUnaskedUses('o.Trndi.net?.fetch(u); Trndi.net.fetch(u);', []));
  AssertEquals('a capability with spaces', '',
    ExtUnaskedUses('if (Trndi.api.capabilities . storage) Trndi.storage.get("k");', []));
  AssertEquals('a longer capability', 'Trndi.storage needs settings',
    ExtUnaskedUses('if (Trndi.api.capabilities.storageFull) Trndi.storage.get("k");', []));
  AssertEquals('capabilities with no flag guard nothing', 'Trndi.net needs net' + LineEnding +
    'Trndi.storage needs settings',
    ExtUnaskedUses('Trndi.api.capabilities; Trndi.net.fetch(u); Trndi.storage.get("k");', []));
end;

procedure TExtensionManifestTests.TestUnaskedHint;
begin
  AssertEquals('nothing unasked', 'TypeError: not a function',
    ExtUnaskedHint('TypeError: not a function', ''));
  AssertEquals('on the first line',
    'TypeError: not a function, perhaps as runCMD needs exec, which its @perms leaves out'
    + #10'    at <eval> (a.js:1)',
    ExtUnaskedHint('TypeError: not a function'#10'    at <eval> (a.js:1)', 'runCMD needs exec'));
  AssertEquals('lines joined',
    'ReferenceError: x is not defined, perhaps as a, b, which its @perms leaves out',
    ExtUnaskedHint('ReferenceError: x is not defined', 'a' + LineEnding + 'b'));
  AssertEquals('another error', 'Error: boom', ExtUnaskedHint('Error: boom', 'runCMD needs exec'));
end;

initialization
  RegisterTest(TExtensionManifestTests);

end.
