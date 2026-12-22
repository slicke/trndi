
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

(*
 * MODIFICATION NOTICE (GPLv3 Section 5):
 * - 2026-12-19: The Extensions page says what an extension uses that its
 *   @perms leaves out.
 * - 2026-11-04: Added cbHideFromCapture (hide Trndi from screen sharing).
 * - 2026-10-13: HelpOverflows measures the help text on a temporary bitmap
 *   instead of the strip's control canvas.
 * - 2026-09-27: Added cbMenuBarReading (macOS menu-bar status item).
 * - 2026-08-21: The {$ifndef X_WIN} around setDarkMode is documented as
 *   purely behavioral - the call compiles everywhere now that the method
 *   is in the base contract.
 * - 2026-01-11: Added settings UI controls for configuring Razer Chroma behavior
 *   separately for high/low alerts (dropdowns), in addition to the existing enable
 *   + normal-state options.
 * - 2026-02-03: Added a Proxy "Test proxy" button plus wiring so proxy settings
 *   load/save from the settings store, and a proxy-only connectivity test.
 * - 2026-07-13: Backend selection, credential validation, connection testing and
 *   the assisted browser login now go through the shared trndi.api.registry and
 *   trndi.weblogin units instead of per-form dispatch chains.
 * - 2026-07-15: TTS voice enumeration and Razer Chroma device detection are now
 *   deferred to their tabs' OnShow instead of running before the dialog opens,
 *   so the settings window appears faster.
 * - 2026-07-16: The extension list (reading + parsing every extension script)
 *   is likewise deferred to the Extensions tab's OnShow.
 * - 2026-07-16: The extension info panel now shows the granted permission
 *   groups (or pending/changed status) next to what the script requests.
 * - 2026-07-19: Settings export/import strings made translatable, overwrite
 *   prompt on export, empty-file guard on import; multi-user name validation
 *   no longer accepts [\]^_` characters; removed unused CodepointHex.
 * - 2026-08-12: On Windows the dark-mode call moved from FormCreate to a
 *   DoShow override so opening Settings no longer builds the window's
 *   control tree twice (self.Handle in FormCreate forced early creation).
 * - 2026-08-12: The Windows dark-mode call was dropped entirely (and with it
 *   the DoShow override, so the dialog no longer asks for its handle at all).
 *   It only darkened the DWM caption while the themed body stayed light.
 * - 2026-08-16: The General tab's trend-window group is laid out in three
 *   columns instead of two, and the dialog now measures each tab on show and
 *   grows by the worst overflow, replacing the fixed Qt6 height bump. The
 *   group's last row of radio buttons used to sit behind the bottom strip.
 * - 2026-08-16: The two original Dexcom entries carry a line recommending the
 *   Dexcom New backend. The recommendation sits on the entry the user already
 *   has selected, since one placed on the Dexcom New entries would only reach
 *   people already looking at them.
 * - 2026-08-16: The backend-warning strip on the General tab is 20px taller,
 *   so its label holds the three lines the Tandem, CareLink and original
 *   Dexcom captions already carry; the third line was being clipped.
 * - 2026-08-20: The Multi User tab no longer writes to storage while the
 *   dialog is open: color/nick edits are staged (kept when browsing the user
 *   list, where they were silently discarded before) and persisted by
 *   CommitUserAccounts only when the dialog is saved. Removing an account now
 *   asks for confirmation and offers to erase its stored settings, which used
 *   to linger with no way to delete them. The account panel's own Save button
 *   was removed — with edits staged automatically it had nothing left to do.
 * - 2026-08-20: The Multi User tab is laid out like the Extensions tab:
 *   accounts list on the left, an Account settings column on the right with
 *   the account name as its header and Remove at its foot, Add and help
 *   underneath. The wrapper panels inside the old bottom strip are gone.
 *)

unit uconf;

{$I ../../inc/native.inc}

interface

uses
Classes, Types, CheckLst, ComCtrls, ExtCtrls, Spin, StdCtrls, SysUtils, Forms, Controls, LazUTF8, LCLType, LCLVersion, LMessages,
Graphics, Dialogs, LCLTranslator, trndi.native, lclintf, process, FileUtil, trndi.weblogin{$ifdef X_MAC}, CocoaAll, nsutils.nshelpers{$endif},
slicke.ux.alert, slicke.ux.native, slicke.versioninfo, trndi.funcs, buildinfo, StrUtils, trndi.api, trndi.api.registry, razer.chroma, razer.chroma.factory, math, trndi.types, trndi.theme, base64, Variants{$ifdef TrndiExt}, trndi.ext.perm, trndi.ext.modules{$endif}{$ifdef X_WIN}, ComObj{$endif};

{$I ../../inc/defines.inc}
type

  {** Renders the dot-coloring preview strip. Implemented by umain
      (TfBG.RenderDotModePreview) — the dot color pipeline lives there, and
      umain cannot be used from here without a circular reference, so the
      dialog only hosts the paint surface and hands the rendering back. }
TDotPreviewEvent = procedure(ACanvas: TCanvas; const ARect: TRect;
  AModeIndex: integer; const ATheme: TTrndiTheme) of object;

  {** What the Display-tab miniature should draw, gathered by the dialog:
      the fonts being picked and the knobs whose live controls sit here. The
      captions themselves come from the live main window on the renderer's
      side — umain owns them. }
TDisplayPreviewData = record
  ValFont, ArrowFont, AgoFont: string; // font names as currently picked
  State: integer;                      // 0 = in range, 1 = high, 2 = low
  FreshRing: boolean;                  // cbDotFresh as currently checked
  GapRing: boolean;                    // cbDotGaps as currently checked
  TrendLine: boolean;                  // cbDotLine as currently checked
  LineWidth: integer;                  // cbDotLineWidth as currently picked (1..3)
  LineDots: integer;                   // cbDotLineDots as currently picked (0 normal, 1 small, 2 hidden)
  PredictDots: boolean;                // predictions + dot mode as currently checked
  DecimalSep: string;                  // edCommaSep as currently typed
end;

  {** Click targets the renderer reports back, so the dialog can map a click
      on the miniature to the right font picker without knowing the layout. }
TDisplayPreviewZones = record
  ValRect, ArrowRect, AgoRect: TRect;
end;

  {** Renders the Display-tab miniature main window. Implemented by umain
      (TfBG.RenderDisplayPreview) for the same reason as TDotPreviewEvent:
      the color/text pipeline lives there, and drawing through it is what
      keeps the preview from drifting from the real thing. }
TDisplayPreviewEvent = procedure(ACanvas: TCanvas; const ARect: TRect;
  AModeIndex: integer; const ATheme: TTrndiTheme;
  const AData: TDisplayPreviewData; out AZones: TDisplayPreviewZones) of object;

  { TfConf }

TfConf = class(TForm)
  bAdd: TButton;
  bExportSettings: TButton;
  bExtOpen: TButton;
  bFontReading: TButton;
  bFontArrow: TButton;
  bFontTime: TButton;
  bFontReset: TButton;
  bImportSettings: TButton;
  bTestSpeech: TButton;
  bResetHints: TButton;
  bTest: TButton;
  bLogin: TButton;
  bTestProxy: TButton;
  bRemove: TButton;
  bSysNotice: TButton;
  bCommon: TButton;
  bOK: TButton;
  bCancel: TButton;
  pnFooter: TPanel;
  pnHelpStrip: TPanel;
  bvHelpStrip: TBevel;
  lHelpText: TLabel;
  lHelpMore: TLabel;
  bWebAPI: TButton;
  bSysTouch: TButton;
  bTestAnnounce: TButton;
  btReset: TButton;
  Button3: TButton;
  bvExt: TBevel;
  bvExt1: TBevel;
  cbAlternate: TCheckBox;
  cbAutoStart: TCheckBox;
  cbBadgeTrend: TCheckBox;
  cbMenuBarReading: TCheckBox;
  cbBolusOverlay: TCheckBox;
  cbBolusOverlayAuto: TCheckBox;
  cbCarbOverlay: TCheckBox;
  cbChromaNormal: TCheckBox;
  cbChromaHigh: TComboBox;
  cbChromaLow: TComboBox;
  cbClock: TCheckBox;
  cbConnectivityButton: TCheckBox;
  cbCust: TCheckBox;
  cbCust1: TCheckBox;
  cbCustRange: TCheckBox;
  cbDotFresh: TCheckBox;
  cbDotGaps: TCheckBox;
  cbDotLine: TCheckBox;
  cbDotLineWidth: TComboBox;
  cbDotLineDots: TComboBox;
  cbNightDim: TCheckBox;
  seNightDimFrom: TSpinEdit;
  seNightDimTo: TSpinEdit;
  lNightDimTo: TLabel;
  cbAlertMissing: TCheckBox;
  cbLang: TComboBox;
  cbMoveDIffRight: TCheckBox;
  cbNoBorders: TCheckBox;
  cbHideFromCapture: TCheckBox;
  cbOnTop: TCheckBox;
  cbPredictDots: TCheckBox;
  cbProgress: TCheckBox;
  cbRangeColor: TCheckBox;
  cbShowSensorExpiry: TCheckBox;
  cbWarnLoHi: TCheckBox;
  cbTTS: TCheckBox;
  cbTTSVoice: TComboBox;
  cgNotifications: TCheckGroup;
  cbAlertHiLo: TCheckBox;
  cbAlertReservoir: TCheckBox;
  cbAlertSensor: TCheckBox;
  cbAlertBattery: TCheckBox;
  cbFlashLow: TCheckBox;
  cbFlashPerfect: TCheckBox;
  cbMultiTouch: TCheckBox;
  cbMusicPause: TCheckBox;
  cbNotice: TCheckBox;
  cbPredictions: TCheckBox;
  cbRotatingArrow: TCheckBox;
  cbPredictShort: TCheckBox;
  cbPredictShortFullArrows: TCheckBox;
  cbPredictShortMinutes: TComboBox;
  cbPredictShortSize: TComboBox;
  cbPrivacy: TCheckBox;
  cbHContrast: TCheckBox;
  cbMediaDisable: TCheckBox;
  edCommaSep: TEdit;
  eExt: TEdit;
  fsDiffScale: TFloatSpinEdit;
  fsPredictScale: TFloatSpinEdit;
  GroupBox10: TGroupBox;
  GroupBox11: TGroupBox;
  GroupBox12: TGroupBox;
  GroupBox13: TGroupBox;
  Label1: TLabel;
  Label13: TLabel;
  Label25: TLabel;
  Label36: TLabel;
  Label37: TLabel;
  Label38: TLabel;
  Label39: TLabel;
  Label40: TLabel;
  Label41: TLabel;
  Label42: TLabel;
  lExt: TLabel;
  Panel18: TPanel;
  Panel21: TPanel;
  Panel22: TPanel;
  Panel23: TPanel;
  Panel24: TPanel;
  edCommaSep1: TEdit;
  edProxyHost: TEdit;
  edProxyPass: TEdit;
  edProxyPort: TEdit;
  edProxyUser: TEdit;
  fsHi1: TFloatSpinEdit;
  fsLo1: TFloatSpinEdit;
  gbNetwork: TGroupBox;
  gbOverride1: TGroupBox;
  gbSettings: TGroupBox;
  Label33: TLabel;
  Label34: TLabel;
  Label35: TLabel;
  LabelProxyHost: TLabel;
  LabelProxyPass: TLabel;
  LabelProxyPort: TLabel;
  LabelProxyUser: TLabel;
  lConfigPredict: TLabel;
  lHiOver3: TLabel;
  lLounder2: TLabel;
  lSettingsHelp: TLabel;
  lSysWarnInfo: TLabel;
  lProxyDesc: TLabel;
  Panel19: TPanel;
  Panel20: TPanel;
  Panel25: TPanel;
  Panel26: TPanel;
  Panel3: TPanel;
  PanelProxyActions: TPanel;
  pDecimal: TPanel;
  pHints: TPanel;
  pbDotPreview: TPaintBox;
  pbDisplayPreview: TPaintBox;
  pbGraphPreview: TPaintBox;
  cbPreviewState: TComboBox;
  pnDeltaMax: TPanel;
  pnFontButtons: TPanel;
  pnMisc: TPanel;
  pnMisc1: TPanel;
  pnProxyConnection: TPanel;
  pnProxyCreds: TPanel;
  pnProxyHost: TPanel;
  pnProxyPass: TPanel;
  pnProxyPort: TPanel;
  pnProxyUser: TPanel;
  pnSysWarn: TPanel;
  rbPredictShortArrowOnly: TRadioButton;
  rbPredictShortShowValue: TRadioButton;
  cbTimeStamp: TCheckBox;
  cbTirIcon: TCheckBox;
  cbShowMean: TCheckBox;
  cbWebAPI: TCheckBox;
  cbOffBar: TCheckBox;
  cbPaintHiLo: TCheckBox;
  cbPaintHiLoRange: TCheckBox;
  cbPaintLines: TCheckBox;
  cbPos: TComboBox;
  cbHints: TCheckBox;
  cbSize: TCheckBox;
  cbSys: TComboBox;
  cbTIR: TCheckBox;
  cbTirColorBgCustom: TRadioButton;
  cbTirColor: TRadioButton;
  cbTirColorCustom: TRadioButton;
  cbColorPreset: TComboBox;
  cbTitleColor: TCheckBox;
  cbTouch: TCheckBox;
  cbUser: TColorButton;
  cbUserColor: TCheckBox;
  cbFlash: TCheckGroup;
  cbFlashHi: TCheckBox;
  cbTirBar: TColorButton;
  cbTirBarCustom: TColorButton;
  cbChroma: TCheckBox;
  cl_hi_bg: TColorButton;
  cl_hi_bg_cust: TColorButton;
  cl_hi_txt: TColorButton;
  cl_hi_txt_cust: TColorButton;
  cl_lo_bg: TColorButton;
  cl_lo_bg_cust: TColorButton;
  cl_lo_txt: TColorButton;
  cl_lo_txt_cust: TColorButton;
  cl_ok_bg: TColorButton;
  cl_ok_txt: TColorButton;
  eAddr: TEdit;
  edURLHigh: TEdit;
  edURLLow: TEdit;
  edURLPerfect: TEdit;
  edNick: TEdit;

  ePass: TEdit;
  edMusicHigh: TEdit;
  edMusicLow: TEdit;
  edMusicPerfect: TEdit;
  fsHi: TFloatSpinEdit;
  fsHiRange: TFloatSpinEdit;
  fsLo: TFloatSpinEdit;
  fsLoRange: TFloatSpinEdit;
  gbGraphDots: TGroupBox;
  gbGraphOverlays: TGroupBox;
  gbMulti: TGroupBox;
  gbUsers: TGroupBox;
  gbOverride: TGroupBox;
  gbAlertBehavior: TGroupBox;
  lAlertHiCol: TLabel;
  lAlertLoCol: TLabel;
  lAlertUrgCol: TLabel;
  lAlertDurRow: TLabel;
  lAlertHystRow: TLabel;
  gbMedia: TGroupBox;
  gbURL: TGroupBox;
  GroupBox1: TGroupBox;
  GroupBox2: TGroupBox;
  GroupBox3: TGroupBox;
  GroupBox4: TGroupBox;
  GroupBox5: TGroupBox;
  GroupBox6: TGroupBox;
  GroupBox7: TGroupBox;
  GroupBox8: TGroupBox;
  GroupBox9: TGroupBox;
  Image1: TImage;
  Label14: TLabel;
  Label18: TLabel;
  Label19: TLabel;
  Label20: TLabel;
  Label21: TLabel;
  Label22: TLabel;
  Label23: TLabel;
  Label24: TLabel;
  Label26: TLabel;
  Label27: TLabel;
  Label28: TLabel;
  Label30: TLabel;
  Label31: TLabel;
  Label32: TLabel;
  lChromaHigh: TLabel;
  lChromaLow: TLabel;
  lbExtensions: TCheckListBox;
  bExtReload: TButton;
  bExtResetPerms: TButton;
  lCopyright: TLabel;
  lExtCopyright: TLabel;
  lExtCount: TLabel;
  lArch: TLabel;
  lExtName: TLabel;
  lExtPerms: TLabel;
  lExtVersion: TLabel;
  lExtDesc: TLabel;
  lExtHomepage: TLabel;
  lExtLicense: TLabel;
  lbChroma: TListBox;
  lHiOver2: TLabel;
  lOS: TLabel;
  lPredictShortMinutes: TLabel;
  lPredictShortSize: TLabel;
  lProblematic: TLabel;
  lTestAnnounce: TLabel;
  lTitle: TLabel;
  Label7: TLabel;
  Label8: TLabel;
  lHiOver1: TLabel;
  lLounder1: TLabel;

  Label3: TLabel;
  Label5: TLabel;
  lUserName: TLabel;
  lWaitSys: TLabel;
  Label10: TLabel;
  Label11: TLabel;
  Label12: TLabel;
  Label15: TLabel;
  lPass: TLabel;
  Label4: TLabel;
  Label6: TLabel;
  Label9: TLabel;
  lAck: TButton;
  lbUsers: TListBox;
  lHiOver: TLabel;
  lLicense: TButton;
  lLounder: TLabel;
  lVersion: TLabel;
  lWarnPredict: TLabel;
  lWidgetset: TLabel;
  lWM: TLabel;
  Panel10: TPanel;
  Panel13: TPanel;
  Panel14: TPanel;
  Panel15: TPanel;
  Panel16: TPanel;
  Panel17: TPanel;
  pnSysInfo: TPanel;
  pcColors: TPageControl;
  Panel1: TPanel;
  Panel7: TPanel;
  Panel11: TPanel;
  Panel12: TPanel;
  Panel2: TPanel;
  Panel4: TPanel;
  Panel5: TPanel;
  Panel6: TPanel;
  Panel8: TPanel;
  Panel9: TPanel;
  pnBackend: TPanel;
  pnHelp: TPanel;

  pcMain: TPageControl;
  pnContent: TPanel;
  pnPageHeader: TPanel;
  pnSidebar: TPanel;
  lPageTitle: TLabel;
  lPageDesc: TLabel;
  edSearch: TEdit;
  tvNav: TTreeView;
  pnDisplay: TPanel;
  pnGraphPreview: TPanel;
  cbTirColorBg: TRadioButton;
  rbUnit: TRadioGroup;
  rbTrendWindow: TRadioGroup;
  rgDots: TRadioGroup;
  seTIR: TSpinEdit;
  seTTSRate: TSpinEdit;
  spDeltaMax: TSpinEdit;
  spTHRESHOLD: TSpinEdit;
  spTHRESHOLD1: TSpinEdit;
  spAlertDurHi: TSpinEdit;
  spAlertDurLo: TSpinEdit;
  spAlertDurUrg: TSpinEdit;
  fsAlertHystHi: TFloatSpinEdit;
  fsAlertHystLo: TFloatSpinEdit;
  fsAlertHystUrg: TFloatSpinEdit;
  tsAccess: TTabSheet;
  tsProxy: TTabSheet;
  tsAbout: TTabSheet;
  tsCommon: TTabSheet;
  tsAdvanced: TTabSheet;
  tsPredictions: TTabSheet;
  tsTir: TTabSheet;
  tsChroma: TTabSheet;
  tsExt: TTabSheet;
  tsBackgrounds: TTabSheet;
  tsTexts: TTabSheet;
  tsCustomRange: TTabSheet;
  tsGraphColors: TTabSheet;
  tsColors: TTabSheet;
  tsCustom: TTabSheet;
  tsDisplay: TTabSheet;
  tsTrendGraph: TTabSheet;
  tsGeneral: TTabSheet;
  tsIntegration: TTabSheet;
  tsMulti: TTabSheet;
  tsSystem: TTabSheet;
  procedure cbBolusOverlayChange(Sender: TObject);
  procedure cbDotLineChange(Sender: TObject);
  procedure bScaleAgoClick(Sender: TObject);
  procedure cbMediaDisableChange(Sender: TObject);
  procedure cbOnTopChange(Sender: TObject);
  function validateUser(var error: string): boolean;
  procedure bAddClick({%H-}Sender: TObject);
  procedure bResetHintsClick({%H-}Sender: TObject);
  procedure bCommonClick({%H-}Sender: TObject);
  procedure bExtOpenClick({%H-}Sender: TObject);
  procedure bExtReloadClick({%H-}Sender: TObject);
  procedure bExtResetPermsClick({%H-}Sender: TObject);
  procedure bFontReadingClick(Sender: TObject);
  procedure bFontArrowClick(Sender: TObject);
  procedure bFontTimeClick(Sender: TObject);
  procedure bFontResetClick(Sender: TObject);
  procedure bLimitsClick(Sender: TObject);
  procedure bRemoveClick({%H-}Sender: TObject);
  procedure bSysNoticeClick({%H-}Sender: TObject);
  procedure bSysTouchClick({%H-}Sender: TObject);
  procedure bTestAnnounceClick(Sender: TObject);
  procedure bTestClick(Sender: TObject);
  procedure bLoginClick(Sender: TObject);
  procedure bTestProxyClick(Sender: TObject);
  procedure bTestSpeechClick(Sender: TObject);
  procedure cbTTSChange(Sender: TObject);
  procedure PopulateTTSVoices;
  procedure bExportSettingsClick(Sender: TObject);
  procedure bImportSettingsClick(Sender: TObject);
  procedure btResetClick(Sender: TObject);
  procedure cbColorPresetChange(Sender: TObject);
  procedure pbDotPreviewPaint(Sender: TObject);
  procedure pbDisplayPreviewPaint(Sender: TObject);
  procedure pbDisplayPreviewMouseDown(Sender: TObject; Button: TMouseButton;
    {%H-}Shift: TShiftState; X, Y: integer);
  procedure Button1Click(Sender: TObject);
  procedure Button3Click(Sender: TObject);
  procedure bWebAPIClick(Sender: TObject);
  procedure cbCust1Change(Sender: TObject);
  procedure cbCustChange(Sender: TObject);
  procedure cbCustRangeChange(Sender: TObject);
  procedure fsLoEditingDone(Sender: TObject);
  procedure fsHiEditingDone(Sender: TObject);
  procedure fsLoRangeEditingDone(Sender: TObject);
  procedure fsHiRangeEditingDone(Sender: TObject);
  procedure cbPosChange(Sender: TObject);
  procedure cbPredictionsChange(Sender: TObject);
  procedure cbPredictShortChange(Sender: TObject);
  procedure cbPredictShortFullArrowsChange(Sender: TObject);
  procedure cbPredictShortMinutesChange(Sender: TObject);
  procedure cbPredictShortSizeChange(Sender: TObject);
  procedure cbSysChange({%H-}Sender: TObject);
  procedure cbUserClick({%H-}Sender: TObject);
  procedure cbUserColorChanged({%H-}Sender: TObject);
  procedure edCommaSep1Change(Sender: TObject);
  procedure edCommaSepChange(Sender: TObject);
  procedure edNickChange(Sender: TObject);
  procedure ePassEnter(Sender: TObject);
  procedure ePassExit(Sender: TObject);
  procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
  procedure ProxyEditChange({%H-}Sender: TObject);
  procedure FormCreate({%H-}Sender: TObject);
  procedure FormDestroy({%H-}Sender: TObject);
  procedure FormResize({%H-}Sender: TObject);
  procedure FormShow({%H-}Sender: TObject);
  procedure fsHi1Change({%H-}Sender: TObject);
  procedure fsHiChange({%H-}Sender: TObject);
  procedure fsLo1Change({%H-}Sender: TObject);
  procedure fsLoChange({%H-}Sender: TObject);
  procedure Label12Click(Sender: TObject);
  procedure lAckClick(Sender: TObject);
  procedure lExtHomepageClick({%H-}Sender: TObject);
  procedure lbExtensionsClickCheck(Sender: TObject);
  procedure lbExtensionsDblClick(Sender: TObject);
  procedure lbExtensionsSelectionChange(Sender: TObject; User: boolean);
  procedure lbUsersSelectionChange(Sender: TObject; User: boolean);
  procedure lConfigPredictClick({%H-}Sender: TObject);
  procedure lLicenseClick({%H-}Sender: TObject);
  procedure lSysWarnInfoClick({%H-}Sender: TObject);
  procedure pcColorsChange({%H-}Sender: TObject);
  procedure pcMainChange({%H-}Sender: TObject);
  procedure rbUnitClick({%H-}Sender: TObject);
  procedure spTHRESHOLD1Change({%H-}Sender: TObject);
  procedure spTHRESHOLDChange({%H-}Sender: TObject);
  procedure tbAdvancedChange({%H-}Sender: TObject);
  procedure ToggleBox1Change(Sender: TObject);
  procedure tsAccessShow({%H-}Sender: TObject);
  procedure tsChromaShow({%H-}Sender: TObject);
  procedure tsCommonShow(Sender: TObject);
  procedure tvNavChange({%H-}Sender: TObject; Node: TTreeNode);
  procedure edSearchChange({%H-}Sender: TObject);
  procedure tsExtShow({%H-}Sender: TObject);
  procedure tsProxyShow(Sender: TObject);
  procedure tsSystemShow(Sender: TObject);
  procedure bOKClick({%H-}Sender: TObject);
  procedure lHelpMoreClick({%H-}Sender: TObject);
  procedure edSearchKeyDown({%H-}Sender: TObject; var Key: word;
    {%H-}Shift: TShiftState);
private
  FProxyLoading: boolean;
  {** True while umain fills the dialog from the stored settings. See the
      SettingsLoading property. }
  FSettingsLoading: boolean;
  FTTSVoicesLoaded: boolean;
  FChromaListLoaded: boolean;
  {** Extensions folder stashed by DeferExtensionList; scanned on the
      Extensions tab's first OnShow, then cleared. }
  FExtDeferredPath: string;
  FExtPaths: TStringList;
  FOnReloadExtensions: TNotifyEvent;
  {** Nesting counter that parks ApplyRangeBounds while the limit spin edits
      are being rewritten in bulk (unit conversion), see ApplyRangeBounds. }
  FRangeBoundsHeld: integer;
  {** Stored 'remote.type' that no longer resolves to a registered backend;
      empty otherwise. See the UnknownBackend property. }
  FUnknownBackend: string;
  {** 'remote.creds' as it stood when the dialog loaded. See the LoadedCreds
      property. }
  FLoadedCreds: string;
  {** Dot preview renderer injected by umain. See TDotPreviewEvent. }
  FOnDotPreview: TDotPreviewEvent;
  {** Display preview renderer injected by umain. See TDisplayPreviewEvent. }
  FOnDisplayPreview: TDisplayPreviewEvent;
  {** The control on the shown page that the search box last matched;
      Enter in the search box moves focus to it. Nil when the page matched
      by its title/description only, or when nothing is being searched. }
  FSearchHit: TControl;
  {** Four bars framing FSearchHit for a moment after a search lands on it,
      and the timer that takes them down again. See ShowHighlight. }
  FHighlight: array[0..3] of TShape;
  FHighlightTimer: TTimer;
  {** The control whose help the strip at the bottom currently shows; nil
      while it shows the idle prompt. See ShowHelpFor. }
  FHelpSource: TControl;
  {** ActiveControl as AppUserInput last saw it, so a keyboard focus change
      can be told apart from the mouse merely moving. }
  FLastFocus: TWinControl;
  {** The fonts being picked for the reading, arrow and "ago" readouts. The
      Display miniature draws with these; only the names are persisted. }
  FFontVal, FFontArrow, FFontAgo: TFont;
  {** Click targets as the renderer last reported them; hit-tested in
      pbDisplayPreviewMouseDown. }
  FPreviewZones: TDisplayPreviewZones;
  {** Multi User tab staging. Nothing on that tab is written to storage while
      the dialog is open — color/nick edits are staged in these lists and only
      CommitUserAccounts (called from umain's save path, i.e. after the user
      answered Yes to saving) persists them. This keeps the tab consistent
      with every other tab, which is also cancellable. Keys are account names,
      with USER_KEY_DEFAULT standing in for the default account ('-' can never
      collide, account names are letters/digits/spaces only). }
  FUserNicks: TStringList;
  FUserColors: TStringList;
  {** Accounts removed with "erase settings"; wiped on commit. A plain remove
      keeps the settings so re-adding the same name restores the account. }
  FUserErased: TStringList;
  {** Staging key of the account currently shown in gbMulti; '' when none. }
  FShownUserKey: string;
  {** True when the account panel's fields differ from what was loaded or
      last staged — set by their OnChange handlers, cleared when the fields
      are (re)filled or staged. }
  FUserDirty: boolean;
  {** Staging key for a list row: USER_KEY_DEFAULT for the default account
      row (caption starts with '-'), the account name otherwise. }
  function UserKeyOf(const item: string): string;
  {** Stage the account panel's pending edits (if any) under FShownUserKey. }
  procedure StageShownUserEdits;
  {** Point tnative at the account behind a staging key. }
  procedure SetConfigUserFromKey(const key: string);
  {** Open the shared font picker for one of the preview fonts and repaint
      the miniature on OK. }
  procedure PickDisplayFont(target: TFont; const title, sample: string);
  procedure LoadProxySettingsIntoUI;
  procedure SaveProxySettingsFromUI;
  procedure getAPILabels(out user, pass: string);
  {** Metaclass of the backend currently selected in cbSys, or nil. }
  function selectedAPIClass: TrndiAPIClass;
  {** Show/hide the browser-login button and username field for the current
      backend, based on selectedAPIClass.supportsWebLogin. }
  procedure updateWebLoginUI;
  {** Pixels by which a tab's alTop stack runs past the tab's alBottom band
      (or past the tab itself, when it has none); <= 0 when the page fits. }
  function PageOverflow(APage: TTabSheet): integer;
  {** (Re)populate the sidebar tree: category nodes with the pages as child
      nodes, each page node's Data pointing at its TTabSheet. }
  procedure BuildNavTree;
  {** One-line explanation shown under the page title in the header. }
  function PageDescription(APage: TTabSheet): string;
  {** True when the page's caption, description or any visible control
      caption on it contains Query (case-insensitive). }
  function PageMatchesSearch(APage: TTabSheet; const Query: string): boolean;
  {** First visible control under AParent (depth first, in layout order)
      whose caption - or, for radio/check groups, item list - contains
      Query; nil when none does. }
  function FirstMatchingControl(AParent: TWinControl;
    const Query: string): TControl;
  {** Frame the first control on the shown page that matches the search
      box, revealing it first; clears the frame when nothing matches or
      the box is empty. Runs whenever the query or the shown page changes. }
  procedure HighlightSearchMatch;
  {** Make AControl visible on screen: flip any nested tab it sits on and
      scroll any scroll box it sits in. }
  procedure RevealControl(AControl: TControl);
  {** Draw the four highlight bars around AControl and start the timer that
      hides them again. }
  procedure ShowHighlight(AControl: TControl);
  procedure HideHighlight;
  procedure HighlightTimerTick({%H-}Sender: TObject);
  {** Move keyboard focus to FSearchHit (or the control it labels). }
  procedure FocusSearchHit;
  {** Place OK/Cancel along the footer's right edge in this platform's
      order - affirmative first on Windows, last on macOS and GNOME, the
      same rule the Slicke dialogs follow. }
  procedure LayoutFooterButtons;
  {** Attach the explanation of each setting to its control (or to the
      group/row holding it) as the control's Hint. The help strip and the
      search both read from there. Runs on show, so a text that quotes a
      run-time value (MAX_MIN) is current. }
  procedure AssignHelpTexts;
  {** AControl or its nearest ancestor that carries a Hint; nil when none
      does before the form is reached. }
  function HelpSourceOf(AControl: TControl): TControl;
  {** Put ASource's help in the strip, with the "More" link when the text
      does not fit or the setting has a longer write-up; nil shows the idle
      prompt. Idempotent, so it can run on every mouse move. }
  procedure ShowHelpFor(ASource: TControl);
  {** True when AText needs more lines than the strip's label has. }
  function HelpOverflows(const AText: string): boolean;
  {** Application-wide input hook: re-aim the help strip at the control
      that just took focus, else at the setting under the mouse. Over
      anything else - the strip itself, a gap, the sidebar - the text is
      held, so "More" can be reached and clicked. Lazarus 4.99+ passes
      the whole message record instead of just its number. }
  procedure AppUserInput({%H-}Sender: TObject;
    {$IF LCL_FULLVERSION >= 4990000}var {%H-}Msg: TLMessage{$ELSE}{%H-}Msg: cardinal{$ENDIF});
  {** The selected data source's description and driver credit, in a
      dialog (the long form of cbSys's help). }
  procedure ShowBackendInfo;
  {** Flip the page control to APage and rewrite the header title and
      description. Idempotent; the one place a nav choice takes effect. }
  procedure ActivateNavPage(APage: TTabSheet);
public
  chroma: TRazerChromaBase;
  {** Saved TTS voice selection, applied by EnsureTTSVoices once the voice
      list has actually been enumerated (deferred to the Accessibility tab). }
  pendingTTSVoiceIndex: integer;
  pendingTTSVoiceName: string;
  {** Activate a page through the sidebar, keeping tree selection, page
      control and header in step. Public so the main window can open
      Settings on a specific page. }
  procedure SelectPage(APage: TTabSheet);
  procedure EnsureTTSVoices;
  procedure PopulateChromaDevices;
  procedure UpdatePredictionStates;
  {** Persist the Multi User tab: wipe accounts removed with "erase settings"
      and write the staged color/nick edits. Called by umain's save path after
      the user confirmed saving; cancelling the dialog discards everything. }
  procedure CommitUserAccounts;
  {** Constrain the custom range spin edits to the low/high limit spin edits.
      The custom range subdivides the low/high area, so it can never sit
      outside it. Call after loading values or switching unit. }
  procedure ApplyRangeBounds;
  procedure LoadExtensionList(const ExtensionsPath: string);
  procedure DeferExtensionList(const ExtensionsPath: string);
  {** Assign the captions the .po file cannot pick up from the .lfm.
      @seealso(ApplyCaptionsFromResources implementation notes) }
  procedure ApplyCaptionsFromResources;
  {** Load a palette into the ten color pickers on the Colors tab. Nothing is
      persisted here — the pickers are read back on dialog close like any
      hand-picked color. }
  procedure ApplyThemeToPickers(const theme: TTrndiTheme);
  {** The ten picker colors gathered into the record the preview renderer
      takes, so it previews what *would* be saved, not what currently is. }
  function ThemeFromPickers: TTrndiTheme;
  {** Repaint both previews (dot strip and Display miniature); hooked to
      everything that changes what they show (mode radio, color pickers,
      presets, reset, preview state, fonts). }
  procedure RefreshDotPreview({%H-}Sender: TObject);
  {** Blank the Extension Info panel; optional rows are hidden, not emptied,
      so the visible rows stay packed against the top of the panel. }
  procedure ClearExtensionInfo;
  {** Show an optional manifest row, hiding it when the value is absent.
      Fmt is a single-%s format string, or '' to show Value verbatim. }
  procedure SetExtInfoLabel(ALabel: TLabel; const Value, Fmt: string);
  {** True once the TTS voice list has been enumerated; while false the
      cbTTSVoice selection is not meaningful and must not be persisted. }
  property TTSVoicesLoaded: boolean read FTTSVoicesLoaded;
  {** The stored 'remote.type' when it no longer resolves to a registered
      backend. The loader sets it and leaves cbSys unselected; cbSysChange
      explains the situation and the save path preserves the stored value
      until a real backend is picked. }
  property UnknownBackend: string read FUnknownBackend write FUnknownBackend;
  {** The credential blob as it stood when the dialog loaded, so the save path
      can tell an edit apart from a value the backend rotated underneath it.
      Backends that refresh tokens (CareLink) write 'remote.creds' from the
      fetch thread, which keeps running while this dialog is modal — saving the
      field unconditionally would put the stale blob back and, because those
      refresh tokens are single-use, kill the stored login. }
  property LoadedCreds: string read FLoadedCreds write FLoadedCreds;
  {** Set while the dialog is being filled from the stored settings. Assigning
      a control's value fires its OnChange, and a handler that explains the
      setting in a popup must stay quiet then - the user has not touched
      anything yet, they only opened Settings. umain's ShowSettings raises and
      lowers this around the load. }
  property SettingsLoading: boolean read FSettingsLoading write FSettingsLoading;
  {** Renderer for the dot-coloring preview strip; umain assigns
      TfBG.RenderDotModePreview here before showing the dialog. The strip
      stays blank when unassigned. }
  property OnDotPreview: TDotPreviewEvent read FOnDotPreview write FOnDotPreview;
  {** Renderer for the Display-tab miniature main window; umain assigns
      TfBG.RenderDisplayPreview here before showing the dialog. The box
      stays blank when unassigned. }
  property OnDisplayPreview: TDisplayPreviewEvent read FOnDisplayPreview
    write FOnDisplayPreview;
  {** The fonts the Display miniature previews, seeded by umain from the live
      labels and read back on save. Assign via TFont.Assign/.Name — the
      objects are owned by the dialog. }
  property FontVal: TFont read FFontVal;
  property FontArrow: TFont read FFontArrow;
  property FontAgo: TFont read FFontAgo;
  property OnReloadExtensions: TNotifyEvent read FOnReloadExtensions
    write FOnReloadExtensions;
end;

var
tnative: TrndiNative;

const
  {** Staging key for the default account on the Multi User tab; account names
      are letters/digits/spaces only, so '-' can never collide. }
USER_KEY_DEFAULT = '-';

resourcestring
// Sidebar navigation: category rows, page names and the one-line description
// shown under the page title. The page names double as the tab sheet captions
// (assigned in ApplyCaptionsFromResources — .lfm captions are placeholders,
// see the note above that procedure).
RS_NAV_SEARCH = 'Search settings';
// Help strip at the bottom of every page
RS_HELP_IDLE = 'Point at a setting, or tab to it, to read what it does.';
RS_HELP_MORE = 'More...';
RS_NAV_CONNECTION = 'Connection';
RS_NAV_GLUCOSE = 'Glucose';
RS_NAV_APPEARANCE = 'Appearance';
RS_NAV_FEATURES = 'Integrations';
RS_NAV_APP = 'App & system';
RS_PAGE_ESSENTIALS = 'Essentials';
RS_PAGE_DATASOURCE = 'Data source';
RS_PAGE_PROXY = 'Proxy';
RS_PAGE_RANGES = 'Glucose & ranges';
RS_PAGE_ALERTS = 'Alerts';
RS_PAGE_PREDICTIONS = 'Predictions';
RS_PAGE_DISPLAY = 'Display';
RS_PAGE_TRENDGRAPH = 'Trend graph';
RS_PAGE_COLORS = 'Colors';
RS_PAGE_FINETUNE = 'Fine-tuning';
RS_PAGE_INTEGRATIONS = 'Music & links';
RS_PAGE_CHROMA = 'Razer Chroma';
RS_PAGE_EXTENSIONS = 'Extensions';
RS_PAGE_ACCESS = 'Accessibility';
RS_PAGE_ACCOUNTS = 'Accounts';
RS_PAGE_SYSTEM = 'System';
RS_PAGE_GRAPH_COLORS = 'Graph';
RS_PAGE_ABOUT = 'About';
RS_PD_DATASOURCE = 'Where Trndi fetches your readings from, and the login it uses.';
RS_PD_PROXY = 'Route Trndi''s network traffic through a proxy server.';
RS_PD_RANGES = 'Your unit, your high/low limits and your ideal target range.';
RS_PD_ALERTS = 'When and how Trndi warns you about highs, lows and missing readings.';
RS_PD_PREDICTIONS = 'Experimental: let Trndi estimate where your glucose is heading.';
RS_PD_DISPLAY = 'Fonts and what is shown in the main window.';
RS_PD_TRENDGRAPH = 'How much history the trend dots show, and what is drawn on them.';
RS_PD_COLORS = 'The colors used for high, OK and low readings.';
RS_PD_FINETUNE = 'Sizes, scales and other tweaks most people never need.';
RS_PD_INTEGRATIONS = 'Play music or call a web address when readings go high or low.';
RS_PD_CHROMA = 'Light up Razer keyboards and mice with your readings.';
RS_PD_EXTENSIONS = 'JavaScript plugins that extend Trndi.';
RS_PD_ACCESS = 'Text-to-speech, high contrast and in-app explanations.';
RS_PD_ACCOUNTS = 'Track more than one person from the same Trndi.';
RS_PD_SYSTEM = 'System information, autostart, web access and settings backup.';
RS_PD_ABOUT = 'Version, license, the libraries Trndi uses, and updates.';
RS_ESSENTIALS_INTRO = 'The settings most people look for. Each one also lives on its own page in the list to the left.';

RS_GB_TREND_DOTS = 'Trend dots';
RS_GB_GRAPH_OVERLAYS = 'Overlays';
RS_DOT_LINE = 'Draw a line connecting the trend dots';
// Order must match the ux.dot_line_width setting (1..3), see cbDotLineWidth.
RS_DOT_LINE_THIN = 'Thin';
RS_DOT_LINE_NORMAL = 'Normal';
RS_DOT_LINE_THICK = 'Thick';
// Order must match the ux.dot_line_dots setting (0..2), see cbDotLineDots.
RS_DOT_LINE_DOTS_NORMAL = 'Normal dots';
RS_DOT_LINE_DOTS_SMALL = 'Small dots';
RS_DOT_LINE_DOTS_HIDDEN = 'No dots';

RS_HINTS_ENABLE = 'Explain parts of the window when they are clicked';
RS_HINTS_RESET_BTN = 'Show hidden explanations';
RS_HINTS_RESET = 'The explanations you hid will be shown again.';
RS_ALERT_HYSTERESIS_MGDL = 'Clear margin (mg/dL)';
RS_ALERT_HYSTERESIS_MMOL = 'Clear margin (mmol/L)';
RS_MUST_PERSIST_HELP = 'An alert will only trigger if the condition has been true continuously for this many minutes. Set to 0 to trigger immediately.';
RS_CLEAR_MARGIN_HELP = 'Once an alert triggers, the reading must recover this many units past the threshold before the alert can fire again.';
RS_EMPTY_PROXY = 'Proxy host is empty.';

RS_EXPORT_TITLE = 'Export Settings';
RS_IMPORT_TITLE = 'Import Settings';
RS_SETTINGS_FILTER = 'Settings files (*.trndi)|*.trndi|All files (*.*)|*.*';
RS_EXPORT_EMPTY = 'No settings to export.';
RS_EXPORT_OK = 'Settings exported successfully.';
RS_IMPORT_EMPTY = 'The selected file is empty.';
RS_IMPORT_OK = 'Settings imported successfully. You need to restart Trndi for all changes to take effect. Do NOT save when exiting the settings dialog!';
RS_IMPORT_FAIL = 'Error importing settings: %s';

RS_DRIVER_CONTRIBUTOR = 'Driver contributor: ';

RS_DEBUG_BACKEND_LABEL = '(Ignored for debug backend)';

RS_PROGRESS_HELP = 'Shows a bar along the left edge that counts down to the next update.';
RS_CLOCK_HELP = 'Every 20 seconds the time and the reading trade places for 5 seconds: the time fills the window while the reading moves to the top. In fullscreen and kiosk mode the time rests at the top in between.';
RS_ALTERNATE_HELP = 'Swaps the positions of the reading and the trend arrow at every update.';
RS_BADGE_TREND_HELP = 'Puts the current trend arrow on Trndi''s taskbar or Dock icon.';
RS_MENUBAR_READING_HELP = 'Shows the current reading in the system menu bar, where the platform has one.';

RS_DISPLAY_ADVANCED_HELP = 'When supported by the backend, the sensor expiration time can be shown in Trndi';

RS_RANGE_COLOR_HELP = 'Fills the window background with the color of your current range: in range, high or low.';
RS_ON_TOP_HELP = 'Keeps the Trndi window above every other window.';
RS_HIDE_FROM_CAPTURE_HELP = 'You still see Trndi, but screen sharing in meetings, recordings and screenshots leave its windows out. The Dock, taskbar and notifications can still show your reading.';
RS_NO_BORDERS_HELP = 'Hides the window frame and title bar. Whether this works depends on the operating system.';
RS_WINDOW_POS_HELP = 'Where on the screen Trndi opens when it starts.';
RS_REMEMBER_SIZE_HELP = 'Restores the window to the size it had when Trndi was last closed.';

RS_Multi_User_Help =
  'Trndi supports <b>more than one user</b>, this is called the <i>multi user mode</i>.'+sHTMLLineBreak+'In this section you can add/remove accounts. There''s <i>always</i> a default account which cannot be deleted.'+LineEnding+
  'Accounts have their own settings and remote servers, and are <i>"sandboxed"</i>.'+sHTMLLineBreak+sHTMLLineBreak+'Start a new instance of Trndi to log in to a given user account.';

RS_Use_URL_Help =
  'Trndi can load a URL when high or low in your default web browser.';

RS_Custom_Range_Help =
  'Override/set your own limits for the custom range. This is your personal ideal goal, within the high/low area. To shade it in the graph, see Colors → Graph.';

RS_Threashold_Lines_Help =
  'Trndi can draw a line on the graph''s background, to represent where your high/low limits are.';

RS_BADGE_FLASH_HELP =
  'This controls how Trndi''s icon in the status bar and/or tray will notify you visually.';

RS_Warn_HiLow =
  'This will show an overlay on the screen when a low or high is predicted';

RS_SHORT_MODE_HELP =
  'Only one reading will show, as just an arrow or a single prediction';

RS_ROTATING_ARROW_HELP =
  'Instead of the fixed up/steady/down arrows, the trend arrow is rotated smoothly to match how fast your glucose is changing: nearly flat for small changes and leaning further down (or up) the faster it moves.';

RS_NOTIFICATION_HELP =
  'Trndi will show a system notification (if available) when your reading is in a dangerous state. Alerts will trigger once when hi/low and every 15 minutes when readings are missing.';

RS_COLOR_BG =
  'Trndi can draw a rectangle/background in the graph''s background, to visually represent your high and low limits.';

RS_OVERRIDE_LANGUAGE =
  'Choose which language to run Trndi in. Should you choose the wrong one, you can press the Windows/"meta" button at start to force English!';

RS_FONT_HELP =
  'You can change the font of the reading, time and arrow. Click on the respective item here to change the font';

RS_OVERRIDE_HELP =
  'Set your own high and low limits here. They take precedence over whatever your data source reports.'
  + #10 + #10 +
  'Nightscout, xDrip, CareLink and LibreLinkUp all send their own limits, so with those this is normally not needed.'
  + #10 + #10 +
  'Dexcom and Tandem Source do not provide any limits, so with those you set them here.';
RS_OVERRIDE_NS =
  'You are using the NightScout backend, you should set these values on your server (if possible), as Trndi uses your NightScout preferences by default';

RS_PRIVACY_HELP =
  'When in Privacy Mode, the actual blood glucose value is hidden. Trndi will only tell the user if it''s good, high or low.';

RS_PREDICTION_HORIZON =
  'The prediction horizon is how far in the future Trndi will show predictions, when just showing one. This is not an exact time, it may vary, it''s just a target time.';

RS_PREDICTION_HELP =
  'Trndi can predict/guess what your reading will be in the future. This will be shown in the lower right part of the screen.';

RS_OUTDATED_HELP =
  'This is the time after which Trndi will show the "no recent" readings overlay. Trndi checks this when updating from the remote server, not every minute.';

RS_DELTA_MAX =
  'When the previous reading is missing, use the next available reading within this many 5-minute-intervals to calculate delta.';

RS_TIMESTAMP_HELP =
  'By default Trndi shows the amount of minutes since the last reading, this setting allows you to display the time of the last reading instead.';

RS_DEX =
  'Dexcom servers do not provide high and low limits.'+sLineBreak+'Set your own on the Glucose & ranges page, or under Essentials.';

RS_DEX_OLD =
  'The "Dexcom New" backend is recommended - new features are added there.';

RS_BETA =
  'This backend is in a beta stage, it may not work as intended!'+sLineBreak+' If possible, choose another backend.';

RS_XDRIP =
  'Make sure you are on the same network as the xDrip app.'+sLineBreak+'Make sure that web access is turned on.';

RS_TANDEM =
  'This backend is in a beta stage, it may not work as intended!'+sLineBreak+'Some accounts only get new readings from Tandem Source once an hour; Trndi may then report the reading as outdated.'+sLineBreak+'Please set your own thresholds in the Customization tab.';

RS_CARELINK =
  'This backend is in a beta stage, it may not work as intended!'+sLineBreak+'Medtronic requires token data captured from a one-time browser login — that setup is permanent, see the CareLink guide.'+sLineBreak+'Use a Care Partner (follower) account. Data may lag behind the pump.';

RS_LLU =
  'This backend is in alpha stage, it may not work as intended!'+sLineBreak+'Sign in with your LibreLinkUp (follower) account, not the LibreLink account on the phone wearing the sensor.'+sLineBreak+'Sharing must already be set up and the invitation accepted — see the LibreLinkUp guide.';

RS_DEBUG_WARN =
  'This is a debug backend. It''s used for testing purposes only!'+sLineBreak+'No data will be sent to any remote server.';

RS_BACKEND_GONE =
  'The configured data source (%s) is not available in this version of Trndi.'+sLineBreak+'Pick a data source below. Your settings are kept until you do.';

RS_BACKEND_DEBUG_GONE =
  'This profile is set to a debug data source (%s), which only exists in test builds of Trndi.'+sLineBreak+'Pick a real data source below. Your settings are kept until you do.';

RS_DISABLE_MEDIA = 'This turns off all media-related features. Can speed up start.';

RS_SCALE_DIFF_HELP = 'You can change the scale/size of the difference in reading since last, by entering a scale factor';

RS_PRED_SCALE_HELP = 'When predictions are enabled, this controls the size adjustment of the predictions';

RS_CONNECT_HELP = 'This will display a badge showing the internet connectivity status in the top.';

RS_DIFF_RIGHT_HELP = 'This controls if the difference/delta will show center or right (when predictions are on, this will swap the position of the values)';

RS_Full_Arrow_Set_Help = 'This will display all prediction arrows, by default Trndi just shows going up, down or steady';

RS_DECIMAL_HELP = 'This replaces the decimal separator, eg setting "," will show the reading as 5,5 instead of 5.5';

RS_ERR_PASSWORD = 'You must enter a password';
RS_ERR_NO_BACKEND =
  'No data source is selected.'+sLineBreak+'Pick one in the list under Backend — Trndi cannot fetch any readings without it.';
RS_ERR_EMAIL = 'You must enter a valid e-mail address';
RS_ERR_ADDRESS = 'Address must start with http(s)://';
RS_ERR_CARELINK_TOKEN = 'The credential must be the captured CareLink token data (JSON, starting with "{")';
RS_ENTER_USER = 'Enter a username';
RS_ENTER_NAME = 'Letters, space and numbers only';
RS_ENTER_ANY = 'Please enter a name';
RS_DUPE_NAME = 'Names must be unique';
RS_CURRENT_ACC = 'This only applies for the current loaded account:  %s';
RS_CURRENT_ACC_NO = 'These settings are available when using a multi-account';
RS_CURRENT_ACC_DEF = 'Settings for "default" only apply while multi-user is active';
RS_REMOVE_ACC =
  'Removed accounts are made inactive, and can be restored by adding the same name again';
RS_REMOVE_CONFIRM = 'Remove the account "%s"?';
RS_REMOVE_ERASE =
  'Also erase the stored settings for "%s"? If you keep them, adding the same name again restores the account.';
RS_AUTO = 'Auto-detect';
RS_UPTODATE = 'You are up to date';
RS_NEWVER = 'Version %s is available, would you like to go to the downloads page? You can also ignore this warning for 2 weeks.';
RS_NEWVER_PR = 'This temporary Trndi build is now outdated, a newer stable version has been released: %s. Would you like to go to the downloads page?';
RS_NEWVER_PRE =
  'A new pre-release for %s is available, would you like to go to the downloads page?';
RS_NEWVER_CAPTION = 'New version available';
RS_UPTODATE_DEV = 'You are using a development version, there''s no stable release newer than this! The most recent stable release is %s';
RS_UPTODATE_PR = 'You are using a newer temporary Trndi build, the latest stable release is: %s';
RS_SELECT_FONT = 'Select a font';
RS_SELECT_FONT_DESC = 'Choose a font to use';
RS_SELECT_FONT_ARROW = 'Select a font for the arrow';
RS_SELECT_FONT_READING = 'Select a font for the reading';
RS_SELECT_FONT_TIME = 'Select a font for the time';

// Display-tab preview state switcher; order must match TDisplayPreviewData.State
RS_PREVIEW_IN_RANGE = 'In range';
RS_PREVIEW_HIGH = 'High';
RS_PREVIEW_LOW = 'Low';
RS_PREVIEW_STATE_HINT = 'Choose which glucose state the preview shows';
RS_PREVIEW_CLICK_HINT = 'Click the reading, arrow or time to change its font';

RS_UPDATE_SNOOZE = 'You will be alerted again after %s';

RS_MIN_MINUTES = 'When calculating time-in-range, do so over this amount of minutes. If the number is higher than the data available, the max time will be used - this is currently %d minutes.';

RS_NOTIFICATIONS = 'Notifications';
RS_NOTIFY_TITLE = 'A notification system is required';
RS_NOTIFY_TXT =
  'Trndi uses a system called "%s" to send desktop notices, you need to have this system installed in order to receive notices.';
RS_NOTIFY_SYSTEM =
  'Notifications will appear where you normally get notification messages.';

RS_HASTOUCH = 'Shows if Trndi detected a touch screen';
RS_WEBAPI = 'Trndi can expose a <b>WebAPI</b> for use with <i>third-party systems</i>.<br><br>This is an advanced feature, you can safely disregard it if you don''t know what it does!';

RS_Saftey_Hi =
  'Trndi won''t allow a larger limit, for your own safety. This can be overridden manually/via plugin';
RS_Saftey_Low =
  'Trndi won''t allow a lower limit, the backend system only reports values every 5 minutes. 6 = one reading missing.';

RS_DEFAULT_ACCOUNT = 'Default';
RS_CHOOSE_SYSTEM = 'Select your CGM system in the list, then enter your credentials';

RS_WAYLAND =
  'Your desktop session is Wayland. Wayland compositors (including KWin) restrict third-party apps from forcing windows above others.' +
  LineEnding + 'Right-click the title bar, select more options and check the always-on-top option (or similar)';

RS_PredictionWarn = 'Trndi will try to predict future readings. This is experimental and potentially unsafe! Do not make any treatment decisions based on these values! This feature is used on your own risk and responsibility!';

RS_ExtCount = 'Extensions count: %d';

RS_NO_COPYRIGHT = '- Extension has no copyright info -';

RS_EXT_REQUESTS = 'Requests: ';
RS_EXT_GRANTED = 'Granted: ';
RS_EXT_UNASKED_SETTINGS = 'Not in @perms, so it fails: ';
RS_EXT_NOT_APPROVED = ' (not yet approved)';
RS_EXT_CHANGED = ' (changed since approval — Trndi will ask again)';

{ Marks list entries whose manifest is rejected; such extensions are skipped
  at startup, so the list must not present them as ready to run. }
RS_EXT_INVALID_MARK = '⚠ ';
RS_EXT_INVALID = 'Invalid manifest, will not load: ';
{ Appended to entries whose file name folds to the same extension id as an
  earlier file (case-twins like Test.js/test.js); the loader skips them. }
RS_EXT_DUP_MARK = ' (name clashes with %s — will not load)';

{ Trend window options. These live here rather than in rbTrendWindow.Items in
  the .lfm because TStrings items are never extracted for translation. Order is
  significant: umain_settings.inc maps the ItemIndex to a reading count.
  uwizard's RS_WIZARD_TREND_* cover the same setting - reword both together. }
RS_TREND_30 = '30 min (6 dots)';
RS_TREND_50 = '50 min (10 dots)';
RS_TREND_90 = '90 min (18 dots)';
RS_TREND_120 = '120 min (24 dots)';
RS_TREND_180 = '180 min (36 dots)';
RS_TREND_250 = '250 min (50 dots)';

{ Trend dot coloring options, here for the same reason as the trend window
  ones above. Order is significant: the ItemIndex is stored as
  ux.dot_color_mode and read back as umain's TDotColorMode. }
RS_DOTS_CAPTION = 'Trend dot coloring';
RS_DOTS_CLASSIC = 'Classic';
RS_DOTS_AUTO = 'Adapt to background';
RS_DOTS_LIGHTER = 'Lighter';
RS_DOTS_DARKER = 'Darker';
RS_DOTS_MONO = 'Black or white only';
RS_DOTS_OUTLINE = 'True colors, outlined';

{ Color preset picker on the Colors tab, here for the same reason as the
  options above. Item 0 is a prompt, not a preset — the pickers may hold a
  hand-tuned palette that matches no preset, so nothing is preselected. Order
  must match cbColorPresetChange. }
RS_THEME_PROMPT = 'Load color preset…';
RS_THEME_CLASSIC = 'Classic';
RS_THEME_MODERN = 'Modern';
RS_THEME_ACCESSIBLE = 'Color-blind friendly';

RS_EXT_RESET_BTN = 'Reset permissions';
RS_EXT_CHOOSE = 'Choose an extension for more info';
RS_EXT_VERSION = 'Version %s';
RS_EXT_LICENSE = 'License: %s';

RS_EXT_RESET_TITLE = 'Extension permissions';
RS_EXT_RESET_DONE =
  'The stored decision was cleared. Trndi will ask again the next time the extension is loaded.';

RS_TEST_UNSUPPORTED = 'Sorry! Trndi does not (yet) support connection testing for this service!';
RS_TEST_SUCCESS = 'Successfully connected!';
RS_TEST_FAIL = 'Could not connect!';

RS_WEBLOGIN_BUTTON = 'Get CareLink token…';
RS_WEBLOGIN_TITLE = 'CareLink login helper';
RS_WEBLOGIN_HELP =
  'CareLink needs a one-time browser login (with CAPTCHA), so Trndi uses a small ' +
  'login helper to capture your token.'+ sHTMLLineBreak + sHTMLLineBreak +
  'It needs Node.js installed. In a terminal, run:' + sHTMLLineBreak + sHTMLLineBreak +
  '> cd "%s"'+ sHTMLLineBreak +
  '> npm install'+ sHTMLLineBreak +
  '> %s'+ sHTMLLineBreak+ sHTMLLineBreak +
  'A browser opens — sign in with your Care Partner account and solve the CAPTCHA. ' +
  'The helper then prints a block of JSON: copy it into the token field below and click Test.'+ sHTMLLineBreak+ sHTMLLineBreak +
  'Open the helper folder now?';

RS_WEBLOGIN_RUN_TITLE = 'CareLink login';
RS_WEBLOGIN_RUN_PROMPT =
  'Trndi will open a browser window for you to sign in to CareLink (with CAPTCHA), ' +
  'then capture the token/login information automatically.' + sHTMLLineBreak + sHTMLLineBreak +
  'The first run also downloads the login helper''s dependencies, which can take a ' +
  'minute. Keep this window open and complete the sign-in in the browser.' + sHTMLLineBreak + sHTMLLineBreak +
  'Start now?';
RS_WEBLOGIN_BTN_BUSY = 'Signing in…';
RS_WEBLOGIN_INSTALLING = 'Installing login helper dependencies (first run only)…';
RS_WEBLOGIN_WAITING = 'Waiting for the browser sign-in to complete…';
RS_WEBLOGIN_OK = 'Login captured. Click Test to verify, then Save.';
RS_WEBLOGIN_NONODE =
  'Node.js was not found on this system, so Trndi cannot run the login helper for you. ' +
  'Install Node.js (22.12+) — or run the helper manually.';
RS_WEBLOGIN_NOSCRIPT =
  'The bundled CareLink login helper was not found next to Trndi. ' +
  'You can still run it manually.';
RS_WEBLOGIN_NPM_FAIL = 'Could not install the login helper''s dependencies (npm install failed).';
RS_WEBLOGIN_NO_OUTPUT = 'The login helper did not return any token data. The sign-in may have been cancelled or timed out.';
RS_WEBLOGIN_BAD_OUTPUT = 'The login helper did not return valid token data.';
RS_WEBLOGIN_FAIL_TITLE = 'Automatic login unavailable';

RS_POS_TITLE = 'Restricted Feature';
RS_POS = 'This feature depends on your Window Manager (WM). %s may not support this feature.';
RS_POS_UNKNOWN = 'This feature depends on your Window Manager. It may not support this feature.';

RS_SHORTMODE_FULL = 'By default, Trndi only shows up/down/straight. You can enable the full range of arrows here - however you must realize that this is very experimental and potentially less accurate!';

RS_NO_EXTENSIONS = 'This version of Trndi does not support extensions';
RS_NO_EXTENSIONS_COPYRIGHT = 'Please download a version of Trndi that supports extensions';
RS_NO_EXTENSIONS_SYSTEM = 'Due to hardware limitations, %s on %s cannot support extensions';

RS_EXT_RELOAD_TITLE = 'Reload Extensions';
RS_EXT_RELOAD_DONE = 'Extensions were reloaded.';

RS_Announce_Not_Available = 'The text-to-speech (TTS) software "%s" is not available.';

var
fConf: TfConf;

procedure ListLanguageFiles(list: TStrings; const Path: string);
function GetLanguageName(const ACode: string): string;
function ExtractLangCode(const AText: string): string;
{** The settings form's localized texts for the assisted CareLink login. }
function ConfWebLoginTexts: TWebLoginTexts;
{** Re-login from the main window: run the backend's login helper without a
    confirmation (the caller already asked), with the settings form's texts.
    On failure the error and the manual instructions are shown. Lives here so
    the main window needs neither trndi.weblogin nor the texts.
    @returns(@true with the captured credential in ACred) }
function CaptureWebLogin(ACls: TrndiAPIClass; out ACred: string): boolean;

implementation

{$R *.lfm}

// Defined with the help strip below; cbSysChange uses it first.
function HtmlToPlain(const AHtml: string): string; forward;

{$I ../../inc/languages.inc }

procedure ShowMessage(const str: string);
begin
  SlickeMessage(sSuccTitle, str, uxmtInformation);
end;

procedure ShowHTMLMessage(const html: string);
begin
  SlickeHTMLMsg(sdsAuto,'',html);
end;

function ExtractLangCode(const AText: string): string;
var
  L, R: integer;
begin
  L := LastDelimiter('(', AText);
  R := LastDelimiter(')', AText);
  if (L > 0) and (R > L) then
    Result := Copy(AText, L + 1, R - L - 1)
  else
    Result := '';
end;


procedure ListLanguageFiles(list: TStrings; const Path: string);
var
  sr: TSearchRec;
begin
  list.Clear;
  // Search for all .po files in the specified directory
  if FindFirst(IncludeTrailingPathDelimiter(Path) + '*.po',
    faAnyFile, sr) = 0 then
  begin
    repeat
      // Skip subdirectories
      if (sr.Attr and faDirectory) = 0 then
        // Extract language code without ".po"
        list.Add(ChangeFileExt(sr.Name, ''));
    until FindNext(sr) <> 0;
    FindClose(sr);
  end;
end;

procedure TfConf.lAckClick(Sender: TObject);
const
  txt = 'Trndi makes use of the following 3rd party libraries:' + sHTMLLineBreak +
    'macOS native code libraries by <i>Phil Hess</i>.'#10 + sHTMLLineBreak +
    'Windows DirectX headers by <i>CMC Development Team</i>.'#10 + sHTMLLineBreak + sHTMLLineBreak +
    'Extensions use the JavaScript engine <i>QuickJS</i> by <i>Fabrice Bellard</i> and <i>Charlie Gordon</i>.'#10 + sHTMLLineBreak +
    'The engine is built from the <i>quickjs-ng</i> fork, maintained by <i>Ben Noordhuis</i>, <i>Saúl Ibarra Corretgé</i> and contributors.' + sHTMLLineBreak + sHTMLLineBreak +

    'Haiku specific: OpenSSL' + sHTMLLineBreak +
    'Linux/BSD specific: Qt6 and libCurl (usually with OpenSSL)' + sHTMLLineBreak + sHTMLLineBreak +

    'While Trndi has been built ground-up, its "Dexcom New" driver has been inspired by the Python library <i>pydexcom</i>, the Tandem driver by <i>tconnectsync</i>, LibreLinkUp by <i>pylibrelinkup</i> and CareLink by <i>carelink-python-client</i>. Trndi integrates the API of the <i>NightScout</i> project for Nightscout-related drivers.' + sHTMLLineBreak + sHTMLLineBreak +
    'Built in <b>Object Pascal</b>, using the <b>Lazarus</b> component library (LCL) and <b>FreePascal</b>.' + sHTMLLineBreak + sHTMLLineBreak +
    'Follow Trndi on Discord and Github! Contributions of code and translations are very welcome!';
begin
  SlickeHTMLMsg(sdsAuto, 'Trndi', txt,[mbOK],uxmtInformation,25);
end;

{ Only http(s) links are offered as clickable; a manifest must not be able to
  hand OpenURL an arbitrary scheme. }
function IsWebUrl(const s: string): boolean;
var
  lc: string;
begin
  lc := LowerCase(s);
  Result := (Pos('http://', lc) = 1) or (Pos('https://', lc) = 1);
end;

{------------------------------------------------------------------------------
  Captions the translation files can never pick up from the .lfm:

    - rbTrendWindow's options are TStrings items, and Items are not extracted
      from an .lfm at all - no .po entry is ever generated for them.
    - Plain captions (bExtResetPerms) are extracted, but only out of
      units/forms/uconf.lrj, which the Lazarus form designer writes when a form
      is saved. lazbuild does not generate it - not even when the file is
      missing - so a caption added by hand-editing the .lfm stays untranslated
      until someone opens the form in the IDE.

  Assigning from resourcestrings sidesteps both: .rsj is regenerated on every
  lazbuild, so `make` alone keeps lang/*.po complete.
------------------------------------------------------------------------------}
procedure TfConf.ApplyCaptionsFromResources;
var
  keep: integer;
begin
  // Page names live here rather than in the .lfm so `make` alone keeps the
  // translation files complete (see the note above). The sidebar tree shows
  // whatever these captions say — BuildNavTree reads them back.
  tsCommon.Caption := RS_PAGE_ESSENTIALS;
  tsGeneral.Caption := RS_PAGE_DATASOURCE;
  tsProxy.Caption := RS_PAGE_PROXY;
  tsTir.Caption := RS_PAGE_RANGES;
  tsCustom.Caption := RS_PAGE_ALERTS;
  tsPredictions.Caption := RS_PAGE_PREDICTIONS;
  tsDisplay.Caption := RS_PAGE_DISPLAY;
  tsTrendGraph.Caption := RS_PAGE_TRENDGRAPH;
  tsColors.Caption := RS_PAGE_COLORS;
  tsAdvanced.Caption := RS_PAGE_FINETUNE;
  tsIntegration.Caption := RS_PAGE_INTEGRATIONS;
  tsChroma.Caption := RS_PAGE_CHROMA;
  tsExt.Caption := RS_PAGE_EXTENSIONS;
  tsAccess.Caption := RS_PAGE_ACCESS;
  tsMulti.Caption := RS_PAGE_ACCOUNTS;
  tsSystem.Caption := RS_PAGE_SYSTEM;
  tsGraphColors.Caption := RS_PAGE_GRAPH_COLORS;
  tsAbout.Caption := RS_PAGE_ABOUT;
  edSearch.TextHint := RS_NAV_SEARCH;
  lHelpMore.Caption := RS_HELP_MORE;
  lHelpText.Caption := RS_HELP_IDLE;
  bOK.Caption := smbUXOK;
  bCancel.Caption := smbUXCancel;
  gbGraphDots.Caption := RS_GB_TREND_DOTS;
  gbGraphOverlays.Caption := RS_GB_GRAPH_OVERLAYS;
  cbDotLine.Caption := RS_DOT_LINE;

  keep := cbDotLineWidth.ItemIndex;
  cbDotLineWidth.Items.BeginUpdate;
  try
    cbDotLineWidth.Items.Clear;
    // Index + 1 is the stored ux.dot_line_width value (1..3).
    cbDotLineWidth.Items.Add(RS_DOT_LINE_THIN);
    cbDotLineWidth.Items.Add(RS_DOT_LINE_NORMAL);
    cbDotLineWidth.Items.Add(RS_DOT_LINE_THICK);
  finally
    cbDotLineWidth.Items.EndUpdate;
  end;
  if (keep >= 0) and (keep < cbDotLineWidth.Items.Count) then
    cbDotLineWidth.ItemIndex := keep
  else
    cbDotLineWidth.ItemIndex := 1;

  keep := cbDotLineDots.ItemIndex;
  cbDotLineDots.Items.BeginUpdate;
  try
    cbDotLineDots.Items.Clear;
    // Index is the stored ux.dot_line_dots value (0..2).
    cbDotLineDots.Items.Add(RS_DOT_LINE_DOTS_NORMAL);
    cbDotLineDots.Items.Add(RS_DOT_LINE_DOTS_SMALL);
    cbDotLineDots.Items.Add(RS_DOT_LINE_DOTS_HIDDEN);
  finally
    cbDotLineDots.Items.EndUpdate;
  end;
  if (keep >= 0) and (keep < cbDotLineDots.Items.Count) then
    cbDotLineDots.ItemIndex := keep
  else
    cbDotLineDots.ItemIndex := 0;

  bExtResetPerms.Caption := RS_EXT_RESET_BTN;
  cbHints.Caption := RS_HINTS_ENABLE;
  bResetHints.Caption := RS_HINTS_RESET_BTN;

  keep := rbTrendWindow.ItemIndex;
  rbTrendWindow.Items.BeginUpdate;
  try
    rbTrendWindow.Items.Clear;
    // Order must match the ItemIndex -> reading count mapping in
    // umain_settings.inc (6, 10, 18, 24, 36, 50).
    rbTrendWindow.Items.Add(RS_TREND_30);
    rbTrendWindow.Items.Add(RS_TREND_50);
    rbTrendWindow.Items.Add(RS_TREND_90);
    rbTrendWindow.Items.Add(RS_TREND_120);
    rbTrendWindow.Items.Add(RS_TREND_180);
    rbTrendWindow.Items.Add(RS_TREND_250);
  finally
    rbTrendWindow.Items.EndUpdate;
  end;
  // Re-listing drops the selection; keep the .lfm default until the settings
  // load overwrites it.
  if (keep >= 0) and (keep < rbTrendWindow.Items.Count) then
    rbTrendWindow.ItemIndex := keep;

  rgDots.Caption := RS_DOTS_CAPTION;
  keep := rgDots.ItemIndex;
  rgDots.Items.BeginUpdate;
  try
    rgDots.Items.Clear;
    // Order must match TDotColorMode (trndi.types): classic, auto, lighter,
    // darker, mono, outline. New modes go on the end — the index is stored.
    rgDots.Items.Add(RS_DOTS_CLASSIC);
    rgDots.Items.Add(RS_DOTS_AUTO);
    rgDots.Items.Add(RS_DOTS_LIGHTER);
    rgDots.Items.Add(RS_DOTS_DARKER);
    rgDots.Items.Add(RS_DOTS_MONO);
    rgDots.Items.Add(RS_DOTS_OUTLINE);
  finally
    rgDots.Items.EndUpdate;
  end;
  if (keep >= 0) and (keep < rgDots.Items.Count) then
    rgDots.ItemIndex := keep;

  cbColorPreset.Items.BeginUpdate;
  try
    cbColorPreset.Items.Clear;
    // Order must match cbColorPresetChange; index 0 is the prompt.
    cbColorPreset.Items.Add(RS_THEME_PROMPT);
    cbColorPreset.Items.Add(RS_THEME_CLASSIC);
    cbColorPreset.Items.Add(RS_THEME_MODERN);
    cbColorPreset.Items.Add(RS_THEME_ACCESSIBLE);
  finally
    cbColorPreset.Items.EndUpdate;
  end;
  cbColorPreset.ItemIndex := 0;

  keep := cbPreviewState.ItemIndex;
  cbPreviewState.Items.BeginUpdate;
  try
    cbPreviewState.Items.Clear;
    // Order must match TDisplayPreviewData.State: in range, high, low.
    cbPreviewState.Items.Add(RS_PREVIEW_IN_RANGE);
    cbPreviewState.Items.Add(RS_PREVIEW_HIGH);
    cbPreviewState.Items.Add(RS_PREVIEW_LOW);
  finally
    cbPreviewState.Items.EndUpdate;
  end;
  if (keep >= 0) and (keep < cbPreviewState.Items.Count) then
    cbPreviewState.ItemIndex := keep
  else
    cbPreviewState.ItemIndex := 0;
  cbPreviewState.Hint := RS_PREVIEW_STATE_HINT;
  pbDisplayPreview.Hint := RS_PREVIEW_CLICK_HINT;
end;

{------------------------------------------------------------------------------
  Sidebar navigation
  ------------------
  The page control's tab bar is hidden (ShowTabs = false); the tree in the
  sidebar is the only navigation. Category rows carry no Data and just forward
  the selection to their first child; page rows carry the TTabSheet in Data.
  Page activation still goes through TPageControl.ActivePage, so the lazy
  OnShow loaders (TTS voices, Chroma, extensions, proxy, system probing) fire
  exactly as they did with visible tabs.
------------------------------------------------------------------------------}
procedure TfConf.BuildNavTree;

function AddPage(AParent: TTreeNode; APage: TTabSheet): TTreeNode;
  begin
    Result := tvNav.Items.AddChildObject(AParent, APage.Caption, APage);
  end;
var
  grp: TTreeNode;
begin
  tvNav.Items.BeginUpdate;
  try
    tvNav.Items.Clear;
    AddPage(nil, tsCommon);
    grp := tvNav.Items.Add(nil, RS_NAV_CONNECTION);
    AddPage(grp, tsGeneral);
    AddPage(grp, tsProxy);
    grp := tvNav.Items.Add(nil, RS_NAV_GLUCOSE);
    AddPage(grp, tsTir);
    AddPage(grp, tsCustom);
    AddPage(grp, tsPredictions);
    grp := tvNav.Items.Add(nil, RS_NAV_APPEARANCE);
    AddPage(grp, tsDisplay);
    AddPage(grp, tsTrendGraph);
    AddPage(grp, tsColors);
    AddPage(grp, tsAdvanced);
    grp := tvNav.Items.Add(nil, RS_NAV_FEATURES);
    AddPage(grp, tsIntegration);
    AddPage(grp, tsChroma);
    {$ifdef TrndiExt}
    // Without extension support the page is hidden (see umain's
    // SetupExtensions); a dead nav entry would just puzzle people.
    AddPage(grp, tsExt);
    {$endif}
    grp := tvNav.Items.Add(nil, RS_NAV_APP);
    AddPage(grp, tsAccess);
    AddPage(grp, tsMulti);
    AddPage(grp, tsSystem);
    AddPage(nil, tsAbout);
  finally
    tvNav.Items.EndUpdate;
  end;
  tvNav.FullExpand;
end;

function TfConf.PageDescription(APage: TTabSheet): string;
begin
  if APage = tsCommon then
    Result := RS_ESSENTIALS_INTRO
  else
  if APage = tsGeneral then
    Result := RS_PD_DATASOURCE
  else
  if APage = tsProxy then
    Result := RS_PD_PROXY
  else
  if APage = tsTir then
    Result := RS_PD_RANGES
  else
  if APage = tsCustom then
    Result := RS_PD_ALERTS
  else
  if APage = tsPredictions then
    Result := RS_PD_PREDICTIONS
  else
  if APage = tsDisplay then
    Result := RS_PD_DISPLAY
  else
  if APage = tsTrendGraph then
    Result := RS_PD_TRENDGRAPH
  else
  if APage = tsColors then
    Result := RS_PD_COLORS
  else
  if APage = tsAdvanced then
    Result := RS_PD_FINETUNE
  else
  if APage = tsIntegration then
    Result := RS_PD_INTEGRATIONS
  else
  if APage = tsChroma then
    Result := RS_PD_CHROMA
  else
  if APage = tsExt then
    Result := RS_PD_EXTENSIONS
  else
  if APage = tsAccess then
    Result := RS_PD_ACCESS
  else
  if APage = tsMulti then
    Result := RS_PD_ACCOUNTS
  else
  if APage = tsSystem then
    Result := RS_PD_SYSTEM
  else
  if APage = tsAbout then
    Result := RS_PD_ABOUT
  else
    Result := '';
end;

procedure TfConf.ActivateNavPage(APage: TTabSheet);
var
  node: TTreeNode;
  title: string;
begin
  pcMain.ActivePage := APage;
  // The title comes from the nav row, not the tab sheet: once the sheet has
  // a handle Cocoa hands its caption back with the "&" stripped ("Music &
  // links" -> "Music  links"). The page caption is only the fallback for a
  // page that is not in the tree.
  title := APage.Caption;
  for node in tvNav.Items do
    if node.Data = Pointer(APage) then
    begin
      title := node.Text;
      Break;
    end;
  lPageTitle.Caption := title;
  lPageDesc.Caption := PageDescription(APage);
  HighlightSearchMatch;
  ShowHelpFor(nil); // Help from the previous page must not linger
end;

procedure TfConf.tvNavChange(Sender: TObject; Node: TTreeNode);
begin
  if Node = nil then
    Exit;
  if Node.Data = nil then
  begin
    // Category row: show its first page instead. Assigning Selected from
    // inside OnChange does not re-fire the event in LCL, so the page is
    // activated explicitly rather than through the handler.
    Node := Node.GetFirstChild;
    if Node = nil then
      Exit;
    tvNav.Selected := Node;
  end;
  ActivateNavPage(TTabSheet(Node.Data));
end;

procedure TfConf.SelectPage(APage: TTabSheet);
var
  node: TTreeNode;
begin
  for node in tvNav.Items do
    if node.Data = Pointer(APage) then
    begin
      tvNav.Selected := node; // tvNavChange flips the page and the header
      Exit;
    end;
  // Not in the tree (extensions build without the page): fall back to
  // activating it directly so a caller can never end up on a stale page.
  ActivateNavPage(APage);
end;

{------------------------------------------------------------------------------
  Settings search: type a word, and only pages mentioning it stay in the
  sidebar; the first control on the shown page that mentions it is framed
  for a moment, and Enter in the search box moves focus to it. Matching runs
  over the translated captions and help texts the user actually sees
  (labels, check boxes, group boxes, radio/check group items, and the
  explanations the help strip shows), so it works in every language without
  a keyword table to maintain.
------------------------------------------------------------------------------}
function TfConf.FirstMatchingControl(AParent: TWinControl;
  const Query: string): TControl;
var
  i: integer;
  c: TControl;
begin
  Result := nil;
  for i := 0 to AParent.ControlCount - 1 do
  begin
    c := AParent.Controls[i];
    // Hidden rows (a backend-specific field, a platform-only switch) are
    // not settings the user can see, so they are not matches either. Tab
    // sheets keep Visible even while another tab is shown, so a nested
    // page control is still searched through.
    if not c.Visible then
      Continue;
    if (not (c is TCustomEdit)) and
      (UTF8Pos(Query, UTF8LowerCase(c.Caption)) > 0) then
      Exit(c);
    // The explanation counts too (see AssignHelpTexts), so "frame" finds
    // "Hide window borders" even though its caption never says frame.
    if UTF8Pos(Query, UTF8LowerCase(c.Hint)) > 0 then
      Exit(c);
    if (c is TCustomRadioGroup) and
      (UTF8Pos(Query, UTF8LowerCase(TCustomRadioGroup(c).Items.Text)) > 0) then
      Exit(c);
    if (c is TCheckGroup) and
      (UTF8Pos(Query, UTF8LowerCase(TCheckGroup(c).Items.Text)) > 0) then
      Exit(c);
    if c is TWinControl then
    begin
      Result := FirstMatchingControl(TWinControl(c), Query);
      if Result <> nil then
        Exit;
    end;
  end;
end;

function TfConf.PageMatchesSearch(APage: TTabSheet; const Query: string): boolean;
begin
  Result := (UTF8Pos(Query, UTF8LowerCase(APage.Caption)) > 0) or
    (UTF8Pos(Query, UTF8LowerCase(PageDescription(APage))) > 0) or
    (FirstMatchingControl(APage, Query) <> nil);
end;

procedure TfConf.HighlightSearchMatch;
var
  q: string;
begin
  HideHighlight;
  FSearchHit := nil;
  q := UTF8LowerCase(Trim(edSearch.Text));
  if (q = '') or (pcMain.ActivePage = nil) then
    Exit;
  FSearchHit := FirstMatchingControl(pcMain.ActivePage, q);
  if FSearchHit = nil then
    Exit; // The page matched by its title or description alone
  RevealControl(FSearchHit);
  ShowHighlight(FSearchHit);
end;

procedure TfConf.RevealControl(AControl: TControl);
var
  c: TControl;
  p: TWinControl;
begin
  c := AControl;
  p := c.Parent;
  while p <> nil do
  begin
    // A sub-tab (the Colors page has its own tab strip): flip to it. pcMain
    // itself is driven by the sidebar, so it is left to ActivateNavPage.
    if (p is TTabSheet) and (p.Parent is TPageControl) and (p.Parent <> pcMain) then
      TPageControl(p.Parent).ActivePage := TTabSheet(p);
    if p is TScrollBox then
      TScrollBox(p).ScrollInView(c);
    c := p;
    p := p.Parent;
  end;
end;

procedure TfConf.ShowHighlight(AControl: TControl);
const
  PAD = 3;   // Breathing room between the bars and the control
  BAR = 2;   // Bar thickness
var
  r: TRect;
  i: integer;
begin
  if AControl.Parent = nil then
    Exit;
  r := AControl.BoundsRect;
  InflateRect(r, PAD, PAD);
  // Top, bottom, left, right - four bars rather than one frame shape, so
  // the control underneath still takes clicks while they are showing.
  FHighlight[0].SetBounds(r.Left, r.Top, r.Width, BAR);
  FHighlight[1].SetBounds(r.Left, r.Bottom - BAR, r.Width, BAR);
  FHighlight[2].SetBounds(r.Left, r.Top, BAR, r.Height);
  FHighlight[3].SetBounds(r.Right - BAR, r.Top, BAR, r.Height);
  for i := Low(FHighlight) to High(FHighlight) do
  begin
    FHighlight[i].Parent := AControl.Parent;
    FHighlight[i].Visible := true;
    FHighlight[i].BringToFront;
  end;
  FHighlightTimer.Enabled := false;
  FHighlightTimer.Enabled := true;
end;

procedure TfConf.HideHighlight;
var
  i: integer;
begin
  if FHighlightTimer = nil then
    Exit; // Nothing built yet (FormCreate has not run)
  FHighlightTimer.Enabled := false;
  for i := Low(FHighlight) to High(FHighlight) do
    FHighlight[i].Visible := false;
end;

procedure TfConf.HighlightTimerTick(Sender: TObject);
begin
  HideHighlight;
end;

procedure TfConf.FocusSearchHit;
var
  target: TWinControl;
  i: integer;
begin
  if FSearchHit = nil then
    Exit;
  target := nil;
  if (FSearchHit is TLabel) and (TLabel(FSearchHit).FocusControl <> nil) then
    target := TLabel(FSearchHit).FocusControl
  else
  if FSearchHit is TWinControl then
    target := TWinControl(FSearchHit);
  // A group box or panel matched by its caption: land on its first field.
  if (target <> nil) and not target.CanFocus then
    target := nil;
  if (target = nil) and (FSearchHit is TWinControl) then
    for i := 0 to TWinControl(FSearchHit).ControlCount - 1 do
      if (TWinControl(FSearchHit).Controls[i] is TWinControl) and
        TWinControl(TWinControl(FSearchHit).Controls[i]).CanFocus then
      begin
        target := TWinControl(TWinControl(FSearchHit).Controls[i]);
        Break;
      end;
  if target <> nil then
    target.SetFocus;
end;

procedure TfConf.edSearchKeyDown(Sender: TObject; var Key: word; Shift: TShiftState);
begin
  case Key of
  VK_RETURN:
  begin
    // Enter jumps to the match instead of firing the default (OK) button
    FocusSearchHit;
    Key := 0;
  end;
  VK_ESCAPE:
    // First Escape clears the search; with the box already empty it falls
    // through to the Cancel button like anywhere else in the dialog
    if edSearch.Text <> '' then
    begin
      edSearch.Clear;
      Key := 0;
    end;
  end;
end;

procedure TfConf.edSearchChange(Sender: TObject);
var
  node, child, hit: TTreeNode;
  q: string;
  anyChild: boolean;
begin
  q := UTF8LowerCase(Trim(edSearch.Text));
  hit := nil;
  tvNav.Items.BeginUpdate;
  try
    // Page rows first...
    for node in tvNav.Items do
      if node.Data <> nil then
      begin
        node.Visible := (q = '') or
          PageMatchesSearch(TTabSheet(node.Data), q);
        if node.Visible and (hit = nil) then
          hit := node;
      end;
    // ...then hide category rows whose pages are all filtered out.
    for node in tvNav.Items do
      if node.Data = nil then
      begin
        anyChild := node.GetFirstChild = nil; // childless: leave visible
        child := node.GetFirstChild;
        while child <> nil do
        begin
          if child.Visible then
          begin
            anyChild := true;
            break;
          end;
          child := child.GetNextSibling;
        end;
        node.Visible := anyChild;
      end;
  finally
    tvNav.Items.EndUpdate;
  end;
  // Keep the shown page among the matches, so the filter reads as "these
  // pages mention it" rather than a dead list.
  if (hit <> nil) and ((tvNav.Selected = nil) or not tvNav.Selected.Visible) then
    tvNav.Selected := hit;
  // The page may not have changed (ActivateNavPage then did not run), but
  // the word did - re-aim the frame either way.
  HighlightSearchMatch;
end;

procedure TfConf.ClearExtensionInfo;
begin
  lExtName.Caption := RS_EXT_CHOOSE;
  lExtCopyright.Caption := '';
  lExtPerms.Caption := '';
  lExtVersion.Visible := false;
  lExtDesc.Visible := false;
  lExtHomepage.Visible := false;
  lExtLicense.Visible := false;
  bExtResetPerms.Enabled := false;
end;

procedure TfConf.SetExtInfoLabel(ALabel: TLabel; const Value, Fmt: string);
begin
  ALabel.Visible := Value <> '';
  if not ALabel.Visible then
    Exit;
  if Fmt <> '' then
    ALabel.Caption := Format(Fmt, [Value])
  else
    ALabel.Caption := Value;
end;

procedure TfConf.lExtHomepageClick(Sender: TObject);
begin
  if IsWebUrl(lExtHomepage.Caption) then
    OpenURL(lExtHomepage.Caption);
end;

procedure TfConf.lbExtensionsSelectionChange(Sender: TObject; User: boolean);
{$ifdef TrndiExt}
var
  fileStream: TFileStream;
  ss: TStringStream;
  path, scriptText, permsCsv, extId, storedHash, unasked: string;
  manifest: TExtManifest;
  granted: TExtPermSet;
{$endif}
begin
  {$ifdef TrndiExt}
  if (FExtPaths = nil) or (lbExtensions.ItemIndex < 0) or
     (lbExtensions.ItemIndex >= FExtPaths.Count) then
  begin
    ClearExtensionInfo;
    Exit;
  end;

  ClearExtensionInfo;

  path := FExtPaths[lbExtensions.ItemIndex];
  scriptText := '';
  // Raw read (no TStringList line-ending normalization) so ExtensionGrantHash
  // below produces the same digest as the load-time grant flow in umain_ext.inc.
  try
    fileStream := TFileStream.Create(path, fmOpenRead or fmShareDenyWrite);
    ss := TStringStream.Create;
    try
      ss.CopyFrom(fileStream, fileStream.Size);
      scriptText := ss.DataString;
    finally
      ss.Free;
      fileStream.Free;
    end;
  except
    // unreadable: treat as empty so the no-copyright fallback fires
  end;

  manifest := ParseExtManifest(scriptText);
  extId := ExtIdFromPath(path);
  // Grants are keyed to the file's hash (ext.perm.<id>.hash/.granted), so an
  // edited file shows as pending. A stored hash is also the only thing the
  // reset button has to clear.
  storedHash := tnative.GetSetting('ext.perm.' + extId + '.hash', '');
  // Only the row owning its id may reset: the ext.perm.* keys are shared
  // with a case-twin's, so resetting from a loser row (ItemEnabled false,
  // see LoadExtensionList) would clear the winning file's grant.
  bExtResetPerms.Enabled := (storedHash <> '') and
    lbExtensions.ItemEnabled[lbExtensions.ItemIndex];

  if manifest.DisplayName <> '' then
    lExtName.Caption := manifest.DisplayName
  else
    lExtName.Caption := ExtractFileName(path);

  if manifest.Author <> '' then
    lExtCopyright.Caption := manifest.Author
  else
    lExtCopyright.Caption := RS_NO_COPYRIGHT;

  SetExtInfoLabel(lExtVersion, manifest.Version, RS_EXT_VERSION);
  SetExtInfoLabel(lExtDesc, manifest.Description, '');
  SetExtInfoLabel(lExtLicense, manifest.License, RS_EXT_LICENSE);
  SetExtInfoLabel(lExtHomepage, manifest.Homepage, '');
  // Non-web homepages are still shown, just not as something clickable.
  if IsWebUrl(manifest.Homepage) then
  begin
    lExtHomepage.Cursor := crHandPoint;
    lExtHomepage.Font.Style := [fsUnderline];
  end
  else
  begin
    lExtHomepage.Cursor := crDefault;
    lExtHomepage.Font.Style := [];
  end;

  // A rejected manifest is skipped by the loader in umain_ext.inc, so report
  // that instead of a permission state the extension will never reach. The
  // label wraps, so a multi-problem ErrorMessage keeps its line breaks.
  if not manifest.IsValid then
  begin
    lExtPerms.Caption := RS_EXT_INVALID + manifest.ErrorMessage;
    Exit;
  end;

  // Grant status for the promptable groups.
  permsCsv := PermSetToCSV(manifest.Requested * PermPromptable);
  if permsCsv <> '' then
  begin
    if (storedHash <> '') and (storedHash = ExtensionGrantHash(scriptText,
      ModulesDigest(ExtractFilePath(path)))) then
    begin
      granted := CSVToPermSet(
        tnative.GetSetting('ext.perm.' + extId + '.granted', '')) * PermPromptable;
      if granted <> [] then
        lExtPerms.Caption := RS_EXT_GRANTED + PermSetToCSV(granted)
      else
        lExtPerms.Caption := RS_EXT_REQUESTS + permsCsv + RS_EXT_NOT_APPROVED;
    end
    else if storedHash <> '' then
      lExtPerms.Caption := RS_EXT_REQUESTS + permsCsv + RS_EXT_CHANGED
    else
      lExtPerms.Caption := RS_EXT_REQUESTS + permsCsv + RS_EXT_NOT_APPROVED;
  end;
  unasked := ExtUnaskedUses(scriptText, manifest.Requested);
  if unasked <> '' then
  begin
    if lExtPerms.Caption <> '' then
      lExtPerms.Caption := lExtPerms.Caption + sLineBreak;
    lExtPerms.Caption := lExtPerms.Caption + RS_EXT_UNASKED_SETTINGS +
      StringReplace(unasked, LineEnding, ', ', [rfReplaceAll]);
  end;
  {$endif}
end;

{------------------------------------------------------------------------------
  Drop the remembered permission decision for the selected extension. Clearing
  the stored hash is what makes GrantPermissionsFor treat it as never approved,
  so the user is prompted again on the next load; .granted and .author go with
  it rather than lingering as orphans.
------------------------------------------------------------------------------}
procedure TfConf.bExtResetPermsClick(Sender: TObject);
{$ifdef TrndiExt}
var
  extId: string;
{$endif}
begin
  {$ifdef TrndiExt}
  if (FExtPaths = nil) or (lbExtensions.ItemIndex < 0) or
     (lbExtensions.ItemIndex >= FExtPaths.Count) then
    Exit;

  extId := ExtIdFromPath(FExtPaths[lbExtensions.ItemIndex]);
  tnative.DeleteSetting('ext.perm.' + extId + '.hash');
  tnative.DeleteSetting('ext.perm.' + extId + '.granted');
  tnative.DeleteSetting('ext.perm.' + extId + '.author');

  // Refresh the info box and the button's own enabled state.
  lbExtensionsSelectionChange(nil, false);
  SlickeMessage(RS_EXT_RESET_TITLE, RS_EXT_RESET_DONE, uxmtInformation);
  {$endif}
end;

procedure TfConf.lbExtensionsDblClick(Sender: TObject);
{$ifdef TrndiExt}
var
  path: string;
{$endif}
begin
  {$ifdef TrndiExt}
  if (FExtPaths = nil) or (lbExtensions.ItemIndex < 0) or
     (lbExtensions.ItemIndex >= FExtPaths.Count) then
    Exit;

  path := FExtPaths[lbExtensions.ItemIndex];
  if FileExists(path) then
    OpenDocument(path);
  {$endif}
end;

procedure TfConf.LoadExtensionList(const ExtensionsPath: string);
{$ifdef TrndiExt}
var
  extFiles, scriptBuf, seenIds, seenFiles: TStringList;
  scriptPath, displayName, extId: string;
  manifest: TExtManifest;
  i, addedIdx, dupIdx: integer;
{$endif}
begin
  {$ifdef TrndiExt}
  if FExtPaths = nil then
    FExtPaths := TStringList.Create;
  FExtPaths.Clear;
  lbExtensions.Clear;
  ClearExtensionInfo;

  extFiles := FindAllFiles(ExtensionsPath, '*.js', false);
  try
    // Same deterministic order as LoadExtensions in umain_ext.inc, so the
    // case-twin id check below flags the same file the loader will skip.
    extFiles.CaseSensitive := true;
    extFiles.Sort;
    scriptBuf := TStringList.Create;
    seenIds := TStringList.Create;
    seenFiles := TStringList.Create;
    try
      for i := 0 to extFiles.Count - 1 do
      begin
        scriptPath := extFiles[i];
        // Full reset: an unreadable file must not inherit the previous
        // iteration's manifest fields. It also leaves IsValid False, which is
        // right - the loader skips unreadable files too.
        manifest := Default(TExtManifest);
        try
          scriptBuf.LoadFromFile(scriptPath);
          manifest := ParseExtManifest(scriptBuf.Text);
        except
        end;
        if manifest.DisplayName <> '' then
          displayName := manifest.DisplayName
        else
          displayName := ExtractFileName(scriptPath);
        extId := ExtIdFromPath(scriptPath);
        // Flag what the loader will refuse; the checkbox only reflects the
        // user's own enable flag and would otherwise look ready to run.
        if not manifest.IsValid then
          displayName := RS_EXT_INVALID_MARK + displayName
        else
        begin
          // Ids are case-folded file names, so Test.js and test.js collide.
          // The loader accepts only the first (in this sorted order) — mark
          // the losing twin. Invalid files never claim an id, mirroring the
          // loader, which skips them before its duplicate check.
          dupIdx := seenIds.IndexOf(extId);
          if dupIdx >= 0 then
            displayName := RS_EXT_INVALID_MARK + displayName +
              Format(RS_EXT_DUP_MARK, [seenFiles[dupIdx]])
          else
          begin
            seenIds.Add(extId);
            seenFiles.Add(ExtractFileName(scriptPath));
          end;
        end;
        addedIdx := lbExtensions.Items.Add(displayName);
        FExtPaths.Add(scriptPath);
        // Default true so the box is checked for extensions that have never
        // been toggled — matches the load-skip default in inc/umain_ext.inc.
        lbExtensions.Checked[addedIdx] :=
          tnative.GetBoolSetting('ext.enabled.' + extId, true);
      end;

      // A row's checkbox is actionable only when the row owns its
      // ext.enabled key — i.e. it is the file whose claim of the id the
      // loader accepts. Any other row folding to a claimed id (a valid
      // loser twin, or an invalid file whose case-twin is valid, in either
      // sort order) would silently toggle the winner's flag.
      // lbExtensionsClickCheck guards on ItemEnabled too, in case a
      // widgetset toggles a disabled item anyway.
      for i := 0 to FExtPaths.Count - 1 do
      begin
        dupIdx := seenIds.IndexOf(ExtIdFromPath(FExtPaths[i]));
        if (dupIdx >= 0) and
          (seenFiles[dupIdx] <> ExtractFileName(FExtPaths[i])) then
          lbExtensions.ItemEnabled[i] := false;
      end;
    finally
      seenFiles.Free;
      seenIds.Free;
      scriptBuf.Free;
    end;
  finally
    extFiles.Free;
  end;
  lExtCount.Caption := Format(RS_ExtCount, [lbExtensions.Count]);
  {$endif}
end;

{------------------------------------------------------------------------------
  Stash the extensions folder so the directory scan + manifest parse of every
  extension file runs when the Extensions tab is first shown, not while the
  dialog is opening. The reload button still calls LoadExtensionList directly.
------------------------------------------------------------------------------}
procedure TfConf.DeferExtensionList(const ExtensionsPath: string);
begin
  FExtDeferredPath := ExtensionsPath;
end;

procedure TfConf.tsExtShow(Sender: TObject);
begin
  if FExtDeferredPath = '' then
    Exit;
  LoadExtensionList(FExtDeferredPath);
  FExtDeferredPath := '';
end;

{------------------------------------------------------------------------------
  Multi User tab staging helpers

  The tab never writes to storage while the dialog is open: color/nick edits
  are staged in FUserNicks/FUserColors and "erase settings" removals in
  FUserErased, and CommitUserAccounts persists it all only when the user
  answers Yes to saving. This keeps the tab consistent with the rest of the
  dialog (before, the account panel's Save wrote immediately while add/remove
  was deferred — cancelling could leave settings for accounts that were never
  created).
 ------------------------------------------------------------------------------}
function TfConf.UserKeyOf(const item: string): string;
begin
  if (item <> '') and (item[1] = '-') then
    Result := USER_KEY_DEFAULT
  else
    Result := item;
end;

procedure TfConf.SetConfigUserFromKey(const key: string);
begin
  if key = USER_KEY_DEFAULT then
    tnative.configUser := ''
  else
    tnative.configUser := key;
end;

procedure TfConf.StageShownUserEdits;
procedure Stage(sl: TStringList; const val: string);
  var
    i: integer;
  begin
    // Values[] can't be used: assigning '' there deletes the pair, and an
    // emptied nickname must stay staged
    i := sl.IndexOfName(FShownUserKey);
    if i >= 0 then
      sl[i] := FShownUserKey + '=' + val
    else
      sl.Add(FShownUserKey + '=' + val);
  end;
begin
  if (FShownUserKey = '') or not gbMulti.Enabled or not FUserDirty then
    Exit;
  Stage(FUserColors, IntToStr(cbUser.ButtonColor));
  Stage(FUserNicks, edNick.Text);
  FUserDirty := false;
end;

procedure TfConf.lbUsersSelectionChange(Sender: TObject; User: boolean);
var
  u, key: string;
  i: integer;
begin
  StageShownUserEdits; // Browsing the list must not lose pending edits

  if lbUsers.ItemIndex < 0 then
  begin
    FShownUserKey := '';
    gbMulti.Enabled := false;
    FUserDirty := false;
    Exit;
  end;

  u := lbUsers.Items[lbusers.ItemIndex];
  key := UserKeyOf(u);
  bRemove.Enabled := key <> USER_KEY_DEFAULT;

  // Show staged edits when there are any, the stored values otherwise
  SetConfigUserFromKey(key);
  i := FUserColors.IndexOfName(key);
  if i >= 0 then
    cbUser.ButtonColor := TColor(StrToIntDef(FUserColors.ValueFromIndex[i], clBlack))
  else
    cbUser.ButtonColor := tNative.GetColorSetting('user.color', clBlack);
  i := FUserNicks.IndexOfName(key);
  if i >= 0 then
    edNick.Text := FUserNicks.ValueFromIndex[i]
  else
    edNick.Text := tNative.GetSetting('user.nick', '');
  // Reset the prefix so unrelated tnative reads elsewhere in the dialog
  // (extension permissions etc.) don't resolve against the browsed account
  tNative.configUser := '';
  lUserName.Caption := u;

  FShownUserKey := key;
  gbMulti.Enabled := true;
  FUserDirty := false; // Filling the fields fired their OnChange
end;

procedure TfConf.lConfigPredictClick(Sender: TObject);
begin
  SelectPage(tsPredictions);
end;

procedure TfConf.getAPILabels(out user, pass: string);
var
  sys: TrndiAPIClass;
begin
  sys := BackendClassOf(cbSys.Text);
  if sys = nil then
    sys := TrndiAPI;

  user := sys.ParamLabel(APLUser);
  pass := sys.ParamLabel(APLPass);

  {$ifdef DEBUG}
  // Debug backends that don't provide their own labels get a generic hint
  if (cbSys.Text in API_DEBUG) and (user = TrndiAPI.ParamLabel(APLUser)) then
  begin
    user := RS_DEBUG_BACKEND_LABEL;
    pass := RS_DEBUG_BACKEND_LABEL;
  end;
  {$endif}
end;

procedure TfConf.cbSysChange({%H-}Sender: TObject);
var user, pass: string;
procedure WarnUnstableAPI;
  const
    warn: string = '(!) ';
    info: string =  '';
  begin
    pnSysWarn.Color := $0000FBF4;

    // Nothing is selected while FUnknownBackend holds an unresolvable stored
    // value; say so instead of falling through to an empty (and therefore
    // silent) picker.
    if (cbSys.ItemIndex < 0) and (FUnknownBackend <> '') then
    begin
      pnSysWarn.Show;
      pnSysWarn.Color := $00C8C8FF;
      {$ifdef DEBUG}
      // "Only exists in test builds" describes a release build, not this one:
      // the debug backends are in the picker directly below. An unresolvable
      // API_D_* value here means that entry was renamed or removed, so report
      // it as a plain missing backend rather than contradicting the list the
      // user is looking at.
      lSysWarnInfo.Caption := warn + Format(RS_BACKEND_GONE, [FUnknownBackend]);
      {$else}
      if IsDebugBackend(FUnknownBackend) then
        lSysWarnInfo.Caption := warn + Format(RS_BACKEND_DEBUG_GONE, [FUnknownBackend])
      else
        lSysWarnInfo.Caption := warn + Format(RS_BACKEND_GONE, [FUnknownBackend]);
      {$endif}
      Exit;
    end;

    case cbSys.Text of
    API_DEX_USA,
    API_DEX_EU,
    API_DEX_NEW_EU,
    API_DEX_NEW_USA,
    API_DEX_NEW_JP:
    begin
      gbOverride.Color := uxclLightBlue;
      lLoUnder.Font.Color := clBlack;
      lHiOver.Font.Color := clBlack;
      cbCust.Font.Color := clBlack;

      pnSysWarn.Show;
      // Both Dexcom drivers need the threshold note, but only the original one
      // gets the pointer to Dexcom New. The recommendation has to sit on the
      // entry the user already has selected -- putting it on the Dexcom New
      // entries would only reach people who are looking at them anyway.
      if (cbSys.Text = API_DEX_USA) or (cbSys.Text = API_DEX_EU) then
        lSysWarnInfo.Caption := info + RS_DEX + sLineBreak + RS_DEX_OLD
      else
        lSysWarnInfo.Caption := info + RS_DEX;
      pnSysWarn.Color := $0053A2E8;
    end;
    API_NS3:
    begin
      pnSysWarn.Show;
      lSysWarnInfo.Caption := warn + RS_BETA;
    end;
    API_XDRIP:
    begin
      pnSysWarn.Show;
      lSysWarnInfo.Caption := info + RS_XDRIP;
    end;
    API_TANDEM_EU,
    API_TANDEM_USA:
    begin
      pnSysWarn.Show;
      lSysWarnInfo.Caption := warn + RS_TANDEM;
    end;
    API_CARELINK_US,
    API_CARELINK_EU:
    begin
      pnSysWarn.Show;
      lSysWarnInfo.Caption := warn + RS_CARELINK;
    end;
    API_LLU:
    begin
      pnSysWarn.Show;
      lSysWarnInfo.Caption := warn + RS_LLU;
    end;
    end;
    {$ifdef DEBUG}
    if cbSys.Text in API_DEBUG then
    begin
      pnSysWarn.Show;
      lSysWarnInfo.Caption := warn + RS_DEBUG_WARN;
    end;
    {$endif}
  end;

begin
  pnSysWarn.Hide;
  gbOverride.Color := clDefault;
  // Picking anything resolves the unknown-backend state, so the save path stops
  // preserving the stale value and writes the new selection.
  if cbSys.ItemIndex >= 0 then
    FUnknownBackend := '';
  //if not (sender is TfConf) then
  WarnUnstableAPI;
  // Update parameter labels above edits based on backend
  getAPILabels(user, pass);
  label15.caption := user;
  lPass.Caption := pass;
  updateWebLoginUI;
  // The help strip shows the chosen backend's own description; the credit
  // and the formatted version stay behind "More" (ShowBackendInfo).
  if selectedAPIClass <> nil then
    cbSys.Hint := HtmlToPlain(selectedAPIClass.ParamLabel(APLDescHTML))
  else
    cbSys.Hint := RS_CHOOSE_SYSTEM;
  if FHelpSource = cbSys then
  begin
    FHelpSource := nil; // force a refresh of the strip
    ShowHelpFor(cbSys);
  end;
end;

procedure TfConf.cbUserClick(Sender: TObject);
begin

end;

procedure TfConf.cbUserColorChanged(Sender: TObject);
begin
  FUserDirty := true;
end;

procedure TfConf.edCommaSep1Change(Sender: TObject);
begin
  edCommaSep.Text := edCommaSep1.Text;
end;

procedure TfConf.edCommaSepChange(Sender: TObject);
begin
  edCommaSep1.Text := edCommaSep.Text;
  // The Display miniature renders the reading with this separator.
  RefreshDotPreview(nil);
end;

procedure TfConf.edNickChange(Sender: TObject);
begin
  FUserDirty := true;
end;

procedure TfConf.ePassEnter({%H-}Sender: TObject);
begin
  ePass.PasswordChar := #0;
end;

procedure TfConf.ePassExit({%H-}Sender: TObject);
begin
  ePass.PasswordChar := '*';
end;

{------------------------------------------------------------------------------
  Help strip: the explanation of whatever setting the mouse is over (or, with
  the keyboard, the focused one) sits in a band under the page, replacing the
  "?" buttons that used to open a popup per setting. Help is stored as the
  control's Hint - the property the LCL has for exactly this - so the search
  can match on it too. Nothing in the dialog turns ShowHint on, so no tooltip
  doubles the strip; the two preview controls that do want a tooltip keep it.
------------------------------------------------------------------------------}
function HtmlToPlain(const AHtml: string): string;
var
  i: integer;
  tag: string;
begin
  // The texts shared with the HTML dialogs use <b>, <i> and <br> only
  Result := '';
  i := 1;
  while i <= Length(AHtml) do
  begin
    if AHtml[i] = '<' then
    begin
      tag := '';
      Inc(i);
      while (i <= Length(AHtml)) and (AHtml[i] <> '>') do
      begin
        tag := tag + AHtml[i];
        Inc(i);
      end;
      if LowerCase(Copy(Trim(tag), 1, 2)) = 'br' then
        Result := Result + LineEnding;
    end
    else
      Result := Result + AHtml[i];
    Inc(i);
  end;
  Result := StringReplace(Result, '&lt;', '<', [rfReplaceAll]);
  Result := StringReplace(Result, '&gt;', '>', [rfReplaceAll]);
  Result := StringReplace(Result, '&amp;', '&', [rfReplaceAll]);
end;

procedure TfConf.AssignHelpTexts;
begin
  // Essentials
  cbLang.Hint := RS_OVERRIDE_LANGUAGE;
  edCommaSep1.Hint := RS_DECIMAL_HELP;
  gbOverride1.Hint := RS_OVERRIDE_HELP;
  pnMisc1.Hint := RS_OUTDATED_HELP;
  // Data source: cbSys is filled by cbSysChange, per backend
  // Glucose & ranges
  gbOverride.Hint := RS_OVERRIDE_HELP;
  Panel17.Hint := Format(RS_MIN_MINUTES, [MAX_MIN]);
  GroupBox7.Hint := RS_Custom_Range_Help;
  // Alerts
  cbFlash.Hint := RS_BADGE_FLASH_HELP;
  cgNotifications.Hint := RS_NOTIFICATION_HELP;
  pnMisc.Hint := RS_OUTDATED_HELP;
  lAlertDurRow.Hint := RS_MUST_PERSIST_HELP;
  spAlertDurHi.Hint := RS_MUST_PERSIST_HELP;
  spAlertDurLo.Hint := RS_MUST_PERSIST_HELP;
  spAlertDurUrg.Hint := RS_MUST_PERSIST_HELP;
  lAlertHystRow.Hint := RS_CLEAR_MARGIN_HELP;
  fsAlertHystHi.Hint := RS_CLEAR_MARGIN_HELP;
  fsAlertHystLo.Hint := RS_CLEAR_MARGIN_HELP;
  fsAlertHystUrg.Hint := RS_CLEAR_MARGIN_HELP;
  // Predictions
  cbPredictions.Hint := RS_PREDICTION_HELP;
  cbPredictShort.Hint := RS_SHORT_MODE_HELP;
  cbPredictShortFullArrows.Hint := RS_Full_Arrow_Set_Help;
  cbWarnLoHi.Hint := RS_Warn_HiLow;
  lPredictShortMinutes.Hint := RS_PREDICTION_HORIZON;
  cbPredictShortMinutes.Hint := RS_PREDICTION_HORIZON;
  // Display
  cbProgress.Hint := RS_PROGRESS_HELP;
  cbClock.Hint := RS_CLOCK_HELP;
  cbAlternate.Hint := RS_ALTERNATE_HELP;
  cbRotatingArrow.Hint := RS_ROTATING_ARROW_HELP;
  cbBadgeTrend.Hint := RS_BADGE_TREND_HELP;
  cbMenuBarReading.Hint := RS_MENUBAR_READING_HELP;
  cbRangeColor.Hint := RS_RANGE_COLOR_HELP;
  cbOnTop.Hint := RS_ON_TOP_HELP;
  cbHideFromCapture.Hint := RS_HIDE_FROM_CAPTURE_HELP;
  cbNoBorders.Hint := RS_NO_BORDERS_HELP;
  Label4.Hint := RS_WINDOW_POS_HELP;
  cbPos.Hint := RS_WINDOW_POS_HELP;
  cbSize.Hint := RS_REMEMBER_SIZE_HELP;
  // Colors / graph
  cbPaintHiLo.Hint := RS_COLOR_BG;
  cbPaintHiLoRange.Hint := RS_COLOR_BG;
  cbPaintLines.Hint := RS_Threashold_Lines_Help;
  // Fine-tuning
  cbPrivacy.Hint := RS_PRIVACY_HELP;
  cbTimeStamp.Hint := RS_TIMESTAMP_HELP;
  cbConnectivityButton.Hint := RS_CONNECT_HELP;
  cbShowSensorExpiry.Hint := RS_DISPLAY_ADVANCED_HELP;
  pnDeltaMax.Hint := RS_DELTA_MAX;
  Label39.Hint := RS_SCALE_DIFF_HELP;
  fsDiffScale.Hint := RS_SCALE_DIFF_HELP;
  Panel25.Hint := RS_PRED_SCALE_HELP;
  Panel26.Hint := RS_DIFF_RIGHT_HELP;
  pDecimal.Hint := RS_DECIMAL_HELP;
  // Music & links
  gbURL.Hint := RS_Use_URL_Help;
  cbMediaDisable.Hint := RS_DISABLE_MEDIA;
  // Accounts
  gbUsers.Hint := HtmlToPlain(RS_Multi_User_Help);
  gbMulti.Hint := gbUsers.Hint;
end;

function TfConf.HelpSourceOf(AControl: TControl): TControl;
begin
  Result := AControl;
  while (Result <> nil) and not (Result is TCustomForm) do
  begin
    if Result.Hint <> '' then
      Exit;
    Result := Result.Parent;
  end;
  Result := nil;
end;

function TfConf.HelpOverflows(const AText: string): boolean;
var
  r: TRect;
  bmp: TBitmap;
begin
  r := Rect(0, 0, lHelpText.Width, 0);
  // Measure on a temporary bitmap: this runs from hover, not from a paint,
  // and a control canvas outside paint is unsafe on Cocoa (see ScaleLbl).
  bmp := TBitmap.Create;
  try
    bmp.SetSize(1, 1);
    bmp.Canvas.Font := lHelpText.Font;
    DrawText(bmp.Canvas.Handle, PChar(AText), Length(AText), r,
      DT_CALCRECT or DT_WORDBREAK or DT_NOPREFIX);
  finally
    bmp.Free;
  end;
  Result := r.Bottom > lHelpText.Height;
end;

procedure TfConf.ShowHelpFor(ASource: TControl);
var
  txt: string;
begin
  if ASource = FHelpSource then
    Exit;
  FHelpSource := ASource;
  if ASource = nil then
  begin
    lHelpText.Caption := RS_HELP_IDLE;
    lHelpMore.Visible := false;
    Exit;
  end;
  txt := ASource.Hint;
  lHelpText.Caption := txt;
  // A longer write-up exists for the data source (its full description and
  // driver credit) and for delta slots (a doc page); everything else only
  // needs the link when the strip cannot hold it.
  lHelpMore.Visible := (ASource = cbSys) or (ASource = pnDeltaMax) or
    HelpOverflows(txt);
end;

procedure TfConf.lHelpMoreClick(Sender: TObject);
begin
  if FHelpSource = nil then
    Exit;
  if FHelpSource = cbSys then
    ShowBackendInfo
  else
  if FHelpSource = pnDeltaMax then
    OpenURL('https://github.com/slicke/trndi/blob/main/doc/DeltaMax.md')
  else
  if (FHelpSource = gbUsers) or (FHelpSource = gbMulti) then
    ShowHTMLMessage(RS_Multi_User_Help)
  else
    ShowMessage(FHelpSource.Hint);
end;

procedure TfConf.AppUserInput(Sender: TObject;
  {$IF LCL_FULLVERSION >= 4990000}var Msg: TLMessage{$ELSE}Msg: cardinal{$ENDIF});
var
  c, src: TControl;
begin
  if not Showing then
    Exit;
  // Keyboard: a focus change re-aims the strip at the new control
  if ActiveControl <> FLastFocus then
  begin
    FLastFocus := ActiveControl;
    src := HelpSourceOf(ActiveControl);
    if src <> nil then
    begin
      ShowHelpFor(src);
      Exit;
    end;
  end;
  c := FindLCLControl(Mouse.CursorPos);
  if (c = nil) or (GetParentForm(c) <> Self) then
    Exit;
  // Over the strip itself: hold what it shows, or "More" could never be
  // reached - the pointer leaves the setting on the way there.
  if (c = pnHelpStrip) or (c.Parent = pnHelpStrip) then
    Exit;
  src := HelpSourceOf(c);
  // Over something without help (a gap, the header, the sidebar) the last
  // text stays rather than blanking; a page change resets it instead.
  if src <> nil then
    ShowHelpFor(src);
end;

procedure TfConf.FormClose(Sender: TObject; var CloseAction: TCloseAction);
var
  err: string;
begin
  // Only a save needs a usable data source; Cancel (and the window's own
  // close button, which the LCL maps to mrCancel) must always get out.
  if (ModalResult = mrOK) and not validateUser(err) then
  begin
    ShowMessage(err);
    CloseAction := caNone;
  end;
end;

procedure TfConf.bOKClick(Sender: TObject);
begin
  ModalResult := mrOK; // FormClose validates and may veto
end;

procedure TfConf.LayoutFooterButtons;
const
  GAP = 8;
  MARGIN = 12;
var
  first, last: TButton;
begin
  if SlickeUseReversedButtons then
  begin
    first := bCancel;
    last := bOK;
  end
  else
  begin
    first := bOK;
    last := bCancel;
  end;
  last.Left := pnFooter.ClientWidth - MARGIN - last.Width;
  first.Left := last.Left - GAP - first.Width;
end;

procedure TfConf.bLimitsClick({%H-}Sender: TObject);
begin
end;

function TfConf.validateUser(var error: string): boolean;
begin
  // cbSys is csDropDownList, so the only way to reach an unselected picker is
  // the load path deliberately leaving it that way for a stored backend that no
  // longer resolves. Closing here would keep that dead value (the save path
  // skips an unselected picker so an unrelated change cannot clobber it),
  // leaving Trndi with no usable data source — so require a choice instead.
  // CheckBackendCredentials cannot catch this: an empty name misses the
  // registry and reports bceNone.
  if cbSys.ItemIndex < 0 then
  begin
    error := RS_ERR_NO_BACKEND;
    Exit(false);
  end;

  case CheckBackendCredentials(cbSys.Text, eAddr.Text, ePass.Text) of
  bceAddress:
    error := RS_ERR_ADDRESS;
  bceEmail:
    error := RS_ERR_EMAIL;
  bcePassword:
    error := RS_ERR_PASSWORD;
  bceToken:
    error := RS_ERR_CARELINK_TOKEN;
  else
    Exit(true);
  end;
  Result := false;
end;

procedure TfConf.cbMediaDisableChange(Sender: TObject);
begin
  gbMedia.Enabled := not cbMediaDisable.checked;
end;

procedure TfConf.cbOnTopChange(Sender: TObject);
begin
  // Wayland compositors ignore an application's stay-on-top request, so the
  // setting only takes effect through a compositor-side rule — tell the user
  // how instead of failing silently.
  if cbOnTop.Checked and self.Showing and TrndiNative.IsWaylandSession then
    ShowMessage(RS_WAYLAND);
end;

// The automatic-doses box only means anything while the overlay is on.
procedure TfConf.cbBolusOverlayChange(Sender: TObject);
begin
  cbBolusOverlayAuto.Enabled := cbBolusOverlay.Checked;
end;

// The thickness and dot-size picks only mean something while the line is on,
// and the line is part of what the Display miniature shows — so one handler
// does both.
procedure TfConf.cbDotLineChange(Sender: TObject);
begin
  cbDotLineWidth.Enabled := cbDotLine.Checked;
  cbDotLineDots.Enabled := cbDotLine.Checked;
  RefreshDotPreview(Sender);
end;

procedure TfConf.bScaleAgoClick(Sender: TObject);
begin

end;

procedure TfConf.bAddClick(Sender: TObject);
var
  s, x: string;
  c: char;
  mr: TModalResult;
  i: integer;
begin
  s := SlickeInput(sdsAuto, RS_ENTER_USER, RS_ENTER_USER, RS_ENTER_NAME, '', mr);
  if mr = mrOk then
  begin
    if Trim(s) = '' then
    begin
      ShowMessage(RS_ENTER_ANY);
      Exit;
    end;
    for c in s do
      if not (c in ['0'..'9', 'A'..'Z', 'a'..'z', ' ']) then
      begin
        ShowMessage(RS_ENTER_NAME);
        Exit;
      end;

    // No duplicates!
    for x in lbusers.Items do
      if s = x then
      begin
        ShowMessage(RS_DUPE_NAME);
        Exit;
      end;
    // Re-adding a name cancels a pending "erase settings" from this session,
    // restoring the account instead
    i := FUserErased.IndexOf(s);
    if i >= 0 then
      FUserErased.Delete(i);
    lbUsers.AddItem(s, nil);
    lbUsers.Enabled := true;
    lbUsers.ItemIndex := lbUsers.Items.Count - 1; // Show the new account
  end;
end;

{ Forget every hint the user dismissed, so all of them explain themselves once
  more. Deliberately separate from the master switch above it: that one hides
  the hints without discarding which ones were already answered. }
procedure TfConf.bResetHintsClick(Sender: TObject);
begin
  tnative.DeleteSetting(HINTS_HIDDEN_KEY);
  ShowMessage(RS_HINTS_RESET);
end;

procedure TfConf.bCommonClick(Sender: TObject);
begin
  SelectPage(tsCommon);
end;

procedure TfConf.bExtOpenClick(Sender: TObject);
begin
  OpenDocument(eExt.Text);
end;

procedure TfConf.bExtReloadClick(Sender: TObject);
{$ifdef TrndiExt}
var
  extensionsPath: string;
{$endif}
begin
  {$ifdef TrndiExt}
  if Assigned(FOnReloadExtensions) then
    FOnReloadExtensions(Sender);
  // Refresh the list so newly enabled/disabled extensions and their counts
  // reflect the post-reload state.
  extensionsPath := eExt.Text;
  if extensionsPath <> '' then
    LoadExtensionList(extensionsPath);
  SlickeMessage(RS_EXT_RELOAD_TITLE, RS_EXT_RELOAD_DONE, uxmtInformation);
  {$endif}
end;

procedure TfConf.lbExtensionsClickCheck(Sender: TObject);
{$ifdef TrndiExt}
var
  idx: integer;
  extId: string;
{$endif}
begin
  {$ifdef TrndiExt}
  idx := lbExtensions.ItemIndex;
  if (FExtPaths = nil) or (idx < 0) or (idx >= FExtPaths.Count) then
    Exit;
  extId := ExtIdFromPath(FExtPaths[idx]);
  // A case-twin loser row is disabled because its extId — and so this very
  // key — belongs to the winning file; if the widgetset toggled it anyway,
  // restore the stored state instead of writing over the winner's flag.
  if not lbExtensions.ItemEnabled[idx] then
  begin
    lbExtensions.Checked[idx] :=
      tnative.GetBoolSetting('ext.enabled.' + extId, true);
    Exit;
  end;
  tnative.SetSetting('ext.enabled.' + extId, lbExtensions.Checked[idx]);
  {$endif}
end;

procedure TfConf.bFontReadingClick(Sender: TObject);
begin
  PickDisplayFont(FFontVal, RS_SELECT_FONT_READING, '123');
end;

procedure TfConf.bFontArrowClick(Sender: TObject);
begin
  PickDisplayFont(FFontArrow, RS_SELECT_FONT_ARROW, '→');
end;

procedure TfConf.bFontTimeClick(Sender: TObject);
begin
  PickDisplayFont(FFontAgo, RS_SELECT_FONT_TIME, '10 min');
end;

procedure TfConf.bRemoveClick(Sender: TObject);
var
  uname: string;
  i: integer;
begin
  if lbUsers.ItemIndex < 0 then
    Exit;
  uname := lbUsers.Items[lbUsers.ItemIndex];
  if UserKeyOf(uname) = USER_KEY_DEFAULT then
    Exit; // The default account cannot be removed

  if SlickeDialog(sdsAuto, tsMulti.Caption, Format(RS_REMOVE_CONFIRM, [uname]),
    [[mbYes, mbNo], [mbNo, mbYes]]) <> mrYes then
    Exit;

  // Removal alone is a soft delete (re-adding the name restores the account);
  // wiping the stored settings is a separate, explicit choice — and even that
  // only happens if the dialog is saved (see CommitUserAccounts)
  if SlickeDialog(sdsAuto, tsMulti.Caption, Format(RS_REMOVE_ERASE, [uname]),
    [[mbYes, mbNo], [mbNo, mbYes]]) = mrYes then
  begin
    if FUserErased.IndexOf(uname) < 0 then
      FUserErased.Add(uname);
  end
  else
    ShowMessage(RS_REMOVE_ACC);

  // Drop staged edits so a re-added name starts from its stored values
  i := FUserNicks.IndexOfName(uname);
  if i >= 0 then
    FUserNicks.Delete(i);
  i := FUserColors.IndexOfName(uname);
  if i >= 0 then
    FUserColors.Delete(i);
  if FShownUserKey = uname then
    FShownUserKey := '';

  lbUsers.DeleteSelected;
  if lbUsers.Items.Count <= 1 then
    lbUsers.Enabled := false;
  if lbUsers.ItemIndex < 0 then
  begin
    gbMulti.Enabled := false;
    bRemove.Enabled := false; // No item selected now
  end;
end;

procedure TfConf.ShowBackendInfo;
function HtmlEscapeBasic(const S: string): string;
  begin
    Result := StringReplace(S, '<', '&lt;', [rfReplaceAll]);
    Result := StringReplace(Result, '>', '&gt;', [rfReplaceAll]);
  end;
var
  s, c, x: string;
  sys: TrndiAPIClass;
begin

  s := '';
  c := '';
  sys := BackendClassOf(cbSys.Text);

  if not assigned(sys) then
    s := RS_CHOOSE_SYSTEM
  else
  begin
    s := sys.ParamLabel(APLDescHTML);
    c := HTMLEscapeBasic(sys.paramLabel(APLCopyright));
  end;

  x := StringOfChar('-', Length(RS_DRIVER_CONTRIBUTOR + c));

  if s <> '' then
  begin
    s := s + sHTMLLineBreak + sHTMLLineBreak + x + sHTMLLineBreak + RS_DRIVER_CONTRIBUTOR + c;
    SlickeMsg(sdsAuto, 'API', s, [mbClose],uxmtInformation,20, 1.2);
  end;

end;

procedure TfConf.bSysNoticeClick(Sender: TObject);
var
  ns, url: string;
begin
  ns := tnative.getNotificationSystem;
  url := '';

  case ns of
  'notify-send':
    url := 'https://www.google.com/search?q=notify-send';
  end;
  // Natives:
  // NSUserNotification
  // dbus / gdbus
  // WinRT-Toast

  if url <> '' then
  begin
    if SlickeMsg(sdsAuto, RS_NOTIFICATIONS, RS_NOTIFY_TITLE,
      Format(RS_NOTIFY_TXT, [ns]), '', uxclWhite, uxclRed,
      [[mbOK, mbSlickeRead], [mbSlickeRead, mbOK]],
      uxmtCustom, 0) <> mrOk then
      OpenURL(url);
  end
  else
    SlickeMessage(RS_NOTIFICATIONS, RS_NOTIFY_SYSTEM);

end;

procedure TfConf.bSysTouchClick(Sender: TObject);
begin
  ShowMessage(RS_HASTOUCH);
end;

procedure TfConf.bTestAnnounceClick(Sender: TObject);
begin
  if not tnative.SpeakAvailable then
    ShowMessage(Format(Rs_Announce_Not_Available, [tnative.SpeakSoftwareName]))
  else
    tnative.attention('Trndi Test', 'test');
end;

procedure TfConf.bTestClick(Sender: TObject);
var
  res: maybeBool;
  err: string;
  sys: TrndiAPIClass;
begin
  err := '';
  sys := selectedAPIClass;
  if sys = nil then
  begin
    ShowMessage(RS_TEST_UNSUPPORTED);
    exit;
  end;
  res := sys.testConnection(eAddr.text, ePass.text, err);

  case res of
  MaybeBool.false:
  begin
    ShowMessage(RS_TEST_FAIL);
    if ssShift in getKeyShiftState then
      ShowMessage(err);
  end;
  MaybeBool.true:
    ShowMessage(RS_TEST_SUCCESS);
  else
    ShowMessage(RS_TEST_UNSUPPORTED)
  end;

end;

{------------------------------------------------------------------------------
  Resolve the metaclass of the backend currently selected in cbSys. Used for
  class-level capability queries (e.g. supportsWebLogin). Returns nil for
  anything unmapped.
------------------------------------------------------------------------------}
function TfConf.selectedAPIClass: TrndiAPIClass;
begin
  Result := BackendClassOf(cbSys.Text);
end;

{------------------------------------------------------------------------------
  For backends that offer an in-app browser login (CareLink), show the "Log in"
  button and hide the username field — the username is captured from the token
  during login. Other backends keep the normal username entry.
------------------------------------------------------------------------------}
procedure TfConf.updateWebLoginUI;
var
  cls: TrndiAPIClass;
  webLogin: boolean;
begin
  cls := selectedAPIClass;
  webLogin := Assigned(cls) and cls.supportsWebLogin;

  bLogin.Visible := webLogin;
  Label15.Visible := not webLogin;
  eAddr.Visible := not webLogin;

  // The username is captured from the token, so the field is hidden. Seed a
  // non-empty value so a target is always stored (keeps the first-run guide
  // from triggering) even if the user pastes token data manually instead of
  // using the browser login; the login flow overwrites it with the real name.
  if webLogin and (Trim(eAddr.Text) = '') then
    eAddr.Text := 'carelink';
end;

{------------------------------------------------------------------------------
  Assisted CareLink login. The whole flow (confirm, run the backend's Node.js
  helper, capture the token into the credential field, manual-instructions
  fallback) lives in trndi.weblogin so the settings form and the first-run
  wizard behave the same; this handler only supplies the localized texts.
------------------------------------------------------------------------------}
function ConfWebLoginTexts: TWebLoginTexts;
begin
  Result.RunTitle   := RS_WEBLOGIN_RUN_TITLE;
  Result.RunPrompt  := RS_WEBLOGIN_RUN_PROMPT;
  Result.Installing := RS_WEBLOGIN_INSTALLING;
  Result.Waiting    := RS_WEBLOGIN_WAITING;
  Result.CapturedOK := RS_WEBLOGIN_OK;
  Result.FailTitle  := RS_WEBLOGIN_FAIL_TITLE;
  Result.NoScript   := RS_WEBLOGIN_NOSCRIPT;
  Result.NoNode     := RS_WEBLOGIN_NONODE;
  Result.NpmFailed  := RS_WEBLOGIN_NPM_FAIL;
  Result.NoOutput   := RS_WEBLOGIN_NO_OUTPUT;
  Result.BadOutput  := RS_WEBLOGIN_BAD_OUTPUT;
  Result.HelpTitle  := RS_WEBLOGIN_TITLE;
  Result.HelpBody   := RS_WEBLOGIN_HELP;
end;

function CaptureWebLogin(ACls: TrndiAPIClass; out ACred: string): boolean;
var
  T: TWebLoginTexts;
  res: TWebLoginResult;
begin
  T := ConfWebLoginTexts;
  res := CaptureWebLoginCredential(ACls, T, nil, ACred);
  Result := res = wlrOK;
  if not Result then
    ExplainWebLoginFailure(ACls, res, T);
end;

procedure TfConf.bLoginClick(Sender: TObject);
begin
  RunAssistedWebLogin(selectedAPIClass, bLogin, ePass, RS_WEBLOGIN_BUTTON,
    ConfWebLoginTexts, Self);
end;

procedure TfConf.bTestSpeechClick(Sender: TObject);
begin
  if rbUnit.ItemIndex = 0 then
    tnative.speak('test 5.5')
  else
    tnative.speak('test 100');
end;

procedure TfConf.cbTTSChange(Sender: TObject);
begin
  cbTTSVoice.Enabled := cbTTS.Checked;
  seTTSRate.Enabled := cbTTS.Checked;
  Label36.Enabled := cbTTS.Checked;
  Label37.Enabled := cbTTS.Checked;
  bTestSpeech.Enabled := cbTTS.Checked;
end;

procedure TfConf.PopulateTTSVoices;
{$ifdef X_WIN}
var
  Voice: olevariant;
  Voices: olevariant;
  i: integer;
  voiceName: string;
{$endif}
{$ifdef X_MAC}
var
  Proc: TProcess;
  Output: string;
  Lines: TStringList;
  i, j, hashPos, lastSpace: integer;
  voiceName: string;
  Voices: NSArray;
  vID: NSString;
  attrs: NSDictionary;
  nameObj: NSString;
{$endif}
begin
  cbTTSVoice.Items.Clear;
  cbTTSVoice.Items.Add('Default');

  {$ifdef X_WIN}
  // Creating the SpVoice object doubles as the availability check; going
  // through SpeakAvailable first would create the (slow) COM object twice.
  try
    Voice := CreateOleObject('SAPI.SpVoice');
    Voices := Voice.GetVoices('', '');
    if not VarIsEmpty(Voices) then
    begin
      for i := 0 to Voices.Count - 1 do
      begin
          try
            voiceName := VarToStr(Voices.Item(i).GetDescription(0));
            cbTTSVoice.Items.Add(voiceName);
        except
          // Skip voices that can't provide a description
          cbTTSVoice.Items.Add('Voice ' + IntToStr(i + 1));
        end;
      end;
    end;
  except
    // SAPI not available or failed
  end;
  {$endif}

  {$ifdef X_MAC}
  if tnative.SpeakAvailable then
  begin
    // Prefer Cocoa API on macOS (more reliable than parsing `say` output)
    try
      Voices := NSSpeechSynthesizer.availableVoices;
      if Voices <> nil then
      begin
        for i := 0 to Integer(Voices.count) - 1 do
        begin
          vID := NSString(Voices.objectAtIndex(i));
          if vID = nil then Continue;
          attrs := NSSpeechSynthesizer.attributesForVoice(vID);
          if attrs <> nil then
          begin
            try
              nameObj := NSString(attrs.objectForKey(StrToNSStr('NSVoiceName')));
              voiceName := '';
              if nameObj <> nil then
                voiceName := NSStrToStr(nameObj);
              if voiceName = '' then
                voiceName := NSStrToStr(NSString(vID));
              if voiceName <> '' then
                cbTTSVoice.Items.Add(voiceName)
              else
                cbTTSVoice.Items.Add('Voice ' + IntToStr(i + 1));
            except
              cbTTSVoice.Items.Add('Voice ' + IntToStr(i + 1));
            end;
          end;
        end;
      end;
    except
      // Fallback: keep default-only list when Cocoa query fails
    end;
  end;
  {$endif}

  {$ifdef X_PC}  // Linux
  // For Linux speech-dispatcher, add the standard voice types
  cbTTSVoice.Items.Add('Male 1');
  cbTTSVoice.Items.Add('Male 2');
  cbTTSVoice.Items.Add('Male 3');
  cbTTSVoice.Items.Add('Female 1');
  cbTTSVoice.Items.Add('Female 2');
  cbTTSVoice.Items.Add('Female 3');
  {$endif}
end;

{------------------------------------------------------------------------------
  Enumerate TTS voices on first demand and apply the selection stashed by
  LoadUserSettings. Enumeration (SAPI COM on Windows, Cocoa on macOS) is slow,
  so it runs when the Accessibility tab is shown, not when the dialog opens.
------------------------------------------------------------------------------}
procedure TfConf.EnsureTTSVoices;
begin
  if FTTSVoicesLoaded then
    Exit;
  FTTSVoicesLoaded := true;

  PopulateTTSVoices;

  if (pendingTTSVoiceName <> '') and
    (cbTTSVoice.Items.IndexOf(pendingTTSVoiceName) >= 0) then
    cbTTSVoice.ItemIndex := cbTTSVoice.Items.IndexOf(pendingTTSVoiceName)
  else
  if (pendingTTSVoiceIndex >= 0) and
    (pendingTTSVoiceIndex < cbTTSVoice.Items.Count) then
    cbTTSVoice.ItemIndex := pendingTTSVoiceIndex
  else
    cbTTSVoice.ItemIndex := 0;
end;

procedure TfConf.tsAccessShow(Sender: TObject);
begin
  EnsureTTSVoices;
end;

{------------------------------------------------------------------------------
  Fill the Razer device list on first demand. Initializing the Chroma SDK can
  block for over a second while it connects to Synapse, so it is deferred to
  the Chroma tab's OnShow. When the main app already holds an initialized
  instance (razer.enabled), the caller passes it via the chroma field and it
  is reused instead of re-initializing.
------------------------------------------------------------------------------}
procedure TfConf.PopulateChromaDevices;
var
  own: TRazerChromaBase;
  i: integer;
begin
  if FChromaListLoaded then
    Exit;
  FChromaListLoaded := true;

  if Assigned(chroma) and chroma.Initialized then
  begin
    for i := 0 to chroma.GetDeviceCount - 1 do
      lbChroma.Items.Add(chroma.GetDevice(i).Name);
    Exit;
  end;

  own := TRazerChromaFactory.CreateInstance;
  try
    if not own.Initialize then
      lbChroma.Items.Add('No Razer driver detected')
    else
      for i := 0 to own.GetDeviceCount - 1 do
        lbChroma.Items.Add(own.GetDevice(i).Name);
  finally
    own.Free;
  end;
end;

procedure TfConf.tsChromaShow(Sender: TObject);
begin
  Screen.Cursor := crHourGlass;
  try
    PopulateChromaDevices;
  finally
    Screen.Cursor := crDefault;
  end;
end;

procedure TfConf.bExportSettingsClick(Sender: TObject);
var
  settingsData, encodedData: string;
  dlg: TSaveDialog;
begin
  settingsData := tnative.ExportSettings;
  if settingsData = '' then
  begin
    ShowMessage(RS_EXPORT_EMPTY);
    Exit;
  end;

  encodedData := EncodeStringBase64(settingsData);

  dlg := TSaveDialog.Create(nil);
  try
    dlg.Title := RS_EXPORT_TITLE;
    dlg.Filter := RS_SETTINGS_FILTER;
    dlg.DefaultExt := 'trndi';
    dlg.FileName := 'trndi_settings.trndi';
    dlg.Options := dlg.Options + [ofOverwritePrompt];

    if dlg.Execute then
    begin
      with TFileStream.Create(dlg.FileName, fmCreate) do
      try
        WriteBuffer(encodedData[1], Length(encodedData));
      finally
        Free;
      end;
      ShowMessage(RS_EXPORT_OK);
    end;
  finally
    dlg.Free;
  end;
end;

procedure TfConf.bImportSettingsClick(Sender: TObject);
var
  encodedData, settingsData: string;
  dlg: TOpenDialog;
begin
  dlg := TOpenDialog.Create(nil);
  try
    dlg.Title := RS_IMPORT_TITLE;
    dlg.Filter := RS_SETTINGS_FILTER;
    dlg.DefaultExt := 'trndi';

    if dlg.Execute then
    begin
      with TFileStream.Create(dlg.FileName, fmOpenRead) do
      try
        SetLength(encodedData, Size);
        if Size > 0 then
          ReadBuffer(encodedData[1], Size);
      finally
        Free;
      end;

      if Trim(encodedData) = '' then
      begin
        ShowMessage(RS_IMPORT_EMPTY);
        Exit;
      end;

      try
        settingsData := DecodeStringBase64(encodedData);
        tnative.ImportSettings(settingsData);
        ShowMessage(RS_IMPORT_OK);
      except
        on E: Exception do
          ShowMessage(Format(RS_IMPORT_FAIL, [E.Message]));
      end;
    end;
  finally
    dlg.Free;
  end;
end;

procedure TfConf.ApplyThemeToPickers(const theme: TTrndiTheme);
begin
  cl_ok_bg.ButtonColor := theme.ColorOk;
  cl_hi_bg.ButtonColor := theme.ColorHigh;
  cl_lo_bg.ButtonColor := theme.ColorLow;

  cl_ok_txt.ButtonColor := theme.ColorOkText;
  cl_hi_txt.ButtonColor := theme.ColorHighText;
  cl_lo_txt.ButtonColor := theme.ColorLowText;

  cl_hi_bg_cust.ButtonColor := theme.ColorRangeHigh;
  cl_lo_bg_cust.ButtonColor := theme.ColorRangeLow;

  cl_hi_txt_cust.ButtonColor := theme.ColorRangeHighText;
  cl_lo_txt_cust.ButtonColor := theme.ColorRangeLowText;

  RefreshDotPreview(nil);
end;

function TfConf.ThemeFromPickers: TTrndiTheme;
begin
  Result.ColorOk            := cl_ok_bg.ButtonColor;
  Result.ColorHigh          := cl_hi_bg.ButtonColor;
  Result.ColorLow           := cl_lo_bg.ButtonColor;

  Result.ColorOkText        := cl_ok_txt.ButtonColor;
  Result.ColorHighText      := cl_hi_txt.ButtonColor;
  Result.ColorLowText       := cl_lo_txt.ButtonColor;

  Result.ColorRangeHigh     := cl_hi_bg_cust.ButtonColor;
  Result.ColorRangeLow      := cl_lo_bg_cust.ButtonColor;

  Result.ColorRangeHighText := cl_hi_txt_cust.ButtonColor;
  Result.ColorRangeLowText  := cl_lo_txt_cust.ButtonColor;
end;

procedure TfConf.RefreshDotPreview(Sender: TObject);
begin
  pbDotPreview.Invalidate;
  // The Display and Trend graph miniatures draw with the same pickers and
  // mode, so whatever repaints one repaints the others.
  pbDisplayPreview.Invalidate;
  pbGraphPreview.Invalidate;
end;

procedure TfConf.pbDotPreviewPaint(Sender: TObject);
begin
  if Assigned(FOnDotPreview) then
    FOnDotPreview(pbDotPreview.Canvas,
      Rect(0, 0, pbDotPreview.Width, pbDotPreview.Height),
      rgDots.ItemIndex, ThemeFromPickers);
end;

procedure TfConf.btResetClick(Sender: TObject);
begin
  // Same palette as the first-run defaults in umain — both come from trndi.theme.
  ApplyThemeToPickers(TrndiThemeClassic);

  // The dot coloring lives on this page and is derived from the palette above,
  // so the reset covers it too.
  rgDots.ItemIndex := Ord(DOT_COLOR_MODE_DEFAULT);

  // The pickers no longer hold whatever preset was loaded last.
  cbColorPreset.ItemIndex := 0;
end;

// Load the chosen preset into the pickers. Unlike the reset this leaves the
// dot coloring mode alone — a palette choice and a rendering choice are
// separate decisions.
procedure TfConf.cbColorPresetChange(Sender: TObject);
begin
  // Order matches the items added in ApplyCaptionsFromResources.
  case cbColorPreset.ItemIndex of
  1:
    ApplyThemeToPickers(TrndiThemeClassic);
  2:
    ApplyThemeToPickers(TrndiThemeModern);
  3:
    ApplyThemeToPickers(TrndiThemeAccessible);
  end;
end;

{------------------------------------------------------------------------------
  CommitUserAccounts
  ------------------
  Persist the Multi User tab. Called from umain's SaveUserSettings, i.e. only
  after the user answered Yes to saving — cancelling the dialog discards the
  staged edits and pending erasures alike. Runs before the caller rewrites
  users.names, so lbUsers still holds the final account list.
 ------------------------------------------------------------------------------}
procedure TfConf.CommitUserAccounts;
var
  i: integer;
  key: string;
function KeyIsLive(const key: string): boolean;
  begin
    // The default account always exists; named accounts must still be listed
    // (an edit staged before the account was removed must not resurrect it)
    Result := (key = USER_KEY_DEFAULT) or (lbUsers.Items.IndexOf(key) >= 0);
  end;
begin
  StageShownUserEdits; // Catch edits made right before closing the dialog

  for i := 0 to FUserErased.Count - 1 do
    tnative.WipeUserSettings(FUserErased[i]);

  for i := 0 to FUserColors.Count - 1 do
  begin
    key := FUserColors.Names[i];
    if not KeyIsLive(key) then
      Continue;
    SetConfigUserFromKey(key);
    tnative.SetColorSetting('user.color',
      TColor(StrToIntDef(FUserColors.ValueFromIndex[i], clBlack)));
  end;

  for i := 0 to FUserNicks.Count - 1 do
  begin
    key := FUserNicks.Names[i];
    if not KeyIsLive(key) then
      Continue;
    SetConfigUserFromKey(key);
    tnative.SetSetting('user.nick', FUserNicks.ValueFromIndex[i]);
  end;

  tnative.configUser := '';
end;

procedure TfConf.Button1Click(Sender: TObject);
begin
  Openurl('https://github.com/slicke/trndi/blob/main/doc/LANGUAGES.md');
end;

{------------------------------------------------------------------------------
  Reset the preview fonts to the UI default.

  pnDisplay carries the main window's default font (umain assigns it in
  SetupUIElements), so resetting to its name is "back to stock". Only the
  names are persisted, so only the names are reset.
------------------------------------------------------------------------------}
procedure TfConf.bFontResetClick(Sender: TObject);
begin
  FFontVal.Name := pnDisplay.Font.Name;
  FFontArrow.Name := pnDisplay.Font.Name;
  FFontAgo.Name := pnDisplay.Font.Name;
  RefreshDotPreview(nil);
end;

{------------------------------------------------------------------------------
  Check for the latest Trndi release (final, all platforms) and offer to open
  the downloads page. Pre-releases and platform-specific filtering are no
  longer used.

  Flow:
  - Fetch https://api.github.com/repos/slicke/trndi/releases/latest
  - Compare with current version via HasNewerRelease(..., pre=false)
  - Resolve a suitable asset URL via GetNewerVersionURL(res)
  - Prompt the user to open the browser
------------------------------------------------------------------------------}
procedure TfConf.Button3Click(Sender: TObject);
var
  res,   // raw JSON from GitHub API
  r,     // download URL
  rn,    // latest version name/tag
  s: string;
  rok: boolean;
begin
  TrndiNative.getURL('https://api.github.com/repos/slicke/trndi/releases/latest', res);
  rok := HasNewerRelease(res, rn, false);

  if rok then
  begin
    r := GetNewerVersionURL(res);
    if IsPRBuild then
      s := Format(RS_NEWVER_PR, [rn])
    else
      s := Format(RS_NEWVER, [rn]);
    if SlickeDialog(sdsAuto, RS_NEWVER_CAPTION, s,
      [[mbYes, mbNo], [mbNo, mbYes]], mtInformation) = mrYes then
      OpenURL(r);
  end
  else begin
    if IsPRBuild then
    begin
      // PR builds carry 'PR-<n>' as build number; don't pretend they are a
      // stable release, point the user to the latest one instead
      rn := GetLatestReleaseName(res);
      if rn = '' then
        rn := GetProductVersionMajorMinor('12.x');
      ShowMessage(Format(RS_UPTODATE_PR, [rn]));
    end
    // CI/BUILD_NUMBER are compile-time constants stamped by CI, so one branch
    // is always "unreachable" in any given build — both are needed
    {$PUSH}{$WARN 6018 OFF}
    else if CI and (BUILD_NUMBER <> 'dev') then
      ShowMessage(RS_UPTODATE)
    else
      ShowMessage(Format(RS_UPTODATE_DEV, [GetProductVersionMajorMinor('12.x')]));
    {$POP}
  end;
end;

procedure TfConf.bWebAPIClick(Sender: TObject);
begin

  if SlickeHTMLMsg(sdsAuto,'WebAPI', RS_WEBAPI,
    [[mbOK, mbSlickeRead], [mbSlickeRead, mbOK]], uxmtOK) <> mrOk then
    OpenURL('https://github.com/slicke/trndi/blob/main/doc/WebAPI.md');
end;

procedure TfConf.cbCust1Change(Sender: TObject);
begin
  cbCust.Checked := cbCust1.Checked;
  fsHi1.Enabled := fsHi.Enabled;
  fsLo1.Enabled := fsLo.Enabled;
end;

procedure TfConf.cbCustChange(Sender: TObject);
begin
  fsHi.Enabled := cbCust.Checked;
  fsLo.Enabled := cbCust.Checked;
  // Only when the user ticks the box, not when the stored state is loaded back
  // in - see SettingsLoading. The mirror below still follows either way.
  if (cbCust.Checked) and (not FSettingsLoading) and (cbSys.Text = API_NS) then
    ShowMessage(RS_OVERRIDE_NS);
  cbCust1.Checked := cbCust.Checked;
end;

procedure TfConf.cbCustRangeChange(Sender: TObject);
begin
  fsHiRange.Enabled := cbCustRange.Checked;
  fsLoRange.Enabled := cbCustRange.Checked;
  // As in cbCustChange: the notice belongs to the user's click, not to the load.
  if (cbCustRange.Checked) and (not FSettingsLoading) and (cbSys.Text = API_NS) then
    ShowMessage(RS_OVERRIDE_NS);
end;

procedure TfConf.cbPosChange(Sender: TObject);
{$ifdef X_LINUXBSD}
var
  s: string;
{$endif}
begin
  {$ifdef X_LINUXBSD}
  s := GetWindowManagerName;
  SlickeHTMLMsg(sdsAuto, RS_POS_TITLE, IfThen(s = '', RS_POS_UNKNOWN, Format(RS_POS, [s])));
  {$endif}
end;

procedure TfConf.UpdatePredictionStates;
var
  predOn, shortOn: boolean;
begin
  predOn  := cbPredictions.Checked;
  shortOn := predOn and cbPredictShort.Checked;

  cbPredictShort.Enabled            := predOn;
  cbPredictDots.Enabled             := predOn;
  cbWarnLoHi.Enabled                := predOn;
  cbPredictShortFullArrows.Enabled  := shortOn;
  rbPredictShortShowValue.Enabled   := shortOn;
  rbPredictShortArrowOnly.Enabled   := shortOn;
  cbPredictShortMinutes.Enabled     := shortOn;

  // The Display-tab miniature shows prediction marks only while dot mode is
  // effectively on, so a toggle here must repaint it.
  RefreshDotPreview(nil);
end;

procedure TfConf.cbPredictionsChange(Sender: TObject);
begin
  if cbPredictions.Checked and self.Showing then
    ShowMessage(RS_PredictionWarn);
  UpdatePredictionStates;
end;

procedure TfConf.cbPredictShortChange(Sender: TObject);
begin
  UpdatePredictionStates;
end;

procedure TfConf.cbPredictShortFullArrowsChange(Sender: TObject);
begin
  if cbPredictShortFullArrows.Checked and (self.Showing) then
    ShowMessage(RS_SHORTMODE_FULL);
end;

procedure TfConf.cbPredictShortMinutesChange(Sender: TObject);
begin
  // Persist short prediction horizon immediately so the main UI can reload it
  if cbPredictShortMinutes.ItemIndex >= 0 then
    case cbPredictShortMinutes.ItemIndex of
    0:
      tNative.SetSetting('predictions.short.minutes', '5');
    2:
      tNative.SetSetting('predictions.short.minutes', '15');
    else
      tNative.SetSetting('predictions.short.minutes', '10');
    end;
end;

procedure TfConf.cbPredictShortSizeChange(Sender: TObject);
begin
  // Apply short size selection to native settings immediately; the main UI will
  // reload settings after the dialog is closed and apply layout changes.
  if cbPredictShortSize.ItemIndex >= 0 then
    tNative.SetSetting('predictions.short.size', IntToStr(cbPredictShortSize.ItemIndex + 1));
  // We do not touch the main form from the settings form to avoid circular
  // dependencies; the main UI reads this setting and will refresh on dialog
  // close. If you want immediate preview, close the settings dialog.
end;

procedure TfConf.FormCreate(Sender: TObject);
var
  {$ifdef LCLGtk2}
  wc: TWinControl;
  wi: integer;
  {$endif}
  os, arch: string;
  i: integer;
begin
  // Search-hit frame: four bars parked until a search lands on a control
  // (see ShowHighlight), and the timer that takes them down again. Created
  // first, as HighlightSearchMatch runs from the page selection below.
  for i := Low(FHighlight) to High(FHighlight) do
  begin
    FHighlight[i] := TShape.Create(Self);
    FHighlight[i].Shape := stRectangle;
    FHighlight[i].Brush.Color := clHighlight;
    FHighlight[i].Pen.Style := psClear;
    FHighlight[i].Visible := false;
  end;
  FHighlightTimer := TTimer.Create(Self);
  FHighlightTimer.Enabled := false;
  FHighlightTimer.Interval := 2500;
  FHighlightTimer.OnTimer := @HighlightTimerTick;
  edSearch.OnKeyDown := @edSearchKeyDown;

  // Help strip typography; the texts come in AssignHelpTexts on show
  lHelpText.Font.Color := clGrayText;
  lHelpMore.Font.Color := clHighlight;
  lHelpMore.Font.Style := [fsUnderline];
  lHelpMore.Cursor := crHandPoint;
  Application.AddOnUserInputHandler(@AppUserInput);

  // The Display miniature previews these; umain seeds them from the live
  // labels in SetupUIElements. Created before ApplyCaptionsFromResources so
  // every later step can assume they exist.
  FFontVal := TFont.Create;
  FFontArrow := TFont.Create;
  FFontAgo := TFont.Create;
  FFontVal.Assign(pnDisplay.Font);
  FFontArrow.Assign(pnDisplay.Font);
  FFontAgo.Assign(pnDisplay.Font);

  // Multi User tab staging; persisted by CommitUserAccounts on dialog save
  FUserNicks := TStringList.Create;
  FUserColors := TStringList.Create;
  FUserErased := TStringList.Create;

  ApplyCaptionsFromResources;

  // Everything that changes what the previews show repaints them. The mode
  // radio and the ten pickers have no other handlers, so these are assigned
  // here rather than spent on .lfm plumbing — as are the Display miniature's
  // own events.
  pbDisplayPreview.OnPaint := @pbDisplayPreviewPaint;
  pbDisplayPreview.OnMouseDown := @pbDisplayPreviewMouseDown;
  pbDisplayPreview.ShowHint := true;
  // The Trend graph copy is view-only: same painter, no font-pick clicks.
  pbGraphPreview.OnPaint := @pbDisplayPreviewPaint;
  cbPreviewState.OnChange := @RefreshDotPreview;
  cbPreviewState.ShowHint := true;
  cbDotFresh.OnChange := @RefreshDotPreview;
  cbDotGaps.OnChange := @RefreshDotPreview;
  cbDotLine.OnChange := @cbDotLineChange;
  cbDotLineWidth.OnChange := @RefreshDotPreview;
  cbDotLineDots.OnChange := @RefreshDotPreview;
  cbPredictDots.OnChange := @RefreshDotPreview;
  rgDots.OnClick := @RefreshDotPreview;
  cl_ok_bg.OnColorChanged := @RefreshDotPreview;
  cl_hi_bg.OnColorChanged := @RefreshDotPreview;
  cl_lo_bg.OnColorChanged := @RefreshDotPreview;
  cl_ok_txt.OnColorChanged := @RefreshDotPreview;
  cl_hi_txt.OnColorChanged := @RefreshDotPreview;
  cl_lo_txt.OnColorChanged := @RefreshDotPreview;
  cl_hi_bg_cust.OnColorChanged := @RefreshDotPreview;
  cl_lo_bg_cust.OnColorChanged := @RefreshDotPreview;
  cl_hi_txt_cust.OnColorChanged := @RefreshDotPreview;
  cl_lo_txt_cust.OnColorChanged := @RefreshDotPreview;

  // Base app version + build date + widgetset + target CPU
  lVersion.Caption := TrndiVersionString;

  // Sidebar navigation: header typography, the tree itself, and the landing
  // page.
  lPageTitle.Font.Style := [fsBold];
  lPageTitle.Font.Size := 14;
  lPageDesc.Font.Color := clGrayText;
  BuildNavTree;
  SelectPage(tsCommon);
  {$ifdef X_MAC}
  self.width := self.width + (self.width div 9);
  {$endif}
  {$ifdef lclqt6}
  self.font.size := 10;
  {$endif}
  {$ifdef HAIKU}
  lSysWarnInfo.font.size := 9;
  {$endif}
  {$ifdef lclgtk2}
  self.font.size := 10;
  for wi := 0 to self.ComponentCount-1 do
    if (self.components[wi] is TEdit) or (self.components[wi] is TSpinEdit) then
    begin
      wc := self.components[wi] as TWinControl;
      wc.Font.Color := clBlack;
    end;

  {$endif}
  tnative := TrndiNative.Create;
  tnative.noFree := true;
  // Windows is deliberately excluded (behavioral, not a compile need since
  // setDarkMode is in the base contract): setDarkMode there only darkens the
  // DWM caption, and LCL/Win32 renders this dialog's buttons, check boxes,
  // group boxes and tab headers through uxtheme, where Color/Font.Color never
  // reach the painted text or glyph. A dark caption over a light body reads
  // as a bug, so Settings stays light on Windows until the whole dialog can
  // follow.
  {$ifndef X_WIN}
  if tnative.isDarkMode then
    tnative.setDarkMode;
  {$endif}

  // TTS voice enumeration (SAPI/Cocoa) is deferred to the Accessibility tab's
  // OnShow — it is too slow to run every time the dialog opens.

  // Initialize parameter labels for current backend selection
  cbSysChange(Self);

  {$IFNDEF TRNDIEXT}
  lExtName.Caption := RS_NO_EXTENSIONS;


  {$IF (DEFINED(WINDOWS) OR DEFINED(LINUX)) AND DEFINED(CPUAMD64)}
  lExtCopyright.Caption := RS_NO_EXTENSIONS_COPYRIGHT;
  {$ELSE}
  arch := {$I %FPCTARGETCPU%};
  os := {$I %FPCTARGETOS%};
  lExtCopyright.Caption := Format(RS_NO_EXTENSIONS_SYSTEM, [os, arch]);
  {$ENDIF}
  {$endif}

  {$ifdef X_WIN}
  cbTitleColor.Visible := false;
  {$endif}
  LayoutFooterButtons;

  // Initialize TTS controls
  cbTTSChange(Self);
end;

procedure TfConf.FormDestroy(Sender: TObject);
begin
  Application.RemoveOnUserInputHandler(@AppUserInput);
  tnative.Free;
  FExtPaths.Free;
  FFontVal.Free;
  FFontArrow.Free;
  FFontAgo.Free;
  FUserNicks.Free;
  FUserColors.Free;
  FUserErased.Free;
end;

{------------------------------------------------------------------------------
  PageOverflow
  ------------
  How far a tab's alTop stack runs past the room it has. The tabs are laid out
  by Align, not by anchors, so every row's height comes from the widgetset:
  Qt6 draws taller edits, buttons and radio rows than the design metrics, and
  those few pixels per row accumulate down the stack. Where a tab also carries
  alBottom children (General's update button and backend-warning strip), the
  overrun disappears behind them - alBottom is placed against the tab's bottom
  edge regardless of what alTop consumed, and it is declared later in the .lfm,
  so it paints on top.

  Only direct children are measured: this catches a stack outgrowing its page,
  not a control outgrowing a panel nested inside one.
 ------------------------------------------------------------------------------}
function TfConf.PageOverflow(APage: TTabSheet): integer;
var
  i: integer;
  c: TControl;
  stackBottom, bandTop: integer;
begin
  stackBottom := 0;
  // With no alBottom children the page's own bottom edge is the limit.
  bandTop := APage.ClientHeight;
  for i := 0 to APage.ControlCount - 1 do
  begin
    c := APage.Controls[i];
    if not c.Visible then
      Continue;
    case c.Align of
    alTop:
      stackBottom := Max(stackBottom, c.Top + c.Height + c.BorderSpacing.Bottom);
    alBottom:
      bandTop := Min(bandTop, c.Top - c.BorderSpacing.Top);
    end;
  end;
  Result := stackBottom - bandTop;
end;

{------------------------------------------------------------------------------
  FormShow
  --------
  Grow the dialog by whatever its worst tab is short of. The .lfm is laid out
  against Windows metrics, so on other widgetsets - Qt6 most of all - the
  taller rows push the bottom of a stack out of sight; General's trend-window
  group was the visible casualty, its last row of radio buttons hidden behind
  the backend-warning strip.

  Measured rather than a per-widgetset constant, so it also covers a user
  running an unusually large system font. It has to run here and not in
  FormCreate: the pages have no useful geometry until the handle exists.
 ------------------------------------------------------------------------------}
procedure TfConf.FormShow(Sender: TObject);
var
  i, need, room, target: integer;
begin
  AssignHelpTexts;

  need := 0;
  for i := 0 to pcMain.PageCount - 1 do
    if pcMain.Pages[i].TabVisible then
      need := Max(need, PageOverflow(pcMain.Pages[i]));
  if need <= 0 then
    Exit;

  // Never grow past the screen: a dialog taller than the work area would hide
  // the very rows this is meant to reveal, and on a frameless (own title bar)
  // window there is no way to drag it back into view. The clamp only ever
  // caps the growth - a dialog that is already over the limit (own title bar
  // plus the button footer on a short screen) is left alone rather
  // than shrunk, which would clip a tab that fits today.
  target := Height + need;
  room := Screen.WorkAreaHeight;
  if room > 0 then
    target := Min(target, room - 40);
  if target > Height then
    Height := target;
end;

procedure TfConf.FormResize(Sender: TObject);
begin
  eAddr.Width := cbSys.Width;
  ePass.Width := cbSys.Width;
  bvExt.Width := cbSys.Width;
  eExt.Width := cbSys.Width;
end;

{------------------------------------------------------------------------------
  ApplyRangeBounds
  ----------------
  The custom range is a personal target inside the low/high limits, so its
  spin edits are bounded by fsLo/fsHi instead of by the raw unit maximum.
  Values that already sit outside that window - an older config, or the
  backend's "no personal range" sentinels - are pulled in by the LCL as soon
  as the bounds are applied (GetLimitedValue only clamps while min < max).

  fsLo/fsHi fire OnChange on every assignment, so this also runs from inside
  rbUnitClick's unit conversion - at a point where the limits have already
  been converted but the range fields have not. Clamping there would crush
  the range against the new (much smaller) mmol/L ceiling before it is itself
  converted, so the conversion holds the guard and re-applies the bounds once
  every field is in the same unit again.
 ------------------------------------------------------------------------------}
procedure TfConf.ApplyRangeBounds;
var
  loLimit, hiLimit: double;
begin
  if FRangeBoundsHeld > 0 then
    Exit;

  loLimit := fsLo.Value;
  hiLimit := fsHi.Value;

  // Limits that make no sense (mid-typing, or lo above hi) would clamp the
  // range to garbage - leave the fields alone until they settle.
  if hiLimit <= loLimit then
    Exit;

  // Ceiling before floor, so the fields never see min > max in passing.
  fsLoRange.MaxValue := hiLimit;
  fsHiRange.MaxValue := hiLimit;
  fsLoRange.MinValue := loLimit;
  fsHiRange.MinValue := loLimit;

  // The range's own ends must stay ordered too.
  if fsLoRange.Value > fsHiRange.Value then
    fsHiRange.Value := fsLoRange.Value;
end;

{------------------------------------------------------------------------------
  fsLo/fsHi/fsLoRange/fsHiRange EditingDone
  -----------------------------------------
  Keep each pair ordered once the user leaves the field: the field just edited
  wins and pushes the other end along. This runs on OnEditingDone rather than
  OnChange because OnChange fires per keystroke - pushing on a half-typed "1"
  on the way to "100" would wipe out the other end.

  The limit pair matters beyond its own correctness: ApplyRangeBounds bows out
  while lo >= hi, so an inverted limit pair would leave the custom range
  unbounded as well.
 ------------------------------------------------------------------------------}
procedure TfConf.fsLoEditingDone(Sender: TObject);
begin
  if fsLo.Value > fsHi.Value then
    fsHi.Value := fsLo.Value;
  ApplyRangeBounds;
end;

procedure TfConf.fsHiEditingDone(Sender: TObject);
begin
  if fsHi.Value < fsLo.Value then
    fsLo.Value := fsHi.Value;
  ApplyRangeBounds;
end;

procedure TfConf.fsLoRangeEditingDone(Sender: TObject);
begin
  if fsLoRange.Value > fsHiRange.Value then
    fsHiRange.Value := fsLoRange.Value;
end;

procedure TfConf.fsHiRangeEditingDone(Sender: TObject);
begin
  if fsHiRange.Value < fsLoRange.Value then
    fsLoRange.Value := fsHiRange.Value;
end;

procedure TfConf.fsHi1Change(Sender: TObject);
begin
  fsHi.Value := fsHi1.Value;
end;

procedure TfConf.fsHiChange(Sender: TObject);
begin
  fsHi1.DecimalPlaces := fsHi.DecimalPlaces;
  fsHi1.Value := fsHi.Value;
  ApplyRangeBounds;
end;

procedure TfConf.fsLo1Change(Sender: TObject);
begin
  fsLo.Value := fsLo1.Value;
end;

procedure TfConf.fsLoChange(Sender: TObject);
begin
  fsLo1.DecimalPlaces := fsLo.DecimalPlaces;
  fsLo1.Value := fsLo.Value;
  ApplyRangeBounds;
end;

procedure TfConf.Label12Click(Sender: TObject);
begin

end;

procedure TfConf.lLicenseClick(Sender: TObject);
const
  txt ={$ifndef HAIKU}'<img src="https://trndi.app/doc/img/trndi-logo.png" width="96" height="96">' + sHTMLLineBreak +{$endif}
    '<b>Trndi - CGM viewer</b>' + sHTMLLineBreak +
    '<i>A re-imagination of TrayTrend by Björn Lindh</i>' + sHTMLLineBreak +
    'Copyright (C) 2017-2026 Björn Lindh' + sHTMLLineBreak + sHTMLLineBreak +
    'This program is free software: you can redistribute it and/or modify it' + sHTMLLineBreak +
    'under the terms of the GNU General Public License version 3 as published' + sHTMLLineBreak +
    'by the Free Software Foundation.' + sHTMLLineBreak +
    'For more information, refer to the accompanying license file or visit:' + sHTMLLineBreak +
    'https://www.gnu.org/licenses/gpl-3.0' + sHTMLLineBreak +
    'Trndi is hobby project, verify all data with an officially approved' + sHTMLLineBreak +
    'medical app before acting on any shown data!' + sHTMLLineBreak +
    'This app is NOT a medical device and is NOT intended for:' + sHTMLLineBreak +
    '- Medical diagnosis, treatment, or prevention'#10 + '- Making medical decisions' + sHTMLLineBreak +
    '- Replacing your CGM app or medical devices'#10 + '- Emergency medical situations' + sHTMLLineBreak + sHTMLLineBreak +
    '<b>### IMPORTANT WARNINGS ###</b>' + sHTMLLineBreak +
    '<ul>'+
    '<li>Data displayed may be inaccurate, delayed, or unavailable</li>' +
    '<li> Always verify readings with your official CGM device</li>' +
    '<li> Never make medical decisions based solely on this app</li>' +
    '<li> Consult healthcare professionals for medical advice</li>'+
    '</ul>' + sHTMLLineBreak +
    '<b>### BY USING THIS APP, YOU ACKNOWLEDGE THAT ###</b>' + sHTMLLineBreak +
    '- The developers assume NO LIABILITY for any harm, injury, or damages' + sHTMLLineBreak +
    '- You use this app entirely at your own risk' + sHTMLLineBreak +
    '- This app may contain bugs or errors that could display incorrect data' + sHTMLLineBreak + sHTMLLineBreak +
    '<b><i>- IF YOU DO NOT AGREE WITH THESE TERMS, DO NOT USE THIS APP. -</i></b>'
    {$ifdef TrndiExt}
    // The extension engine links quickjs-ng, whose MIT license requires its
    // copyright and permission notice to accompany every copy. No-ext builds
    // don't ship the library, so the notice is omitted there.
    + sHTMLLineBreak + sHTMLLineBreak +
    '<b>### THIRD-PARTY SOFTWARE ###</b>' + sHTMLLineBreak +
    'The extension engine includes quickjs-ng, used under the MIT license:' + sHTMLLineBreak + sHTMLLineBreak +
    'The MIT License (MIT)' + sHTMLLineBreak + sHTMLLineBreak +
    'Copyright (c) 2017-2026 Fabrice Bellard' + sHTMLLineBreak +
    'Copyright (c) 2017-2024 Charlie Gordon' + sHTMLLineBreak +
    'Copyright (c) 2023-2026 Ben Noordhuis' + sHTMLLineBreak +
    'Copyright (c) 2023-2026 Saúl Ibarra Corretgé' + sHTMLLineBreak + sHTMLLineBreak +
    'Permission is hereby granted, free of charge, to any person obtaining a copy ' +
    'of this software and associated documentation files (the "Software"), to deal ' +
    'in the Software without restriction, including without limitation the rights ' +
    'to use, copy, modify, merge, publish, distribute, sublicense, and/or sell ' +
    'copies of the Software, and to permit persons to whom the Software is ' +
    'furnished to do so, subject to the following conditions:' + sHTMLLineBreak + sHTMLLineBreak +
    'The above copyright notice and this permission notice shall be included in ' +
    'all copies or substantial portions of the Software.' + sHTMLLineBreak + sHTMLLineBreak +
    'THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR ' +
    'IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, ' +
    'FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL ' +
    'THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER ' +
    'LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, ' +
    'OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN ' +
    'THE SOFTWARE.' + sHTMLLineBreak + sHTMLLineBreak +
    'Other bundled components are listed in THIRD-PARTY.md.'
    {$endif};
begin
  if SlickeMsg(sdsAuto, 'License', txt,
    [[mbOK, mbSlickeRead], [mbSlickeRead, mbOK]], uxmtOK, uxscHuge) <> mrOk then
    OpenURL('https://github.com/slicke/trndi/blob/main/LICENSE.md');
end;

procedure TfConf.lSysWarnInfoClick(Sender: TObject);
begin
  case cbSys.Text of
  API_DEX_USA, API_DEX_EU,
  API_DEX_NEW_USA, API_DEX_NEW_EU, API_DEX_NEW_JP, API_TANDEM_USA, API_TANDEM_EU:
    pcMain.ActivePage := tsCustom;
  end;
end;

procedure TfConf.PickDisplayFont(target: TFont; const title, sample: string);
var
  f: TFont;
  mr: TModalResult;
begin
  f := slicke.ux.alert.SlickeFontPicker(sdsAuto, RS_SELECT_FONT, RS_SELECT_FONT,
    title, target, sample, mr);
  try
    if mr = mrOK then
      target.Assign(f);
  finally
    f.Free;
  end;
  RefreshDotPreview(nil);
end;

// Shared by the Display and Trend graph miniatures; only the Display one is
// clickable, so the font-picking zones are captured from that paint alone.
procedure TfConf.pbDisplayPreviewPaint(Sender: TObject);
var
  data: TDisplayPreviewData;
  pb: TPaintBox;
  zones: TDisplayPreviewZones;
begin
  if not Assigned(FOnDisplayPreview) then
    Exit;
  pb := Sender as TPaintBox;
  data.ValFont := FFontVal.Name;
  data.ArrowFont := FFontArrow.Name;
  data.AgoFont := FFontAgo.Name;
  data.State := Max(0, cbPreviewState.ItemIndex);
  data.FreshRing := cbDotFresh.Checked;
  data.GapRing := cbDotGaps.Checked;
  data.TrendLine := cbDotLine.Checked;
  data.LineWidth := cbDotLineWidth.ItemIndex + 1;
  data.LineDots := Max(0, cbDotLineDots.ItemIndex);
  data.PredictDots := cbPredictions.Checked and cbPredictDots.Checked;
  data.DecimalSep := edCommaSep.Text;
  FOnDisplayPreview(pb.Canvas,
    Rect(0, 0, pb.Width, pb.Height),
    rgDots.ItemIndex, ThemeFromPickers, data, zones);
  if pb = pbDisplayPreview then
    FPreviewZones := zones;
end;

// The miniature doubles as the font picker surface, like the labels it
// replaced: the reading, arrow and "ago" text each open their own picker.
procedure TfConf.pbDisplayPreviewMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: integer);
var
  p: TPoint;
begin
  if Button <> mbLeft then
    Exit;
  p := Point(X, Y);
  if PtInRect(FPreviewZones.AgoRect, p) then
    PickDisplayFont(FFontAgo, RS_SELECT_FONT_TIME, '10 min')
  else
  if PtInRect(FPreviewZones.ArrowRect, p) then
    PickDisplayFont(FFontArrow, RS_SELECT_FONT_ARROW, '→')
  else
  if PtInRect(FPreviewZones.ValRect, p) then
    PickDisplayFont(FFontVal, RS_SELECT_FONT_READING, '123');
end;

procedure TfConf.pcColorsChange(Sender: TObject);
begin

end;

procedure TfConf.pcMainChange(Sender: TObject);
begin

end;

procedure TfConf.rbUnitClick(Sender: TObject);
function RoundMMOL(const v: double): double;
  begin
    Result := round(v * TrndiAPI.toMMOL * 10) / 10;
  end;
begin
  // Drop the range floors set by ApplyRangeBounds: they are still expressed in
  // the old unit and would clamp the values being converted below (a 70 mg/dL
  // floor against a 3.9 mmol/L value). They are re-applied at the end.
  fsLoRange.MinValue := 0;
  fsHiRange.MinValue := 0;

  // ...and keep fsLo/fsHi's OnChange from putting them straight back while
  // the fields are half converted.
  Inc(FRangeBoundsHeld);
  try

  if (Sender is TForm) or (rbUnit.ItemIndex = 0) then
  begin
    fsHi.DecimalPlaces := 1;
    fsLo.DecimalPlaces := 1;
    fsHiRange.DecimalPlaces := 1;
    fsLoRange.DecimalPlaces := 1;

    fsHi.Value := RoundMMOL(fsHi.Value);
    fsLo.Value := RoundMMOL(fsLo.Value);
    fsLoRange.Value := RoundMMOL(fsLoRange.Value);
    fsHiRange.Value := RoundMMOL(fsHiRange.Value);

    // Set max after, as mmol will be lower
    fsHi.MaxValue := 33.3;
    fsLo.MaxValue := 33.3;
    fsHiRange.MaxValue := 33.3;
    fsLoRange.MaxValue := 33.3;

    fsAlertHystHi.DecimalPlaces  := 1;
    fsAlertHystLo.DecimalPlaces  := 1;
    fsAlertHystUrg.DecimalPlaces := 1;
    fsAlertHystHi.Increment      := 0.1;
    fsAlertHystLo.Increment      := 0.1;
    fsAlertHystUrg.Increment     := 0.1;
    fsAlertHystHi.Value          := RoundMMOL(fsAlertHystHi.Value);
    fsAlertHystLo.Value          := RoundMMOL(fsAlertHystLo.Value);
    fsAlertHystUrg.Value         := RoundMMOL(fsAlertHystUrg.Value);
    fsAlertHystHi.MaxValue       := 2.8;
    fsAlertHystLo.MaxValue       := 2.8;
    fsAlertHystUrg.MaxValue      := 2.8;
    lAlertHystRow.Caption        := RS_ALERT_HYSTERESIS_MMOL;

    rbPredictShortShowValue.Caption := StringReplace(rbPredictShortShowValue.Caption, '100', '5.5', [rfReplaceAll]);
  end
  else
  begin
    // Se the max first as mgdl will be higher
    fsHi.MaxValue := 600;
    fsLo.MaxValue := 600;
    fsHiRange.MaxValue := 600;
    fsLoRange.MaxValue := 600;

    fsHi.Value := round(fsHi.Value * TrndiAPI.toMgdl);
    fsLo.Value := round(fsLo.Value * TrndiAPI.toMgdl);
    fsHiRange.Value := round(fsHiRange.Value * TrndiAPI.toMgdl);
    fsLoRange.Value := round(fsLoRange.Value * TrndiAPI.toMgdl);
    fsHi.DecimalPlaces := 0;
    fsLo.DecimalPlaces := 0;
    fsHiRange.DecimalPlaces := 0;
    fsLoRange.DecimalPlaces := 0;

    fsAlertHystHi.MaxValue       := 50;
    fsAlertHystLo.MaxValue       := 50;
    fsAlertHystUrg.MaxValue      := 50;
    fsAlertHystHi.Value          := round(fsAlertHystHi.Value * TrndiAPI.toMgdl);
    fsAlertHystLo.Value          := round(fsAlertHystLo.Value * TrndiAPI.toMgdl);
    fsAlertHystUrg.Value         := round(fsAlertHystUrg.Value * TrndiAPI.toMgdl);
    fsAlertHystHi.DecimalPlaces  := 0;
    fsAlertHystLo.DecimalPlaces  := 0;
    fsAlertHystUrg.DecimalPlaces := 0;
    fsAlertHystHi.Increment      := 1;
    fsAlertHystLo.Increment      := 1;
    fsAlertHystUrg.Increment     := 1;
    lAlertHystRow.Caption        := RS_ALERT_HYSTERESIS_MGDL;

    rbPredictShortShowValue.Caption := StringReplace(rbPredictShortShowValue.Caption, '5.5', '100', [rfReplaceAll]);
  end;

  finally
    Dec(FRangeBoundsHeld);
  end;

  ApplyRangeBounds;
end;

procedure TfConf.spTHRESHOLD1Change(Sender: TObject);
begin
  spTHRESHOLD.Value := spTHRESHOLD1.value;
end;

procedure TfConf.spTHRESHOLDChange(Sender: TObject);
begin
  if spTHRESHOLD.Value > 30 then
  begin
    spTHRESHOLD.Value := 30;
    ShowMessage(RS_Saftey_Hi);
  end
  else
  if spTHRESHOLD.Value < 6 then
  begin
    spTHRESHOLD.Value := 6;
    ShowMessage(RS_Saftey_Low);
  end;

  spTHRESHOLD1.Value := spTHRESHOLD.value;
end;

procedure TfConf.tbAdvancedChange(Sender: TObject);
begin

end;

procedure TfConf.ToggleBox1Change(Sender: TObject);
begin

end;

procedure TfConf.tsCommonShow(Sender: TObject);
begin
  fsHi1.Enabled := fsHi.Enabled;
  fsLo1.Enabled := fsLo.Enabled;
end;

procedure TfConf.LoadProxySettingsIntoUI;
var
  hostV: string;
begin
  if tnative = nil then
    Exit;

  FProxyLoading := true;
  try
    hostV := tnative.GetSetting('proxy.host', '', true);
    edProxyHost.Text := hostV;
    edProxyPort.Text := tnative.GetSetting('proxy.port', '', true);
    edProxyUser.Text := tnative.GetSetting('proxy.user', '', true);
    edProxyPass.Text := tnative.GetSetting('proxy.pass', '', true);

    if (Trim(hostV) <> '') and (Trim(edProxyPort.Text) = '') then
      edProxyPort.Text := '8080';
  finally
    FProxyLoading := false;
  end;
end;

procedure TfConf.SaveProxySettingsFromUI;
var
  hostV, portV, userV, passV: string;
begin
  if tnative = nil then
    Exit;

  hostV := Trim(edProxyHost.Text);
  portV := Trim(edProxyPort.Text);
  userV := Trim(edProxyUser.Text);
  passV := edProxyPass.Text;

  // Persist proxy settings globally (not per-user)
  tnative.SetSetting('proxy.host', hostV, true);
  if hostV = '' then
  begin
    // Clear auxiliary fields when proxy is disabled
    tnative.SetSetting('proxy.port', '', true);
    tnative.SetSetting('proxy.user', '', true);
    tnative.SetSetting('proxy.pass', '', true);
    Exit;
  end;

  tnative.SetSetting('proxy.port', portV, true);
  tnative.SetSetting('proxy.user', userV, true);
  tnative.SetSetting('proxy.pass', passV, true);
end;

procedure TfConf.ProxyEditChange(Sender: TObject);
begin
  // FSettingsLoading covers umain filling the dialog, FProxyLoading our own
  // tab load. Either way the edit is being assigned, not typed in, so writing
  // it back would only risk overwriting the stored proxy with a placeholder.
  if FProxyLoading or FSettingsLoading then
    Exit;
  SaveProxySettingsFromUI;
end;

procedure TfConf.tsProxyShow(Sender: TObject);
begin
  {$ifdef X_MAC}
  gbNetwork.Enabled := false;
  {$endif}

  LoadProxySettingsIntoUI;
end;

procedure TfConf.bTestProxyClick(Sender: TObject);
const
  TEST_URL_HTTP = 'http://example.com/';
  TEST_URL_HTTPS = 'https://example.com/';
var
  hostV, portV, userV, passV: string;
  resp: string;
  okHttp: boolean;
  okHttps: boolean;
  respHttp: string;
  respHttps: string;
begin
  hostV := Trim(edProxyHost.Text);
  portV := Trim(edProxyPort.Text);
  userV := Trim(edProxyUser.Text);
  passV := edProxyPass.Text;

  if hostV = '' then
  begin
    SlickeMessage('Proxy', RS_EMPTY_PROXY, uxmtInformation);
    Exit;
  end;

  respHttp := '';
  respHttps := '';
  okHttp := TrndiNative.TestProxyURL(TEST_URL_HTTP, hostV, portV, userV, passV, respHttp);
  okHttps := TrndiNative.TestProxyURL(TEST_URL_HTTPS, hostV, portV, userV, passV, respHttps);

  if okHttp and okHttps then
    ShowMessage(RS_TEST_SUCCESS)
  else
  if okHttp and (not okHttps) then
    SlickeMessage('Proxy',
      'HTTP via proxy works, but HTTPS via proxy failed. Trndi uses HTTPS endpoints, so this proxy configuration will not work for normal operation.' +
      LineEnding + LineEnding + respHttps,
      uxmtWarning)
  else
  begin
    ShowMessage(RS_TEST_FAIL);
    if ssShift in getKeyShiftState then
    begin
      resp := 'HTTP test (' + TEST_URL_HTTP + '): ' + IfThen(okHttp, 'OK', 'FAIL') + LineEnding + respHttp + LineEnding + LineEnding +
        'HTTPS test (' + TEST_URL_HTTPS + '): ' + IfThen(okHttps, 'OK', 'FAIL') + LineEnding + respHttps;
      ShowMessage(resp);
    end;
  end;
end;

procedure TfConf.tsSystemShow(Sender: TObject);
begin
  pnSysInfo.Hide;
  lWaitSys.Show;
  tsSystem.Update;
  Application.ProcessMessages;

  cbNotice.Checked := TrndiNative.isNotificationSystemAvailable;
  cbAutoStart.Enabled := TrndiNative.AutoStartAvailable;
  if cbAutoStart.Enabled then
    cbAutoStart.Checked := TrndiNative.GetAutoStart
  else
    cbAutoStart.Checked := false;
  lWaitSys.Visible := false;
  lProblematic.Visible := false;
  if IsProblematicWM then
    if not IsSemiProblematicWM then
      lProblematic.Visible := true;

  pnSysInfo.Show;
end;

end.
