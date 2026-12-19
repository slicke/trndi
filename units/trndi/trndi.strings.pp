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
(* MODIFICATION NOTICE (2026-08-27): Added RS_UNHANDLED_ERROR and
   RS_UNHANDLED_ERROR_DESC for the unhandled-exception dialog shown by
   TfBG.AppExceptionHandler. *)

(* MODIFICATION NOTICE (2026-09-18): Added RS_ALERT_SNOOZE_URGENT_CAP for the
   snooze confirmation, which used to claim the full pause for urgent low. *)

(* MODIFICATION NOTICE (2026-09-27): Added RS_STATUS_ITEM_SHOW,
   RS_STATUS_ITEM_HIDE, RS_STATUS_ITEM_QUIT and RS_STATUS_ITEM_HIDDEN for the
   macOS menu-bar status item's menu. *)

(* MODIFICATION NOTICE (2026-10-07): Added RS_WEBAPI_TITLE, RS_WEBAPI_PORT_MOVED
   and RS_WEBAPI_NO_PORT for the notices the web server's port fallback gives. *)
(* MODIFICATION NOTICE (2026-12-19): Added RS_EXT_UNASKED_TITLE and
   RS_EXT_UNASKED_TEXT for what an extension uses that its @perms leaves out. *)
unit trndi.strings;

interface

resourcestring
  // Menu items
RS_REFRESH = '⟳ Updated: <b>%s</b> <i>(Next update: %s)</i>';
RS_REFRESH_PLAIN = '⟳ Updated: %s (Next update: %s)';
RS_LIMIT_EXPLAIN_TITLE = 'Limit Explanation';
RS_LIMIT_EXPLAIN_TEXT = 'Hi = When BG is considered high'#10 +
  'Lo = When BG is considered low'#10#10 +
  'Ranges: Defines "desirable" levels within normal. Not supported by all backends';
RS_HI_LEVEL = 'Hi > %.1f';
RS_LO_LEVEL = 'Lo < %.1f';
RS_RANGE_HI = 'Range Hi > %.1f';
RS_RANGE_LO = 'Range Lo < %.1f';
RS_RANGE_HI_UNSUPPORTED = 'Hi range not supported by API';
RS_RANGE_LO_UNSUPPORTED = 'Lo range not supported by API';

  // Error messages
RS_UNHANDLED_ERROR = 'Trndi hit an unexpected error';
RS_UNHANDLED_ERROR_DESC = 'The app keeps running, but what''s on screen may lag behind until the next reading arrives. The details below are useful in a bug report.';
RS_SETUP = 'Setup';
RS_NO_BACKEND = 'No readings received.'+sLineBreak+sLineBreak+'Has your CGM synced recently? '+sLineBreak+'Is the remote server working?';
RS_LAST_RECIEVE = 'Last reading was %s (%s)';
RS_DAYS_AGO = '%d days ago';
RS_LAST_RECIEVE_NO = 'There''s no last reading to show';
RS_LAST_RECIEVE_AGE = 'Threshold: %d minutes';
RS_NO_NEW_READINGS = 'The server answered, but has nothing newer than %s.'+sLineBreak+sLineBreak+'Is your phone or receiver uploading?'+sLineBreak+'Is the sensor warming up or out of range?';

  // Stale-data status card (shown instead of the reading when data is outdated)
RS_STALE_WAITING = 'Waiting for data';
RS_STALE_NO_DATA = 'No data for %s';
RS_STALE_LOST = 'Connection lost — %s';
RS_STALE_AGE_MIN = '%d min';
RS_STALE_AGE_HOUR = '%d h %d min';
RS_STALE_AGE_HOUR_ONLY = '%d h';
RS_STALE_AGE_DAY = '%d d %d h';
RS_STALE_LAST_AT = 'Last %s at %s';
RS_STALE_LAST_AT_DAY = 'Last %s at %s, %s';
RS_STALE_RETRY_IN = 'Retrying in %d s';
RS_STALE_RETRY_NOW = 'Retrying now…';
  // Boot-time connect failure that looks transient (network down, DNS, timeout)
RS_BOOT_UNREACHABLE = 'Can''t reach the server';
RS_BOOT_RETRY_EXTRA = 'Trndi keeps trying on its own. If the address or login is wrong, open Settings.';

RS_MISSING_LABEL = 'Label %s is missing!';
RS_MULTIPLE_ACCOUNTS = 'Trndi found multiple accounts. Please choose one for this instance';
RS_USER_CAPTION = '[%s] %s';
RS_UNKNOWN_TIME = 'Loading';
RS_NO_INTERNET = 'Your internet connection is not working, Trndi cannot fetch readings!';
RS_BACKEND_GONE_BOOT = 'Trndi is set up to use the "%s" data source/backend, which this version does not have.'+sLineBreak+sLineBreak+'Open Settings and pick a data source. Your other settings are kept.';
RS_BACKEND_DEBUG_GONE_BOOT = 'Trndi is set up to use the debug data source "%s", which only exists in test builds.'+sLineBreak+sLineBreak+'Open Settings and pick a real data source. Your other settings are kept.';
RS_DNS_INTERNET_OK = 'Your internet connection is working!';
  // Range messages
RS_RANGE_EXPLANATION = 'In addition to high and low levels, you have set a personal range within "OK". You are now %s that range';
RS_OVER = 'over';
RS_UNDER = 'under';
RS_HIGH = 'HIGH';
RS_LOW = 'LOW';
RS_OFF_HI = 'Over range';
RS_OFF_LO = 'Under range';
RS_RANGE_COLOR = 'The entire window will now change color when out of range, instead of just displaying a colored notification in the top. Applies after the next sync.';
RS_TIR_COUNTED = 'Rows in bold count as in range.';
RS_TIR_READINGS = 'Readings';
RS_TIR_SPAN = 'in range over the last %s';
RS_TIR_TITLE = 'Time in range';
RS_DIFF = 'This is the change from the latest reading';

  // Hover hints and click notices on the main window (inc/umain_init.inc, inc/umain_menu.inc)
RS_HINT_AGO = 'Time since the last reading. Click for sensor and device details.';
RS_HINT_AGO_OVERDUE = 'A new reading is overdue. Click for sensor and device details.';
RS_HINT_TIR = 'Time in range over the last %s. Click for your limits.';
RS_HINT_PREDICT = 'Forecast based on the recent trend. Click to learn more.';
RS_PREDICT_NOTICE = 'Forecast for the next 5, 10 and 15 minutes, extrapolated from the recent trend. It is an estimate, not a measurement.';
RS_HINT_OFF_RANGE = 'Outside your personal target range. Click for details.';
RS_HINT_MULTIUSER = 'The account this window shows. Click for details.';
RS_TREND_WINDOW_NOTICE = 'Trend: %d readings · %s';

  // Summary report (inc/umain_report.inc)
RS_REPORT_TITLE = 'Glucose summary';
RS_REPORT_NODATA = 'There are no readings loaded to summarise yet.';
RS_REPORT_PERIOD = '%s to %s (%s)';
RS_REPORT_SAMPLES = '%d readings, roughly %s apart, covering %.0f%% of the period';
RS_REPORT_SPAN_HM = '%d h %d min';
RS_REPORT_SPAN_M = '%d min';
RS_REPORT_SHAPE = 'Shape of the period';
RS_REPORT_DISTRIBUTION = 'Where the readings fell';
RS_REPORT_BAND_LOW = 'Low, under %s';
RS_REPORT_BAND_UNDER = 'Under range, %s-%s';
RS_REPORT_BAND_IN = 'In range, %s-%s';
RS_REPORT_BAND_OVER = 'Over range, %s-%s';
RS_REPORT_BAND_HIGH = 'High, over %s';
RS_REPORT_NUMBERS = 'Numbers';
RS_REPORT_MEAN = 'Average';
RS_REPORT_MEDIAN = 'Median';
RS_REPORT_SD = 'Spread (standard deviation)';
RS_REPORT_CV = 'Variability (CV)';
RS_REPORT_GMI = 'Glucose Management Indicator';
RS_REPORT_GMI_VALUE = '%.1f%% (%.0f mmol/mol)';
RS_REPORT_LOWEST = 'Lowest reading';
RS_REPORT_HIGHEST = 'Highest reading';
RS_REPORT_AT = '%s at %s';
RS_REPORT_EXCURSIONS = 'Excursions';
RS_REPORT_EXCURSIONS_VALUE = '%d low, %d high (runs of %d or more readings past the limit)';
RS_REPORT_GAP = 'Longest gap';
RS_REPORT_GAP_VALUE = '%d min, from %s';
RS_REPORT_GAP_NONE = 'none beyond the usual spacing';
RS_REPORT_FOOTER = 'These are plain statistics over the readings Trndi happens to hold. They are not a medical assessment, the indicator above is not a laboratory A1c, and nothing here should be acted on without your official device and your care team.';
RS_REPORT_SAVE = 'Save...';
RS_REPORT_SAVE_TITLE = 'Save summary';
RS_REPORT_SAVE_FILTER = 'Text file|*.txt|All files|*.*';
RS_REPORT_SAVE_OK = 'Summary saved to %s';
RS_REPORT_SAVE_ERROR = 'The summary could not be saved: %s';

RS_SPEAK_HIGH = 'High';
RS_SPEAK_LOW = 'Low';
RS_SPEAK_GOOD = 'Good';
RS_SPEAK_GHIGH = 'Going high';
RS_SPEAK_GLOW = 'Going low';

RS_NO_BOOT_READING = 'No recent data available!';

RS_SERVICE_SYSINFO = '%s (%s)'#10'%s'#10'Default Separator: %s';
RS_SERVICE_ADJUST = 'Adjust: %.2f / Scale: %.2fx';
RS_SERVICE_DOT_ADJUST = 'Dot Adjustment';
RS_SERVICE_DOT_ADJUST_ADD = 'Add dot adjustment';
RS_SERVICE_DOT_ADJUST_DESC = 'You can enter plus or minus. Plus = down. 0 = neutral';

RS_SERVICE_BASAL_SINGLE = 'Basal: %s';
RS_SERVICE_BASAL_COMMANDED = 'Commanded: %s';
RS_SERVICE_BASAL_PROGRAMMED = 'Programmed: %s';
RS_SERVICE_BASAL_RATE = '%s U/hr';
RS_SERVICE_BASAL_NONE = 'not reported';
RS_SERVICE_BASAL_AGE = 'Recorded %s (%d min ago)';
RS_SERVICE_BASAL_SOURCE = 'Source: %s';

RS_SERVICE_PREDICT_UNABLE = 'Unable to predict: %s';
RS_SERVICE_PREDICTIONS = 'Predictions:';
RS_SERVICE_PREDICT_POINT = 'Reading %d: %.1f %s at %s';

RS_PREDICT_AMOUNT_CAPTION = 'Force predictions';
RS_PREDICT_AMOUNT_TITLE = 'Force a prediction';
RS_PREDICT_AMOUNT_DESC = 'Enter the amount of readings to predict (1-20)';

// Time messages
RS_LATEST_READING = 'Latest Reading: Value = %.2f, Date = %s';

RS_RESTART_APPLY = 'Trndi must be restarted for settings to take effect';
RS_QUIT_CAPTION =  'Exit Trndi?';
RS_QUIT_MINIMIZE_TITLE = 'Quit or Minimize?';
RS_QUIT_MINIMIZE = 'Would you like to minimize to the Dock, or close Trndi?';
RS_QUIT_MINIMIZE_WIN = 'Would you like Trndi to to hide in the Taskbar, or close?';
RS_QUIT_MSG = 'Quit the app?';
RS_LAST_UPDATE = '%d min';
RS_LAST_UPDATE_NOW = 'Now'; // Age badge when the reading is under a minute old
RS_COMPUTE_FAILED_AGO = 'Long ago';
RS_FORCE_QUIT_SETUP = 'Trndi will now shut down to apply settings, please re-start it manually!';

RS_LO_PREDICT = 'Low Predicted in %d minutes!';
RS_HI_PREDICT = 'High Predicted in %d minutes!';

RS_LO_PREDICT_SOON = 'Low Predicted soon!';
RS_HI_PREDICT_SOON = 'High Predicted soon!';

RS_WARN_BG_HI = 'High blood sugar! Currently: %s';
RS_WARN_BG_LO = 'Low blood sugar! Currently: %s';

RS_WARN_BG_HI_TITLE = 'Blood sugar high';
RS_WARN_BG_LO_TITLE = 'Blood sugar low';

RS_MULTIUSER_BOX = 'Trndi found multiple accounts. Please choose one for this instance, or continue with the default account';
RS_MULTIUSER_BOX_TITLE = 'User select';

RS_FONT_ERROR = 'You''re missing the standard font "%s". Trndi will work as intended, but some icons may be missing and/or distorted!';
RS_TRNDI_GIHUB = 'Trndi on GitHub';

RS_MENU_SETTINGS = 'Settings';
RS_MENU_FORCE = 'Force update';
RS_MENU_HELP = 'Help';
RS_MENU_NAME = 'Glucose';

RS_RHISTORY = 'Reading history';
RS_RH_TITLE = 'Historical readings';
RS_RH_INFO = 'These are the messages currently held in Trndi''s log';
RS_RH_READING = 'Reading';
RS_RH_TIME = 'Time';
RS_RH_UNKNOWN = 'Unknown';

RS_HISTORY_ITEM = '» Selected Reading: %s'+sLineBreak+'Δ Difference: %s'+sLineBreak+'↔ Trend: %s'+sLineBreak+'📻 RSSI: %s'+sLineBreak+'〰️ Noise: %s'+sLineBreak+'ℹ Source: %s'+sLineBreak+'💻 Device: %s';

RS_PREDICTIONS_UNAVAILABLE = 'Predictions unavailable';
RS_PREDICTIONS_STABLE = 'No change predicted →';
RS_PREDICT_HEADER = '+%d min'; // Countdown header over each forecast cell
RS_TIR_CAPTION = 'in range'; // Muted caption before the time-in-range percentage
RS_TIR_MEAN_CAPTION = 'avg'; // Muted caption before the mean shown with it
RS_TIR_SPLIT = '↓%d%%  ↑%d%%'; // Hover caption under the time-in-range percentage: share below, share above
RS_AGO_TIME_CAPTION = 'last reading'; // Muted caption under the reading time ("14:35")
RS_PREDICTION_CONFIDENCE = 'Prediction confidence: %.0f%%'+sLineBreak+sLineBreak+'This score shows how cleanly the recent readings fit the trend model. Low values mean the data was noisy or contained outliers, so the forecast is less reliable than usual.';

RS_CUSTOM_DOTS = 'Custom Size [%.2f]';
// Config box
RS_tpoCenter = 'Desktop Center';
RS_tpoBottomLeft = 'Bottom Left';
RS_tpoBottomRight = 'Bottom Right';
RS_tpoCustom = 'Last position';
RS_tpoTopRight = 'Top Right';
RS_noPlugins = 'Built Without Support';
RS_MULTINAME = 'Showing data for: "%s"';
RS_MULTINAME_NAMED = 'Showing data for: %s (username "%s")';
RS_MULTINAME_DEF = 'Showing the standard user';
RS_MULTINAME_DEF_NAMED = 'Showing %s (standard user)';

RS_SPLASH_LOADING = 'Loading Extension: ';
RS_SPLASH_LOADING_INIT  = 'Loading Extensions...';

RS_EXTFAILED = 'The following extension file returned an error while loading: %s';
RS_EXT_NONE_LOADED = 'No extensions are loaded';
RS_EXT_DUP_ID = 'The extension file "%s" was not loaded: apart from letter case, its name matches "%s", so both would share the same settings and permissions. Rename one of the files.';

RS_INIT_TRNDI = 'Starting Trndi...';
RS_INIT_MEDIA = 'Starting Media Backend...';
RS_INIT_FONTS = 'Processing fonts...';
RS_INIT_LINUX = 'Attempting to adjust Linux overrides...';
RS_INIT_MAC = 'Attempting to adjust macOS overrides...';
RS_INIT_UI = 'Initializing UI...';
RS_INIT_PROFILES = 'Processing user profiles...';
RS_INIT_LOCALE = 'Setting up locale settings...';
RS_INIT_LICENSE = 'Verifying license...';
RS_INIT_UNIT = 'Determining glucose unit...';
RS_INIT_INITIAL = 'Preparing initial setup...';
RS_INIT_API = 'Initializing API...';
RS_INIT_CONNECT = 'Attempting to connect...';
RS_INIT_UX = 'Initializing UX...';
RS_INIT_CUSTOM_OVERRIDES = 'Initializing custom overrides...';
RS_INIT_FETCH = 'Fetching first reading...';
RS_INIT_FIRST = 'Processing first reading...';
RS_INIT_CHROMA = 'Initializing Chroma...';

RS_CLEANUP = 'Shutting down the extension engine...';
RS_CLEANUP_WAIT = 'Please wait up to %d seconds...';

RS_RIGHT_CLICK = 'The settings dialog will now open, in the future please right-click the reading to open the menu.';

RS_NODATA_ERROR = 'No data, error(?):';
RS_NODATA_NONE = '<none>';

RS_SAFEMODE = 'Safe Mode Enabled';
RS_SAFEMODE_DESC = 'Trndi is running in <b>Safe Mode</b>!<ul><li>No start-up actions from extensions will run</li><li>You cannot use, and no actions will trigger from, extensions</li></ul><br>Extensions will load next run, unless you press <b>CTRL</b>!';

RS_API_NOTICE = 'Data source notice';
RS_WEBAPI_TITLE = 'Web API';
RS_WEBAPI_PORT_MOVED = 'Port %d is in use by another program, so Trndi''s web server started on port %d instead.';
RS_WEBAPI_NO_PORT = 'Trndi could not start its web server: there is no free port between %d and %d.';
RS_ATTENTION_MISSING = 'Outdated Readings!';
RS_ATTENTION_MISSING_DESC = 'Readings are not fresh, have your phone lost connection to the sensor?'+sLineBreak+'Changing sensors? Snooze alerts › Only outdated readings.';
RS_SENSOR_FAULT_SUSPECT = 'Sensor may be faulty: multiple abrupt reading jumps detected.';
RS_ATTENTION_RESERVOIR = 'Insulin running low';
RS_ATTENTION_RESERVOIR_DESC = 'About %s units of insulin left in the pump reservoir.';
RS_ATTENTION_PUMP_BATTERY = 'Pump battery low';
RS_ATTENTION_PUMP_BATTERY_DESC = 'The pump battery is down to about %d%%.';
RS_ATTENTION_SENSOR_EXPIRY = 'Sensor expiring';
RS_ATTENTION_SENSOR_EXPIRY_DESC = 'About %d hours of sensor life left.';
RS_ATTENTION_SENSOR_EXPIRY_DESC_ONE = 'Less than an hour of sensor life left.';
RS_ATTENTION_SENSOR_FAULT = 'Possible sensor fault';
RS_ATTENTION_SENSOR_FAULT_DESC = 'Trndi detected repeated large jumps between consecutive readings. Verify with your official CGM app/device.';
RS_ALERT_SNOOZE = 'Snooze alerts';
RS_ALERT_SNOOZE_ACTIVE = 'Snoozed until %s';
RS_ALERT_SNOOZE_FOR = 'Alerts snoozed for %d minutes';
RS_ALERT_SNOOZE_OFF = 'Alert snooze disabled';
RS_ALERT_SNOOZE_RESUME = 'Resume alerts';
RS_ALERT_SNOOZE_NOT_ACTIVE = 'Snooze is not active';
RS_ALERT_SNOOZE_URGENT_CAP = 'Urgent low alerts can only be snoozed briefly and resume at %s';
  // Per-kind snooze: one alert type paused on its own (sensor warm-up etc.)
RS_ALERT_SNOOZE_PARTIAL = 'Some alerts snoozed until %s';
RS_ALERT_SNOOZE_ONLY_MISSING = 'Only outdated readings';
RS_ALERT_SNOOZE_ONLY_HIGH = 'Only high';
RS_ALERT_SNOOZE_ONLY_LOW = 'Only low';
RS_ALERT_SNOOZE_KIND_UNTIL = '%s (until %s)';
RS_ALERT_SNOOZE_KIND_RESUME = 'Resume these alerts';
RS_ALERT_SNOOZE_KIND_DONE = '%s: snoozed until %s';
RS_ALERT_SNOOZE_KIND_OFF = '%s: alerts resumed';
RS_STALE_MISSING_MUTED = 'Outdated-readings alerts muted until %s';
RS_CONN_OK = 'OK';
RS_STATUS_ITEM_SHOW = 'Show Trndi';
RS_STATUS_ITEM_QUIT = 'Quit Trndi';
RS_STATUS_ITEM_HIDE = 'Hide from menu bar';
RS_STATUS_ITEM_HIDDEN = 'The reading is no longer shown in the menu bar.'+sLineBreak+sLineBreak+'You can turn it back on under Settings > Display > "Show reading in the menu bar".';
RS_CONN_RETRYING = 'Retrying';
RS_CONN_AUTH_EXPIRED = 'Auth expired';
RS_RELOGIN_TITLE = 'Log in again';
RS_RELOGIN_ASK = 'Log in again now? A browser window opens for the sign-in, and Trndi reconnects as soon as it is done.';
RS_CONN_RATE_LIMITED = 'Rate-limited';
RS_CONN_NO_NEW_DATA = 'No new data';
RS_CONN_CLICK_FOR_DETAILS = 'Click for details';
RS_CONN_NO_DETAILS = 'No connection details available yet.';
RS_CONN_DETAILS = 'Connection status: %s'+sLineBreak+sLineBreak+'Details:'+sLineBreak+'%s';
RS_CONN_OK_INFO = 'Connection is currently healthy. Detailed diagnostics will appear here if a connectivity issue occurs.';

// EXT
RS_EXT_ERR = 'Extension Error';
RS_EXT_MSG = 'Extension Message';
RS_EXT_CONFIRM = 'Extension Confirmation';
RS_EXT_EVENT = 'Extension Event';
RS_EXT_WARN = 'Extension Warning';
RS_EXT_FILE = 'File "%s" not found';

RS_EXT_USER_INFO = 'User Information';
RS_EXT_UNASKED_TITLE = '%s uses what it does not ask for';
RS_EXT_UNASKED_TEXT = '%s, which its @perms leaves out, so the code that uses it fails. Add it to @perms in %s, or check for it first with Trndi.permissions.has().';

RS_TYPE_ERR_CAPT = 'A data type differs from what was expected';
RS_TYPE_ERR_DESC = 'The extension was stopped';
RS_TYPE_ERROR_MSG = 'A data type was expected, but another was found';
RS_PROM_ERR_CAPT = 'The asynchronous function %s failed to complete';

RS_NO_TRACE      = 'No stack trace available';
RS_UNKNOWN_ERR   = 'Unknown error';
RS_STACK_ERR_MSG  = 'Error: %s '#13#10'Stack: %s %s';
RS_LOG_RECEIVE  = 'Output through console.log has been received';
RS_LOG_DESC      = 'Trndi has captured data sent to console.log in a JavaScript extension';
RS_LOG_DESC_FROM = 'Trndi has captured data sent to console.log in the "%s" extension';
RS_LOG_EMPTY_MSG  = '<No message provided>';
RS_LOG_POP_TITLE  = 'Console output';
RS_LOG_POP_CAPTION = 'Extension console';
RS_STACK_FAILED  = 'An error occurred, and the stacktrace could not be loaded. Showing backtrace.';
RS_DATA_TYPE_ERR  = 'Datatype %s was not expected, expected in function %s';
RS_DATA_TYPE_ERR_POS = 'Datatype %s was not expected, expected in function %s, parameter %d';
RS_DATA_TYOE_ERR_FUNC = 'Datatype "%s" was not expected, in function "%s". Expected "%s"';

RS_UX_RSSI = '📻 RSSI (Signal Strength): %d%%';
RS_UX_NOISE = '〰️ Noise: %d';
RS_UX_DEVICE = '💻 Device: %s';
RS_UX_SENSOR_EXPIRY = '⏱️ Sensor: %s';
RS_UX_SENSOR_LEFT_DH = 'about %dd %dh left';
RS_UX_SENSOR_LEFT_H = 'about %dh left';
RS_UX_SENSOR_LEFT_ONE = 'less than an hour left';
RS_UX_RESERVOIR = '💉 Reservoir: about %s U left';
RS_UX_RESERVOIR_PERCENT = '💉 Reservoir: about %d%% left';
RS_UX_PUMP_BATTERY = '🔋 Pump battery: %d%%';
RS_UX_TRANSMITTER_BATTERY = '📡 Transmitter battery: %d%%';
RS_UX_PUMP_SUSPENDED = '⏸️ Insulin delivery is suspended';
RS_UX_API = '⚙️ Trndi API Interface: %s';
RS_UX_LAST_READING = '🕑 Last reading: %s';
RS_UX_NEXT_UPDATE = '⟳ Next update: %s';
RS_UX_READING_INFO = 'Reading and device details';
RS_UX_SENSOR_STATE = '⚠️ Sensor status: %s';
RS_UX_SYSTEM_STATUS = '📋 System status: %s';

RS_REFRESH_PROMPT = 'Refresh?';
RS_FORCE_REFRESH = 'Forcefully refresh the reading?';
RS_FORCE_REFRESH_CACHED = 'Last update was %d seconds ago. Wait %d more seconds for fresh data, or force refresh now?';
RS_FORCE_REFRESH_DETAIL = 'Force refresh will bypass the cache and make an immediate API call. Waiting allows the system to use cached data efficiently.';

RS_UX_ANNOUNCE_ON = 'Announcing readings aloud';
RS_UX_ANNOUNCE_OFF = 'No longer announcing readings aloud';

RS_UX_DOT_SIZE =  'Dot Size';
RS_UX_CUSTOMIZE_DOT_SIZE = 'Customize dot size';
RS_UX_ENTER_DOT_SIZE= 'Enter a value, the dot size will multiply by this';

RS_UX_TREND_WINDOW = 'Trend window';
RS_UX_TREND_WINDOW_FMT = '%d min (%d dots)';

RS_SERVICE_DOT_COUNT = 'Set Dot Count';
RS_SERVICE_DOT_COUNT_TITLE = 'Number of trend dots';
RS_SERVICE_DOT_COUNT_DESC = 'Enter how many trend dots to show (1-%d).';

RS_UX_CHANGES_SAVE = 'Save?';
RS_UX_CHANGES_REMEMBER = 'Remember setting?';
RS_CHANGES_APPLY = 'Apply this value when Trndi starts?';

RS_UX_READING_HERE = 'Reading here: %s at %.2d:%.2d';
RS_UX_PREDICTION_HERE = 'Prediction here: %s at %.2d:%.2d';
RS_UX_GAP_HERE = 'No reading received around %.2d:%.2d';

RS_DATE_PICKER_CAPTION = 'Choose a date';
RS_DATE_PICKER_TITLE = 'Choose a date to show readings from';
RS_DATE_PICKER_DESC_LIMITED = '%s supports a max time of %d days';
RS_DATE_PICKER_DESC_UNLIMITED = '%s time limit depends on server configuration';
RS_DATE_PICKER_NO_READINGS = 'No readings returned for the selected date range.';
RS_DATE_PICKER_NO_READINGS_ERR = 'No readings returned: %s';

// Welcome wizard
RS_WIZARD_TITLE       = 'Welcome to Trndi';
RS_WIZARD_STEP_FMT    = 'Step %d of %d';
RS_WIZARD_BACK        = '← Back';
RS_WIZARD_NEXT        = 'Next →';
RS_WIZARD_FINISH      = 'Finish';
RS_WIZARD_SOURCE      = 'Data source:';
RS_WIZARD_TEST        = 'Test connection';
RS_WIZARD_TESTING     = 'Testing…';
RS_WIZARD_TEST_OK     = '✓ Connected!';
RS_WIZARD_TEST_FAIL   = '✗ Could not connect.';
RS_WIZARD_NEED_ADDR   = 'Please enter a server address or username.';
RS_WIZARD_UNIT_HEAD   = 'Choose your preferred glucose unit:';
RS_WIZARD_UNIT_MMOL   = 'mmol/L  (e.g. 5.5)';
RS_WIZARD_UNIT_MGDL   = 'mg/dL  (e.g. 100)';
RS_WIZARD_WELCOME_HEAD = 'Let''s get connected!';
RS_WIZARD_WELCOME_BODY =
  'Trndi shows your continuous glucose monitor readings right on your desktop.' +
  sLineBreak + sLineBreak +
  'This wizard will connect Trndi to your CGM data source. You will need your ' +
  'server address (or username) and API key / password.' +
  sLineBreak + sLineBreak +
  'All settings can be changed later via right-click → Settings.';
RS_WIZARD_TREND_HEAD  = 'Trend window';
RS_WIZARD_TREND_BODY  = 'Choose how many readings to show in the main graph.';
RS_WIZARD_TREND_30    = '30 min  (6 readings)';
RS_WIZARD_TREND_50    = '50 min  (10 readings)';
RS_WIZARD_TREND_90    = '90 min  (18 readings)';
RS_WIZARD_TREND_120   = '2 hours  (24 readings)';
RS_WIZARD_TREND_180   = '3 hours  (36 readings)';
RS_WIZARD_THRESH_HEAD = 'Alert thresholds';
RS_WIZARD_THRESH_BODY =
  'Set the glucose levels at which Trndi should alert you.' +
  sLineBreak + sLineBreak +
  'These defaults are a common starting point — adjust to match your personal targets.';
RS_WIZARD_THRESH_HI   = 'High alert';
RS_WIZARD_THRESH_LO   = 'Low alert';
RS_WIZARD_PROGRESS_HEAD = 'Refresh countdown';
RS_WIZARD_PROGRESS_BODY =
  'Trndi can show a slim bar along the left edge of the window that fills up ' +
  'as the next reading approaches. If a reading runs late, diagonal stripes ' +
  'rise over it while Trndi retries.' +
  sLineBreak + sLineBreak +
  'You can change this later via right-click → Settings.';
RS_WIZARD_PROGRESS_CHECK = 'Show the refresh countdown bar';

RS_QUIT = 'Quit Trndi';
RS_MENU_ABOUT = 'About Trndi';
RS_ABOUT_TAGLINE = 'Your continuous glucose monitor readings on the desktop';
RS_ABOUT_VERSION = 'Version %s';
RS_ABOUT_LICENSE = 'Free software under the GNU General Public License v3';
RS_ABOUT_DISCLAIMER = 'Trndi is not a medical device. Always check readings against your official CGM before acting on them.';
RS_MENU_CHECK_UPDATES = 'Check for Updates...';
RS_UPDATE_CHECK_FAILED = 'Update check failed.';
RS_HISTORY_NO_READINGS_24H = 'No readings returned for the last 24 hours.';
RS_API_NOT_READY = 'API not initialized yet.';
RS_FULLSCREEN_FAILED = 'Unable to toggle fullscreen. Main window not found.';
RS_FLOAT_UNSUPPORTED = 'Your widgetset does not support this feature, please use Qt.';
RS_EXT_INVALID_MANIFEST = 'Invalid extension manifest in %s:';
RS_TTS_NO_SAY = 'TTS Error: /usr/bin/say not found';
RS_TTS_NO_ENGINE = 'Error: no TTS engine available. Install speech-dispatcher, espeak/espeak-ng or flite.';
RS_TTS_NO_SPD_SAY = 'Error: spd-say is not installed. Please install speech-dispatcher.';

implementation

end.
