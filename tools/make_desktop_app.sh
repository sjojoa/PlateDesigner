#!/bin/bash
# Build PlateDesigner.app: a double-clickable macOS launcher for this Shiny app.
#
#   bash tools/make_desktop_app.sh            # installs ~/Applications/PlateDesigner.app
#   bash tools/make_desktop_app.sh /some/dir  # installs /some/dir/PlateDesigner.app
#
# The app starts R in the background, opens PlateDesigner in the default browser
# and stays in the Dock while running. Quitting it (Cmd-Q or Dock > Quit)
# stops R; R also stops by itself ~20 s after the last browser tab is closed.
# Clicking the Dock icon re-opens the browser tab. Log: ~/Library/Logs/PlateDesigner.log
# Re-run this script if you move the PlateDesigner folder or reinstall R.
set -euo pipefail

PROJECT="$(cd "$(dirname "$0")/.." && pwd)"
DEST_DIR="${1:-$HOME/Applications}"
APP="$DEST_DIR/PlateDesigner.app"
PORT=47322
RSCRIPT="$(command -v Rscript || true)"
[ -n "$RSCRIPT" ] || { echo "Rscript not found on PATH. Install R first." >&2; exit 1; }

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

# --- Launcher script ---------------------------------------------------------
cat > "$WORK/PlateDesigner.applescript" <<EOF
property serverPID : ""
property appURL : "http://127.0.0.1:$PORT"

on run
	set projectDir to "$PROJECT"
	set rscript to "$RSCRIPT"
	set logFile to POSIX path of (path to home folder) & "Library/Logs/PlateDesigner.log"
	if my serverUp() then
		open location appURL
		return
	end if
	-- Only R is backgrounded, with stdin/stdout/stderr all redirected, so
	-- "do shell script" returns at once and \$! is R's own process id.
	set cmd to "cd " & quoted form of projectDir & "; exec nohup " & quoted form of rscript & " -e \"shiny::runApp('.', port = $PORT, launch.browser = FALSE)\" < /dev/null > " & quoted form of logFile & " 2>&1 & echo \$!"
	set serverPID to do shell script cmd
	repeat 240 times
		if my serverUp() then exit repeat
		try
			do shell script "kill -0 " & serverPID
		on error
			set serverPID to ""
			display dialog "PlateDesigner could not start. Details are in the log:" & return & logFile buttons {"OK"} default button 1 with icon stop
			quit
			return
		end try
		delay 0.5
	end repeat
	open location appURL
end run

on reopen
	open location appURL
end reopen

on serverUp()
	try
		do shell script "curl -s -o /dev/null -m 1 " & appURL
		return true
	on error
		return false
	end try
end serverUp

on idle
	if serverPID is not "" then
		try
			do shell script "kill -0 " & serverPID
		on error
			quit
		end try
	end if
	return 5
end idle

on quit
	if serverPID is not "" then
		try
			do shell script "kill " & serverPID
		end try
	end if
	continue quit
end quit
EOF

# --- Icon --------------------------------------------------------------------
"$RSCRIPT" -e '
png(commandArgs(TRUE)[1], 1024, 1024, bg = "transparent")
par(mar = c(0, 0, 0, 0))
plot.new(); plot.window(c(0, 1), c(0, 1), asp = 1)
r <- 0.18; s <- seq(0, pi / 2, length.out = 30)
cx <- c(1 - r + r * cos(s), r - r * sin(s), r - r * cos(s), 1 - r + r * sin(s))
cy <- c(1 - r + r * sin(s), 1 - r + r * cos(s), r - r * sin(s), r - r * cos(s))
polygon(0.04 + 0.92 * cx, 0.04 + 0.92 * cy, col = "#1f2a44", border = NA)
xy <- expand.grid(x = seq(.2, .8, length.out = 4), y = seq(.3, .7, length.out = 3))
cols <- c("#ef4444", "#f97316", "#facc15", "#a3e635", "#22d3ee", "#2b6cff")
symbols(xy$x, xy$y, circles = rep(.075, 12), inches = FALSE, add = TRUE,
        bg = rep(cols, length.out = 12), fg = "white", lwd = 6)
dev.off()' "$WORK/icon.png"
mkdir "$WORK/icon.iconset"
for s in 16 32 128 256 512; do
  sips -z $s $s "$WORK/icon.png" --out "$WORK/icon.iconset/icon_${s}x${s}.png" >/dev/null
  sips -z $((s * 2)) $((s * 2)) "$WORK/icon.png" --out "$WORK/icon.iconset/icon_${s}x${s}@2x.png" >/dev/null
done
iconutil -c icns "$WORK/icon.iconset" -o "$WORK/PlateDesigner.icns"

# --- Build the app -----------------------------------------------------------
mkdir -p "$DEST_DIR"
rm -rf "$APP"
osacompile -s -o "$APP" "$WORK/PlateDesigner.applescript"     # -s: stay-open applet
cp "$WORK/PlateDesigner.icns" "$APP/Contents/Resources/applet.icns"
/usr/libexec/PlistBuddy -c "Set :CFBundleName PlateDesigner" "$APP/Contents/Info.plist" 2>/dev/null || true
/usr/libexec/PlistBuddy -c "Add :CFBundleIdentifier string org.platedesigner.launcher" "$APP/Contents/Info.plist" 2>/dev/null || \
  /usr/libexec/PlistBuddy -c "Set :CFBundleIdentifier org.platedesigner.launcher" "$APP/Contents/Info.plist"
# Use applet.icns rather than the generic icon in Assets.car.
/usr/libexec/PlistBuddy -c "Delete :CFBundleIconName" "$APP/Contents/Info.plist" 2>/dev/null || true
rm -f "$APP/Contents/Resources/Assets.car"
# Editing the bundle invalidates osacompile's signature; re-sign it locally.
codesign --force --deep --sign - "$APP" 2>/dev/null
touch "$APP"
echo "Built $APP"
