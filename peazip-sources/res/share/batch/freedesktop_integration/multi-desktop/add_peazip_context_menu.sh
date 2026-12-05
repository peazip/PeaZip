#!/usr/bin/env bash
set -e

notify_gui() {
  local title="$1"
  local msg="$2"
  if command -v kdialog >/dev/null 2>&1; then
    kdialog --title "$title" --msgbox "$msg"
  elif command -v zenity >/dev/null 2>&1; then
    zenity --info --title="$title" --text="$msg" --width=460
  elif command -v notify-send >/dev/null 2>&1; then
    notify-send "$title" "$msg"
  else
    printf "[%s]\n%b\n" "$title" "$msg"
  fi
}

confirm_gui() {
  local title="$1"
  local msg="$2"
  if command -v kdialog >/dev/null 2>&1; then
    kdialog --title "$title" --yesno "$msg"
    return $?
  elif command -v zenity >/dev/null 2>&1; then
    zenity --question --title="$title" --text="$msg" --width=460
    return $?
  else
    printf "[%s]\n%b\nProceed? [y/N]: " "$title" "$msg"
    read -r ans
    [[ "$ans" =~ ^[Yy]$ ]]
    return $?
  fi
}

install_pkg_list() {
  local pkgs=("$@")
  [ "${#pkgs[@]}" -eq 0 ] && return 0

  if command -v pacman >/dev/null 2>&1; then
    if command -v pkexec >/dev/null 2>&1; then
      pkexec pacman -S --noconfirm --needed "${pkgs[@]}"
    else
      sudo pacman -S --noconfirm --needed "${pkgs[@]}"
    fi
  elif command -v apt-get >/dev/null 2>&1; then
    if command -v pkexec >/dev/null 2>&1; then
      pkexec bash -c "apt-get update && apt-get install -y ${pkgs[*]}"
    else
      sudo apt-get update && sudo apt-get install -y "${pkgs[@]}"
    fi
  elif command -v dnf >/dev/null 2>&1; then
    if command -v pkexec >/dev/null 2>&1; then
      pkexec dnf install -y "${pkgs[@]}"
    else
      sudo dnf install -y "${pkgs[@]}"
    fi
  elif command -v zypper >/dev/null 2>&1; then
    if command -v pkexec >/dev/null 2>&1; then
      pkexec zypper --non-interactive install "${pkgs[@]}"
    else
      sudo zypper --non-interactive install "${pkgs[@]}"
    fi
  elif command -v apk >/dev/null 2>&1; then
    if command -v pkexec >/dev/null 2>&1; then
      pkexec apk add "${pkgs[@]}"
    else
      sudo apk add "${pkgs[@]}"
    fi
  elif command -v xbps-install >/dev/null 2>&1; then
    if command -v pkexec >/dev/null 2>&1; then
      pkexec xbps-install -y "${pkgs[@]}"
    else
      sudo xbps-install -y "${pkgs[@]}"
    fi
  else
    return 1
  fi
}

ensure_dependencies() {
  local missing_cmds=()
  local missing_pkgs=()
  local de_low
  de_low="$(echo "${XDG_CURRENT_DESKTOP:-unknown}:${DESKTOP_SESSION:-unknown}" | tr '[:upper:]' '[:lower:]')"

  for cmd in bash python3 dirname grep mktemp; do
    if ! command -v "$cmd" >/dev/null 2>&1; then
      missing_cmds+=("$cmd")
    fi
  done

  if ! command -v kdialog >/dev/null 2>&1 && ! command -v zenity >/dev/null 2>&1; then
    if [[ "$de_low" == *kde* || "$de_low" == *plasma* ]]; then
      missing_cmds+=("kdialog")
    else
      missing_cmds+=("zenity")
    fi
  fi

  if [ "${#missing_cmds[@]}" -eq 0 ]; then
    return 0
  fi

  for cmd in "${missing_cmds[@]}"; do
    case "$cmd" in
      bash) missing_pkgs+=("bash") ;;
      python3) missing_pkgs+=("python") ;;
      dirname|grep|mktemp) missing_pkgs+=("coreutils") ;;
      kdialog) missing_pkgs+=("kdialog") ;;
      zenity) missing_pkgs+=("zenity") ;;
    esac
  done

  local uniq_pkgs=()
  for p in "${missing_pkgs[@]}"; do
    if [[ ! " ${uniq_pkgs[*]} " =~ " ${p} " ]]; then
      uniq_pkgs+=("$p")
    fi
  done

  if confirm_gui "Install Missing Prerequisites?" "Missing commands detected: ${missing_cmds[*]}\n\nPackages to install: ${uniq_pkgs[*]}\n\nInstall them now?"; then
    if ! install_pkg_list "${uniq_pkgs[@]}"; then
      notify_gui "Prerequisite Install Failed" "Could not automatically install: ${uniq_pkgs[*]}\nPlease install them manually with your package manager."
      exit 1
    fi
  else
    notify_gui "Prerequisites Required" "Cannot continue without: ${missing_cmds[*]}"
    exit 1
  fi
}

ensure_dependencies

# 1. Detect OS
OS_NAME="Unknown Linux"
if [ -r /etc/os-release ]; then
  OS_NAME=$(. /etc/os-release && echo "${PRETTY_NAME:-$NAME}")
fi

# 2. Auto-detect PeaZip installation method
INSTALL_TYPE=""
PZ_CMD=""
PZ_ICON="peazip"

if command -v flatpak >/dev/null 2>&1 && flatpak info io.github.peazip.PeaZip >/dev/null 2>&1; then
  INSTALL_TYPE="Flatpak (io.github.peazip.PeaZip)"
  PZ_CMD="flatpak run --file-forwarding io.github.peazip.PeaZip"
  PZ_ICON="io.github.peazip.PeaZip"
elif command -v snap >/dev/null 2>&1 && snap list peazip >/dev/null 2>&1; then
  INSTALL_TYPE="Snap (peazip)"
  PZ_CMD="/snap/bin/peazip"
elif command -v peazip >/dev/null 2>&1; then
  INSTALL_TYPE="Native System Package ($(command -v peazip))"
  PZ_CMD="$(command -v peazip)"
else
  for candidate in "$HOME/peazip/peazip" "$HOME/.local/bin/peazip" "/opt/peazip/peazip" "/usr/local/bin/peazip"; do
    if [ -x "$candidate" ]; then
      INSTALL_TYPE="Portable / Manual Binary ($candidate)"
      PZ_CMD="$candidate"
      break
    fi
  done
fi

if [ -z "$PZ_CMD" ]; then
  notify_gui "PeaZip Not Found" "Operating System: $OS_NAME\n\nCould not detect PeaZip via Flatpak, Snap, system PATH, or /opt.\nPlease install PeaZip first and run this script again."
  exit 1
fi

# 3. Auto-detect Desktop Environment & Installed File Managers
DE_NAME="${XDG_CURRENT_DESKTOP:-${DESKTOP_SESSION:-Unknown}}"
DE_LOWER="$(echo "${XDG_CURRENT_DESKTOP:-unknown}:${DESKTOP_SESSION:-unknown}" | tr '[:upper:]' '[:lower:]')"
DETECTED_TARGETS=()

USE_KDE=false
USE_NEMO=false
USE_NAUTILUS=false
USE_CAJA=false
USE_PCMANFM=false
USE_THUNAR=false

if [[ "$DE_LOWER" == *kde* || "$DE_LOWER" == *plasma* ]] || command -v dolphin >/dev/null 2>&1; then
  USE_KDE=true
  DETECTED_TARGETS+=("KDE Plasma (Dolphin)")
fi
if [[ "$DE_LOWER" == *cinnamon* || "$DE_LOWER" == *x-cinnamon* ]] || command -v nemo >/dev/null 2>&1; then
  USE_NEMO=true
  DETECTED_TARGETS+=("Cinnamon (Nemo)")
fi
if [[ "$DE_LOWER" == *gnome* || "$DE_LOWER" == *budgie* || "$DE_LOWER" == *ubuntu* ]] || command -v nautilus >/dev/null 2>&1; then
  USE_NAUTILUS=true
  DETECTED_TARGETS+=("GNOME / Budgie (Nautilus)")
fi
if [[ "$DE_LOWER" == *mate* ]] || command -v caja >/dev/null 2>&1; then
  USE_CAJA=true
  DETECTED_TARGETS+=("MATE (Caja)")
fi
if [[ "$DE_LOWER" == *lxqt* ]] || command -v pcmanfm-qt >/dev/null 2>&1; then
  USE_PCMANFM=true
  DETECTED_TARGETS+=("LXQt (PCManFM-Qt)")
fi
if [[ "$DE_LOWER" == *xfce* ]] || command -v thunar >/dev/null 2>&1; then
  USE_THUNAR=true
  DETECTED_TARGETS+=("XFCE (Thunar)")
fi

if [ ${#DETECTED_TARGETS[@]} -eq 0 ]; then
  notify_gui "No Supported File Manager Found" "Operating System: $OS_NAME\nDesktop Environment: $DE_NAME\nPeaZip Package: $INSTALL_TYPE\n\nNo supported graphical file manager was detected."
  exit 1
fi

# 4. Internal index-ordered action tables (SFX removed for Linux compatibility)
# Format: "slug|Display Label|PeaZip Flag"
RAW_CREATE=(
  "add2archive|Add to archive...|-add2archive"
  "add27z|Add to .7z|-add27z"
  "add2zip|Add to .zip|-add2zip"
  "add2separate7z|Add each to separate .7z|-add2separate7z"
  "add2separatezip|Add each to separate .zip|-add2separatezip"
  "convert|Convert|-add2crypt"
  "encrypt|Encrypt|-add2crypt"
)

RAW_EXTRACT=(
  "ext2here|Extract here|-ext2here"
  "ext2smart|Extract here (smart folder)|-ext2smart"
  "ext2newfolder|Extract here (new folder)|-ext2newfolder"
  "ext2to|Extract to...|-ext2to"
  "ext2test|Test archive(s)|-ext2test"
  "ext2browsepath|Browse in PeaZip|-ext2browsepath"
)

CREATE_INDEXED=()
EXTRACT_INDEXED=()
ALL_INDEXED=()

idx=1
for row in "${RAW_CREATE[@]}"; do
  IFS='|' read -r slug label flag <<< "$row"
  key=$(printf "%02d" "$idx")
  entry="${key}|act_${key}_${slug}|${label}|${flag}"
  CREATE_INDEXED+=("$entry")
  ALL_INDEXED+=("$entry")
  idx=$((idx + 1))
done

for row in "${RAW_EXTRACT[@]}"; do
  IFS='|' read -r slug label flag <<< "$row"
  key=$(printf "%02d" "$idx")
  entry="${key}|act_${key}_${slug}|${label}|${flag}"
  EXTRACT_INDEXED+=("$entry")
  ALL_INDEXED+=("$entry")
  idx=$((idx + 1))
done

# 5. Check whether each detected target already has all expected PeaZip menus
HELPER_DIR="$HOME/.local/share/peazip-menu"
HELPER_SCRIPT="$HELPER_DIR/peazip-here.sh"
HELPER_OK=false
[ -x "$HELPER_SCRIPT" ] && HELPER_OK=true

is_kde_complete() {
  [ -f "$HOME/.local/share/kio/servicemenus/peazip-create.desktop" ] && \
  [ -f "$HOME/.local/share/kio/servicemenus/peazip-extract.desktop" ] && \
  [ "$HELPER_OK" = true ]
}

is_nemo_complete() {
  [ "$HELPER_OK" = true ] || return 1
  for entry in "${ALL_INDEXED[@]}"; do
    IFS='|' read -r _ act_id _ _ <<< "$entry"
    [ -f "$HOME/.local/share/nemo/actions/peazip-$act_id.nemo_action" ] || return 1
  done
  return 0
}

is_nautilus_complete() {
  [ "$HELPER_OK" = true ] || return 1
  for entry in "${ALL_INDEXED[@]}"; do
    IFS='|' read -r _ _ label _ <<< "$entry"
    [ -x "$HOME/.local/share/nautilus/scripts/PeaZip/$label" ] || return 1
  done
  return 0
}

is_caja_complete() {
  [ "$HELPER_OK" = true ] || return 1
  for entry in "${ALL_INDEXED[@]}"; do
    IFS='|' read -r _ _ label _ <<< "$entry"
    [ -x "$HOME/.config/caja/scripts/PeaZip/$label" ] || return 1
  done
  return 0
}

is_pcmanfm_complete() {
  [ "$HELPER_OK" = true ] || return 1
  [ -f "$HOME/.local/share/file-manager/actions/peazip-menu.desktop" ] || return 1
  for entry in "${ALL_INDEXED[@]}"; do
    IFS='|' read -r _ act_id _ _ <<< "$entry"
    [ -f "$HOME/.local/share/file-manager/actions/peazip-$act_id.desktop" ] || return 1
  done
  return 0
}

is_thunar_complete() {
  [ "$HELPER_OK" = true ] || return 1
  local uca="$HOME/.config/Thunar/uca.xml"
  [ -f "$uca" ] || return 1
  for entry in "${ALL_INDEXED[@]}"; do
    IFS='|' read -r _ act_id _ _ <<< "$entry"
    grep -q "<unique-id>peazip-$act_id</unique-id>" "$uca" || return 1
  done
  return 0
}

ALREADY_ADDED=()
MISSING_OR_INCOMPLETE=()

NEED_KDE=false
NEED_NEMO=false
NEED_NAUTILUS=false
NEED_CAJA=false
NEED_PCMANFM=false
NEED_THUNAR=false

if [ "$USE_KDE" = true ]; then
  if is_kde_complete; then
    ALREADY_ADDED+=("KDE Plasma (Dolphin)")
  else
    NEED_KDE=true
    MISSING_OR_INCOMPLETE+=("KDE Plasma (Dolphin)")
  fi
fi

if [ "$USE_NEMO" = true ]; then
  if is_nemo_complete; then
    ALREADY_ADDED+=("Cinnamon (Nemo)")
  else
    NEED_NEMO=true
    MISSING_OR_INCOMPLETE+=("Cinnamon (Nemo)")
  fi
fi

if [ "$USE_NAUTILUS" = true ]; then
  if is_nautilus_complete; then
    ALREADY_ADDED+=("GNOME / Budgie (Nautilus)")
  else
    NEED_NAUTILUS=true
    MISSING_OR_INCOMPLETE+=("GNOME / Budgie (Nautilus)")
  fi
fi

if [ "$USE_CAJA" = true ]; then
  if is_caja_complete; then
    ALREADY_ADDED+=("MATE (Caja)")
  else
    NEED_CAJA=true
    MISSING_OR_INCOMPLETE+=("MATE (Caja)")
  fi
fi

if [ "$USE_PCMANFM" = true ]; then
  if is_pcmanfm_complete; then
    ALREADY_ADDED+=("LXQt (PCManFM-Qt)")
  else
    NEED_PCMANFM=true
    MISSING_OR_INCOMPLETE+=("LXQt (PCManFM-Qt)")
  fi
fi

if [ "$USE_THUNAR" = true ]; then
  if is_thunar_complete; then
    ALREADY_ADDED+=("XFCE (Thunar)")
  else
    NEED_THUNAR=true
    MISSING_OR_INCOMPLETE+=("XFCE (Thunar)")
  fi
fi

if [ ${#MISSING_OR_INCOMPLETE[@]} -eq 0 ]; then
  DONE_TEXT=""
  for item in "${ALREADY_ADDED[@]}"; do
    DONE_TEXT+="• $item\n"
  done
  notify_gui "PeaZip Context Menu Already Installed" "Operating System: $OS_NAME\nDesktop Environment: $DE_NAME\nPeaZip Package: $INSTALL_TYPE\n\nAll PeaZip context menus are already added for:\n\n$DONE_TEXT\nNothing to add."
  exit 0
fi

# 6. Pre-flight confirmation dialog
STATUS_TEXT=""
if [ ${#ALREADY_ADDED[@]} -gt 0 ]; then
  STATUS_TEXT+="Already added (up to date):\n"
  for item in "${ALREADY_ADDED[@]}"; do
    STATUS_TEXT+="  ✓ $item\n"
  done
  STATUS_TEXT+="\n"
fi
STATUS_TEXT+="Missing / to be added:\n"
for item in "${MISSING_OR_INCOMPLETE[@]}"; do
  STATUS_TEXT+="  + $item\n"
done

PREFLIGHT_MSG="Detected setup:\n\n• Operating System: $OS_NAME\n• Desktop Environment: $DE_NAME\n• PeaZip Package: $INSTALL_TYPE\n\n$STATUS_TEXT\nDirect archives and encrypted containers will be created in the selected item's directory.\nProceed?"

if ! confirm_gui "Add Missing PeaZip Context Menus?" "$PREFLIGHT_MSG"; then
  exit 0
fi

# 7. Write self-contained same-directory launcher helper
mkdir -p "$HELPER_DIR"

cat << 'EOF' > "$HELPER_SCRIPT"
#!/usr/bin/env bash
set -e

if [ "$#" -lt 2 ]; then
  exit 1
fi

PZ_CMD="$1"
FLAG="$2"
shift 2
TARGETS=("$@")

if [ "${#TARGETS[@]}" -eq 0 ]; then
  exit 1
fi

FIRST_ITEM="${TARGETS[0]}"
TARGET_DIR="$(dirname -- "$FIRST_ITEM")"

if [ -d "$TARGET_DIR" ]; then
  cd "$TARGET_DIR"
fi

if [[ "$PZ_CMD" == flatpak* ]]; then
  flatpak override --user --filesystem=home --filesystem="$TARGET_DIR" io.github.peazip.PeaZip 2>/dev/null || true
  # shellcheck disable=SC2086
  $PZ_CMD "$FLAG" @@ "${TARGETS[@]}" @@
else
  "$PZ_CMD" "$FLAG" "${TARGETS[@]}"
fi
EOF
chmod +x "$HELPER_SCRIPT"

ARCHIVE_MIMES="application/zip;application/x-7z-compressed;application/x-rar;application/vnd.rar;application/x-tar;application/gzip;application/x-gzip;application/x-bzip2;application/x-xz;application/zstd;application/x-zstd;application/x-compressed-tar;application/x-bzip-compressed-tar;application/x-xz-compressed-tar;application/x-zstd-compressed-tar;application/x-lzma;application/x-lzip;application/x-lz4;application/x-cab;application/vnd.ms-cab-compressed;application/x-iso9660-image;application/x-cpio;application/x-rpm;application/vnd.debian.binary-package;application/x-archive;application/x-ace;application/x-arj;application/x-zoo;application/java-archive;application/x-pea;"
ARCHIVE_EXTS="zip;7z;rar;tar;gz;tgz;bz2;tbz2;xz;txz;zst;tzst;lzma;lzip;lz4;cab;iso;cpio;rpm;deb;ar;ace;arj;zoo;jar;pea;"

ADDED_NOW=()

# --- KDE Plasma / Dolphin ---
if [ "$NEED_KDE" = true ]; then
  mkdir -p "$HOME/.local/share/kio/servicemenus"
  rm -f "$HOME/.local/share/kio/servicemenus/peazip-cascaded.desktop"

  CREATE_IDS=""
  for entry in "${CREATE_INDEXED[@]}"; do
    IFS='|' read -r _ act_id _ _ <<< "$entry"
    CREATE_IDS+="${act_id};"
  done

  cat << EOF > "$HOME/.local/share/kio/servicemenus/peazip-create.desktop"
[Desktop Entry]
Type=Service
MimeType=all/allfiles;inode/directory;
Actions=$CREATE_IDS
X-KDE-Priority=TopLevel
X-KDE-Submenu=PeaZip
EOF
  for entry in "${CREATE_INDEXED[@]}"; do
    IFS='|' read -r _ act_id label flag <<< "$entry"
    cat << EOF >> "$HOME/.local/share/kio/servicemenus/peazip-create.desktop"

[Desktop Action $act_id]
Name=$label
Icon=$PZ_ICON
Exec="$HELPER_SCRIPT" "$PZ_CMD" $flag %F
EOF
  done

  EXTRACT_IDS=""
  for entry in "${EXTRACT_INDEXED[@]}"; do
    IFS='|' read -r _ act_id _ _ <<< "$entry"
    EXTRACT_IDS+="${act_id};"
  done

  cat << EOF > "$HOME/.local/share/kio/servicemenus/peazip-extract.desktop"
[Desktop Entry]
Type=Service
MimeType=$ARCHIVE_MIMES
Actions=$EXTRACT_IDS
X-KDE-Priority=TopLevel
X-KDE-Submenu=PeaZip
EOF
  for entry in "${EXTRACT_INDEXED[@]}"; do
    IFS='|' read -r _ act_id label flag <<< "$entry"
    cat << EOF >> "$HOME/.local/share/kio/servicemenus/peazip-extract.desktop"

[Desktop Action $act_id]
Name=$label
Icon=$PZ_ICON
Exec="$HELPER_SCRIPT" "$PZ_CMD" $flag %F
EOF
  done

  chmod +x "$HOME/.local/share/kio/servicemenus/peazip-create.desktop" "$HOME/.local/share/kio/servicemenus/peazip-extract.desktop"
  if command -v kbuildsycoca6 >/dev/null 2>&1; then
    kbuildsycoca6 >/dev/null 2>&1 || true
  fi
  ADDED_NOW+=("KDE Plasma (Dolphin)")
fi

# --- Cinnamon / Nemo ---
if [ "$NEED_NEMO" = true ]; then
  mkdir -p "$HOME/.local/share/nemo/actions"
  for entry in "${CREATE_INDEXED[@]}"; do
    IFS='|' read -r _ act_id label flag <<< "$entry"
    cat << EOF > "$HOME/.local/share/nemo/actions/peazip-$act_id.nemo_action"
[Nemo Action]
Name=PeaZip: $label
Comment=PeaZip $label
Exec="$HELPER_SCRIPT" "$PZ_CMD" $flag %F
Icon-Name=$PZ_ICON
Selection=any
Extensions=any;
Quote=double
EOF
  done
  for entry in "${EXTRACT_INDEXED[@]}"; do
    IFS='|' read -r _ act_id label flag <<< "$entry"
    cat << EOF > "$HOME/.local/share/nemo/actions/peazip-$act_id.nemo_action"
[Nemo Action]
Name=PeaZip: $label
Comment=PeaZip $label
Exec="$HELPER_SCRIPT" "$PZ_CMD" $flag %F
Icon-Name=$PZ_ICON
Selection=any
Extensions=$ARCHIVE_EXTS
Quote=double
EOF
  done
  ADDED_NOW+=("Cinnamon (Nemo)")
fi

# --- GNOME / Budgie / Nautilus ---
if [ "$NEED_NAUTILUS" = true ]; then
  mkdir -p "$HOME/.local/share/nautilus/scripts/PeaZip"
  for entry in "${ALL_INDEXED[@]}"; do
    IFS='|' read -r _ _ label flag <<< "$entry"
    SCRIPT_PATH="$HOME/.local/share/nautilus/scripts/PeaZip/$label"
    cat << EOF > "$SCRIPT_PATH"
#!/usr/bin/env bash
set -e
IFS=\$'\n'
if [ -n "\$NAUTILUS_SCRIPT_SELECTED_FILE_PATHS" ]; then
  mapfile -t FILES <<< "\$NAUTILUS_SCRIPT_SELECTED_FILE_PATHS"
  "$HELPER_SCRIPT" "$PZ_CMD" $flag "\${FILES[@]}"
fi
EOF
    chmod +x "$SCRIPT_PATH"
  done
  ADDED_NOW+=("GNOME / Budgie (Nautilus)")
fi

# --- MATE / Caja ---
if [ "$NEED_CAJA" = true ]; then
  mkdir -p "$HOME/.config/caja/scripts/PeaZip"
  for entry in "${ALL_INDEXED[@]}"; do
    IFS='|' read -r _ _ label flag <<< "$entry"
    SCRIPT_PATH="$HOME/.config/caja/scripts/PeaZip/$label"
    cat << EOF > "$SCRIPT_PATH"
#!/usr/bin/env bash
set -e
IFS=\$'\n'
if [ -n "\$CAJA_SCRIPT_SELECTED_FILE_PATHS" ]; then
  mapfile -t FILES <<< "\$CAJA_SCRIPT_SELECTED_FILE_PATHS"
  "$HELPER_SCRIPT" "$PZ_CMD" $flag "\${FILES[@]}"
fi
EOF
    chmod +x "$SCRIPT_PATH"
  done
  ADDED_NOW+=("MATE (Caja)")
fi

# --- LXQt / PCManFM-Qt ---
if [ "$NEED_PCMANFM" = true ]; then
  mkdir -p "$HOME/.local/share/file-manager/actions"
  ITEMS_LIST=""
  for entry in "${ALL_INDEXED[@]}"; do
    IFS='|' read -r _ act_id _ _ <<< "$entry"
    ITEMS_LIST+="peazip-${act_id};"
  done
  cat << EOF > "$HOME/.local/share/file-manager/actions/peazip-menu.desktop"
[Desktop Entry]
Type=Menu
Name=PeaZip
Icon=$PZ_ICON
ItemsList=$ITEMS_LIST
EOF
  for entry in "${CREATE_INDEXED[@]}"; do
    IFS='|' read -r _ act_id label flag <<< "$entry"
    cat << EOF > "$HOME/.local/share/file-manager/actions/peazip-$act_id.desktop"
[Desktop Entry]
Type=Action
Name=$label
Icon=$PZ_ICON
Profiles=profile-zero;

[X-Action-Profile profile-zero]
MimeTypes=all/all;inode/directory;
Exec="$HELPER_SCRIPT" "$PZ_CMD" $flag %F
EOF
  done
  for entry in "${EXTRACT_INDEXED[@]}"; do
    IFS='|' read -r _ act_id label flag <<< "$entry"
    cat << EOF > "$HOME/.local/share/file-manager/actions/peazip-$act_id.desktop"
[Desktop Entry]
Type=Action
Name=$label
Icon=$PZ_ICON
Profiles=profile-zero;

[X-Action-Profile profile-zero]
MimeTypes=$ARCHIVE_MIMES
Exec="$HELPER_SCRIPT" "$PZ_CMD" $flag %F
EOF
  done
  ADDED_NOW+=("LXQt (PCManFM-Qt)")
fi

# --- XFCE / Thunar ---
if [ "$NEED_THUNAR" = true ]; then
  mkdir -p "$HOME/.config/Thunar"
  UCA_FILE="$HOME/.config/Thunar/uca.xml"
  if [ ! -f "$UCA_FILE" ]; then
    printf '<?xml version="1.0" encoding="UTF-8"?>\n<actions>\n</actions>\n' > "$UCA_FILE"
  fi
  cp "$UCA_FILE" "${UCA_FILE}.bak-peazip"
  python3 -c '
import xml.etree.ElementTree as ET, sys
p = sys.argv[1]
tree = ET.parse(p)
root = tree.getroot()
for act in list(root.findall("action")):
    uid = act.findtext("unique-id", "")
    if uid.startswith("peazip-"):
        root.remove(act)
tree.write(p, encoding="UTF-8", xml_declaration=True)
' "$UCA_FILE" 2>/dev/null || true

  TMP_XML="$(mktemp)"
  grep -v '</actions>' "$UCA_FILE" > "$TMP_XML"
  for entry in "${CREATE_INDEXED[@]}"; do
    IFS='|' read -r _ act_id label flag <<< "$entry"
    CMD_STR="\"$HELPER_SCRIPT\" \"$PZ_CMD\" $flag %F"
    CMD_XML="${CMD_STR//&/&amp;}"
    cat << EOF >> "$TMP_XML"
  <action>
    <icon>$PZ_ICON</icon>
    <name>PeaZip: $label</name>
    <unique-id>peazip-$act_id</unique-id>
    <command>$CMD_XML</command>
    <description>PeaZip $label</description>
    <patterns>*</patterns>
    <directories/>
    <audio-files/>
    <image-files/>
    <other-files/>
    <text-files/>
    <video-files/>
  </action>
EOF
  done
  for entry in "${EXTRACT_INDEXED[@]}"; do
    IFS='|' read -r _ act_id label flag <<< "$entry"
    CMD_STR="\"$HELPER_SCRIPT\" \"$PZ_CMD\" $flag %F"
    CMD_XML="${CMD_STR//&/&amp;}"
    cat << EOF >> "$TMP_XML"
  <action>
    <icon>$PZ_ICON</icon>
    <name>PeaZip: $label</name>
    <unique-id>peazip-$act_id</unique-id>
    <command>$CMD_XML</command>
    <description>PeaZip $label</description>
    <patterns>*.zip;*.7z;*.rar;*.tar;*.gz;*.tgz;*.bz2;*.tbz2;*.xz;*.txz;*.zst;*.tzst;*.cab;*.iso;*.pea;*.jar;*.deb;*.rpm</patterns>
    <other-files/>
  </action>
EOF
  done
  echo '</actions>' >> "$TMP_XML"
  mv "$TMP_XML" "$UCA_FILE"
  ADDED_NOW+=("XFCE (Thunar)")
fi

ADDED_TEXT=""
for item in "${ADDED_NOW[@]}"; do
  ADDED_TEXT+="• $item\n"
done

notify_gui "PeaZip Context Menu Updated" "Successfully added missing PeaZip context menus ($INSTALL_TYPE) for:\n\n$ADDED_TEXT"
