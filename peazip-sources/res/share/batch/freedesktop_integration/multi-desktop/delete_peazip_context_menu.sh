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

  for cmd in bash python3 grep; do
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
      grep) missing_pkgs+=("coreutils") ;;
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

# 1. Detect OS & Desktop Environment
OS_NAME="Unknown Linux"
if [ -r /etc/os-release ]; then
  OS_NAME=$(. /etc/os-release && echo "${PRETTY_NAME:-$NAME}")
fi
DE_NAME="${XDG_CURRENT_DESKTOP:-${DESKTOP_SESSION:-Unknown}}"

# 2. Detect currently installed PeaZip package (for display)
INSTALL_TYPE="Not detected / Already uninstalled"
if command -v flatpak >/dev/null 2>&1 && flatpak info io.github.peazip.PeaZip >/dev/null 2>&1; then
  INSTALL_TYPE="Flatpak (io.github.peazip.PeaZip)"
elif command -v snap >/dev/null 2>&1 && snap list peazip >/dev/null 2>&1; then
  INSTALL_TYPE="Snap (peazip)"
elif command -v peazip >/dev/null 2>&1; then
  INSTALL_TYPE="Native System Package ($(command -v peazip))"
else
  for candidate in "$HOME/peazip/peazip" "$HOME/.local/bin/peazip" "/opt/peazip/peazip" "/usr/local/bin/peazip"; do
    if [ -x "$candidate" ]; then
      INSTALL_TYPE="Portable / Manual Binary ($candidate)"
      break
    fi
  done
fi

# 3. Scan existing PeaZip context menu artifacts & helper files
FOUND_TARGETS=()
HAS_KDE=false
HAS_NEMO=false
HAS_NAUTILUS=false
HAS_CAJA=false
HAS_PCMANFM=false
HAS_THUNAR=false
HAS_HELPER=false

if compgen -G "$HOME/.local/share/kio/servicemenus/peazip-*.desktop" >/dev/null 2>&1; then
  HAS_KDE=true
  FOUND_TARGETS+=("KDE Plasma (Dolphin)")
fi
if compgen -G "$HOME/.local/share/nemo/actions/peazip-*.nemo_action" >/dev/null 2>&1; then
  HAS_NEMO=true
  FOUND_TARGETS+=("Cinnamon (Nemo)")
fi
if [ -d "$HOME/.local/share/nautilus/scripts/PeaZip" ]; then
  HAS_NAUTILUS=true
  FOUND_TARGETS+=("GNOME / Budgie (Nautilus)")
fi
if [ -d "$HOME/.config/caja/scripts/PeaZip" ]; then
  HAS_CAJA=true
  FOUND_TARGETS+=("MATE (Caja)")
fi
if compgen -G "$HOME/.local/share/file-manager/actions/peazip-*.desktop" >/dev/null 2>&1; then
  HAS_PCMANFM=true
  FOUND_TARGETS+=("LXQt (PCManFM-Qt)")
fi
if [ -f "$HOME/.config/Thunar/uca.xml" ] && grep -q "peazip-" "$HOME/.config/Thunar/uca.xml"; then
  HAS_THUNAR=true
  FOUND_TARGETS+=("XFCE (Thunar)")
fi
if [ -d "$HOME/.local/share/peazip-menu" ]; then
  HAS_HELPER=true
fi

if [ ${#FOUND_TARGETS[@]} -eq 0 ] && [ "$HAS_HELPER" = false ]; then
  notify_gui "PeaZip Context Menu Removal" "Operating System: $OS_NAME\nDesktop Environment: $DE_NAME\nPeaZip Package: $INSTALL_TYPE\n\nNo custom PeaZip context menu entries were found on this system."
  exit 0
fi

TARGETS_TEXT=""
for item in "${FOUND_TARGETS[@]}"; do
  TARGETS_TEXT+="• $item\n"
done
if [ "$HAS_HELPER" = true ]; then
  TARGETS_TEXT+="• Launcher helper (~/.local/share/peazip-menu)\n"
fi

PREFLIGHT_MSG="Detected the following system details and installed PeaZip context menus:\n\n• Operating System: $OS_NAME\n• Desktop Environment: $DE_NAME\n• PeaZip Package: $INSTALL_TYPE\n\nItems to remove:\n$TARGETS_TEXT\nDo you want to remove them?"

if ! confirm_gui "Remove PeaZip Context Menu?" "$PREFLIGHT_MSG"; then
  exit 0
fi

# 4. Remove detected artifacts
if [ "$HAS_KDE" = true ]; then
  rm -f "$HOME/.local/share/kio/servicemenus"/peazip-*.desktop
  if command -v kbuildsycoca6 >/dev/null 2>&1; then
    kbuildsycoca6 >/dev/null 2>&1 || true
  fi
fi

if [ "$HAS_NEMO" = true ]; then
  rm -f "$HOME/.local/share/nemo/actions"/peazip-*.nemo_action
fi

if [ "$HAS_NAUTILUS" = true ]; then
  rm -rf "$HOME/.local/share/nautilus/scripts/PeaZip"
fi

if [ "$HAS_CAJA" = true ]; then
  rm -rf "$HOME/.config/caja/scripts/PeaZip"
fi

if [ "$HAS_PCMANFM" = true ]; then
  rm -f "$HOME/.local/share/file-manager/actions"/peazip-*.desktop
fi

if [ "$HAS_THUNAR" = true ]; then
  UCA_FILE="$HOME/.config/Thunar/uca.xml"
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
fi

if [ "$HAS_HELPER" = true ]; then
  rm -rf "$HOME/.local/share/peazip-menu"
fi

notify_gui "PeaZip Context Menu Removed" "Successfully removed:\n\n$TARGETS_TEXT"
