#!/bin/bash
set -e

DOTS="$(cd "$(dirname "$0")" && pwd)"

# ==============================================================================
# Symlinks
# Crea el directorio destino si no existe, hace backup del archivo original
# si no era ya un symlink, y establece el link apuntando al repo.
# ==============================================================================
symlink() {
    local src="$1"
    local dst="$2"
    mkdir -p "$(dirname "$dst")"
    if [ -e "$dst" ] && [ ! -L "$dst" ]; then
        echo "  backup: $dst => $dst.bak"
        mv "$dst" "$dst.bak"
    fi
    ln -sfn "$src" "$dst"  # -n: no entrar en dst si ya es symlink a un directorio
    echo "  $dst -> $src"
}

echo "==> bash..."
symlink "$DOTS/bash/.bashrc"           "$HOME/.bashrc"
symlink "$DOTS/bash/.bash_aliases"     "$HOME/.bash_aliases"
symlink "$DOTS/bash/.posh_config.yaml" "$HOME/.posh_config.yaml"

echo ""
echo "==> git..."
symlink "$DOTS/git/.gitconfig" "$HOME/.gitconfig"

echo ""
echo "==> micro..."
symlink "$DOTS/micro/settings.json"         "$HOME/.config/micro/settings.json"
symlink "$DOTS/micro/syntax/gitcommit.yaml" "$HOME/.config/micro/syntax/gitcommit.yaml"

echo ""
echo "==> yazi..."
symlink "$DOTS/yazi/yazi.toml"    "$HOME/.config/yazi/yazi.toml"
symlink "$DOTS/yazi/keymap.toml" "$HOME/.config/yazi/keymap.toml"

echo ""
echo "==> fastfetch..."
symlink "$DOTS/fastfetch/config.jsonc" "$HOME/.config/fastfetch/config.jsonc"

echo ""
echo "==> kitty..."
# Todos los .conf (config principal + temas), así los temas nuevos se enlazan solos
for f in "$DOTS"/kitty/*.conf; do
    symlink "$f" "$HOME/.config/kitty/$(basename "$f")"
done

echo ""
echo "==> claude (memoria + historial en Dropbox)..."
# ponytail: solo projects/; el resto de ~/.claude es estado local (locks, sesiones, credenciales)
CLAUDE_SYNC="$HOME/Dropbox/claude"
if [ -d "$HOME/Dropbox" ]; then
    mkdir -p "$CLAUDE_SYNC"
    # projects: memoria e historial; CLAUDE.md: instrucciones globales; settings.json: plugins y opciones
    for item in projects CLAUDE.md settings.json; do
        # Primer equipo: mueve lo existente a Dropbox. En los siguientes, lo local queda como .bak
        if [ ! -e "$CLAUDE_SYNC/$item" ] && [ -e "$HOME/.claude/$item" ] && [ ! -L "$HOME/.claude/$item" ]; then
            mv "$HOME/.claude/$item" "$CLAUDE_SYNC/$item"
        fi
    done
    mkdir -p "$CLAUDE_SYNC/projects"
    touch "$CLAUDE_SYNC/CLAUDE.md"
    [ -e "$CLAUDE_SYNC/settings.json" ] || echo '{}' > "$CLAUDE_SYNC/settings.json"
    for item in projects CLAUDE.md settings.json; do
        symlink "$CLAUDE_SYNC/$item" "$HOME/.claude/$item"
    done
else
    echo "  ~/Dropbox no existe — omitiendo."
fi

echo ""
echo "==> emacs..."
bash "$DOTS/emacs/install.sh"

echo ""
echo "==> pop!_shell..."
if gnome-extensions list 2>/dev/null | grep -q "pop-shell@system76.com"; then
    bash "$DOTS/popshell/system76style.sh"
else
    echo "  Pop!_Shell no detectada — instala primero con install-deps.sh."
    echo "  Luego cierra sesion, vuelve a entrar, y ejecuta setup.sh de nuevo."
fi

echo ""
echo "==> cheatsheet..."
symlink "$DOTS/cheatsheet/cheatsheet"    "$HOME/.local/bin/cheatsheet"
symlink "$DOTS/cheatsheet/cheatsheet.md" "$HOME/.cheatsheet.md"

# Ventanas nuevas centradas en Mutter
gsettings set org.gnome.mutter center-new-windows true

# Atajo Super+H → cheatsheet (añade custom1 sin pisar keybindings existentes)
EXISTING=$(gsettings get org.gnome.settings-daemon.plugins.media-keys custom-keybindings \
    | tr -d "[]'" | tr ',' '\n' | grep -v '^$' | xargs)
KB_PATH="/org/gnome/settings-daemon/plugins/media-keys/custom-keybindings/custom1/"
if echo "$EXISTING" | grep -qF "custom1"; then
    echo "  atajo custom1 ya existe — omitiendo"
else
    NEW_LIST=$(gsettings get org.gnome.settings-daemon.plugins.media-keys custom-keybindings \
        | sed "s|]$|, '$KB_PATH']|")
    gsettings set org.gnome.settings-daemon.plugins.media-keys custom-keybindings "$NEW_LIST"
    gsettings set org.gnome.settings-daemon.plugins.media-keys.custom-keybinding:"$KB_PATH" \
        name    'Cheatsheet'
    gsettings set org.gnome.settings-daemon.plugins.media-keys.custom-keybinding:"$KB_PATH" \
        command "$HOME/.local/bin/cheatsheet"
    gsettings set org.gnome.settings-daemon.plugins.media-keys.custom-keybinding:"$KB_PATH" \
        binding '<Super>h'
    echo "  Super+H → cheatsheet registrado"
fi

echo ""
echo "==> chat-tts..."
bash "$DOTS/chat-tts/install.sh"

echo ""
echo "==> blur my shell..."
if gnome-extensions list 2>/dev/null | grep -q "blur-my-shell@aunetx"; then
    gnome-extensions enable blur-my-shell@aunetx
    dconf load /org/gnome/shell/extensions/blur-my-shell/ < "$DOTS/popshell/blur-my-shell.dconf"
    echo "  blur-my-shell: configuracion aplicada."
    # Deja transparentes las ventanas GTK 4: solo sirve con el vidrio de Blur My Shell detrás
    symlink "$DOTS/gnome/gtk.css" "$HOME/.config/gtk-4.0/gtk.css"
else
    echo "  Blur My Shell no detectada — instala primero con install-deps.sh."
fi

echo ""
echo "==> light style..."
if gnome-extensions list 2>/dev/null | grep -q "light-style@gnome-shell-extensions.gcampax.github.com"; then
    gnome-extensions enable light-style@gnome-shell-extensions.gcampax.github.com
    echo "  light-style: activada."
else
    echo "  Light Style no detectada — instala con install-deps.sh, cierra sesion y ejecuta setup.sh de nuevo."
fi

echo ""
echo "==> logo de fedora en el fondo..."
if gnome-extensions list 2>/dev/null | grep -q "background-logo@fedorahosted.org"; then
    dconf load /org/gnome/shell/extensions/background-logo/ < "$DOTS/gnome/background-logo.dconf"
    echo "  background-logo: configuracion aplicada."
else
    echo "  Background Logo no detectada — omitiendo."
fi

echo ""
echo "Listo. Abre una nueva terminal para aplicar los cambios de bash."
