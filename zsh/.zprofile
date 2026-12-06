# ============================================================================
# .zprofile — login shell only
# Runs once per login session: TTY, SSH, and the graphical session (SDDM's
# wayland-session script runs the user shell as `zsh --login`).
# Keep this minimal — environment variables belong in .zshenv.
#
# There is no ~/.profile. .zshenv sets PATH and the toolchain env for every
# zsh process, so this file does not source ~/.profile.
# ============================================================================
