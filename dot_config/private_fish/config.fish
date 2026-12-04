if status is-interactive
    # Load Nix before looking for devenv in shells that didn't inherit its PATH.
    set -l nix_profile /nix/var/nix/profiles/default/etc/profile.d/nix-daemon.fish
    if test -r "$nix_profile"; and test -z "$__ETC_PROFILE_NIX_SOURCED"
        source "$nix_profile"
    end

    # Auto-activate trusted projects if devenv is installed and no hook is loaded.
    if command -q devenv; and not functions -q _devenv_hook
        devenv hook fish | source
    end
end
