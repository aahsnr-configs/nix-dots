set -l fzf_theme_opts "\
--color=bg+:#47464d
--color=bg:#141315
--color=spinner:#e5e1e4
--color=hl:#ffb4ab
--color=fg:#e5e1e4
--color=header:#ffb4ab
--color=info:#c7c3e3
--color=pointer:#e5e1e4
--color=marker:#c9c5ce
--color=fg+:#e5e1e4
--color=prompt:#c7c3e3
--color=hl+:#ffb4ab
--color=selected-bg:#47464d
--color=border:#47464d
--color=label:#e5e1e4"

if set -q FZF_DEFAULT_OPTS[1]; and test -n "$FZF_DEFAULT_OPTS"
    set -Ux FZF_DEFAULT_OPTS "$FZF_DEFAULT_OPTS
$fzf_theme_opts"
else
    set -Ux FZF_DEFAULT_OPTS "$fzf_theme_opts"
end
