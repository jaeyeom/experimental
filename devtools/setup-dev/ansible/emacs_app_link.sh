#!/bin/sh
# Point /Applications/Emacs.app at $(brew --prefix emacs-plus)/Emacs.app.
#
# The default creates a macOS alias via Foundation NSURL (no Finder IPC),
# then falls back to a symlink if alias creation fails.
# Pass "symlink" to skip alias creation. Prints "unchanged" or "created".
# Exit 2 means the destination directory is not writable. A real
# Emacs.app bundle or non-alias file is left in place.
#
# EMACS_APP_LINK_DIR overrides /Applications in tests.
set -eu

mode="${1:-alias}"
dest_dir="${EMACS_APP_LINK_DIR:-/Applications}"
dest_dir="${dest_dir%/}"
dest="${dest_dir}/Emacs.app"

if ! prefix=$(brew --prefix emacs-plus 2>/dev/null); then
    printf '%s\n' unchanged
    exit 0
fi
src="${prefix%/}/Emacs.app"
if [ ! -d "$src" ]; then
    printf '%s\n' unchanged
    exit 0
fi

# macOS stat does not follow symlinks. -L compares the app both paths open.
same_app() {
    candidate="${1%/}"
    [ -n "$candidate" ] || return 1
    [ "$candidate" = "$src" ] && return 0
    [ -e "$candidate" ] || return 1
    [ "$(stat -L -f '%d:%i' "$candidate")" = "$(stat -L -f '%d:%i' "$src")" ]
}

# Resolve a macOS alias file via Foundation NSURL bookmark APIs without
# sending AppleEvents to Finder (which can block on Automation prompts or
# time out in headless/SSH sessions).
resolve_alias() {
    # shellcheck disable=SC2016 # $() is JXA Objective-C nil, not shell expansion.
    osascript -l JavaScript -e '
ObjC.import("Foundation");
function run(argv) {
    var u = $.NSURL.fileURLWithPath(argv[0]);
    var err = Ref();
    var data = $.NSURL.bookmarkDataWithContentsOfURLError(u, err);
    if (!data || data.isNil()) { return "NOT_ALIAS"; }
    var stale = Ref();
    var opts = $.NSURLBookmarkResolutionWithoutUI | $.NSURLBookmarkResolutionWithoutMounting;
    var res = $.NSURL.URLByResolvingBookmarkDataOptionsRelativeToURLBookmarkDataIsStaleError(data, opts, $(), stale, err);
    if (!res || res.isNil()) { return "BROKEN_ALIAS"; }
    return "ALIAS:" + ObjC.unwrap(res.path);
}
' -- "$1" 2>/dev/null
}

# Create a macOS alias file at $2 pointing to $1 via Foundation NSURL
# bookmark APIs without invoking Finder.
create_alias() {
    # shellcheck disable=SC2016 # $() is JXA Objective-C nil, not shell expansion.
    osascript -l JavaScript -e '
ObjC.import("Foundation");
function run(argv) {
    var src = $.NSURL.fileURLWithPath(argv[0]);
    var dst = $.NSURL.fileURLWithPath(argv[1]);
    var err = Ref();
    var data = src.bookmarkDataWithOptionsIncludingResourceValuesForKeysRelativeToURLError($.NSURLBookmarkCreationSuitableForBookmarkFile, $(), $(), err);
    if (!data || data.isNil()) { throw new Error("bookmarkData failed"); }
    var ok = $.NSURL.writeBookmarkDataToURLOptionsError(data, dst, 0, err);
    if (!ok) { throw new Error("writeBookmarkData failed"); }
}
' -- "$1" "$2" >/dev/null 2>&1
}

# Print the path dest points at. Empty means dest is absent, a broken alias
# to be replaced, or symlink mode will replace a non-directory. Exit 1 for a
# real bundle or a file that is not a macOS alias.
link_target() {
    if [ -L "$dest" ]; then
        got=$(readlink "$dest" || true)
        case "$got" in
            "" | /*) ;;
            *) got="${dest_dir}/${got}" ;;
        esac
        printf '%s\n' "$got"
        return 0
    fi
    if [ -d "$dest" ]; then
        printf '%s\n' "${dest} is a real bundle, not an alias to ${src}" >&2
        return 1
    fi
    if [ ! -e "$dest" ] || [ "$mode" = "symlink" ]; then
        return 0
    fi
    got=$(resolve_alias "$dest" || true)
    case "$got" in
        ALIAS:*)
            printf '%s\n' "${got#ALIAS:}"
            return 0
            ;;
        BROKEN_ALIAS)
            return 0
            ;;
        *)
            printf '%s\n' "${dest} exists and is not a Finder alias to ${src}" >&2
            return 1
            ;;
    esac
}

if ! target=$(link_target); then
    exit 1
fi
if same_app "$target"; then
    printf '%s\n' unchanged
    exit 0
fi
if [ ! -w "$dest_dir" ]; then
    exit 2
fi
rm -f "$dest"

if [ "$mode" != "symlink" ] && create_alias "$src" "$dest"; then
    printf '%s\n' created
    exit 0
fi
if ln -s "$src" "$dest"; then
    printf '%s\n' created
    exit 0
fi
printf '%s\n' "could not create ${dest} pointing at ${src}" >&2
exit 1
