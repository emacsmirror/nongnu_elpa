## [2.1.9] - 2026-11-29

### 🐛 Bug Fixes

- Notifs update cb: when-let* not let for count.
- Allow other functions in `mastodon-toot--format-kbind-command`. FIX #676
- Tag regex: disallow : + while mandating 1 non-digit. FIX #844
- Toot.el: no - in tag regex, _ only (tested by posting)
- Toot test tag regex - disallow hyphens in tags. comments

### 📚 Documentation

- Update info

### 🧪 Testing

- Add mastodon-toot-tag-regex. #844.

### 💼 Other

- Explicitly load/save draft-toots-list persist-var. #842
- Makefile add changelog things.


