# empv-audiobookshelf

Browse and play books and podcasts from Audiobookshelf in Emacs. This package
uses [empv](https://github.com/isamert/empv.el) to control mpv. It does not
replace or patch empv.

## Install

- Emacs 30.2 or newer and mpv 0.41 or newer.
- empv with its public provider APIs. The tested empv revision is
  [`1e64742`](https://github.com/isamert/empv.el/commit/1e647428f63032aafc46d949b7c407d58555b988).
  The `v6.3.0` tag predates these APIs, even though that revision still reports
  the same version. The add-on checks for the APIs when it loads.

If you do not have a compatible empv, install `s` and `compat` from your Emacs
package archives. Install `empv.el` from the revision above with `M-x package-install-file`.
Then use `M-x package-install-file` on `empv-audiobookshelf.el` in this repository.
Do not load the old integrated Audiobookshelf backend from PR #111 alongside
this package.

Set `empv-audiobookshelf-url` to your server URL and provide an Audiobookshelf API
key for your account. Keep the key out of tracked Emacs configuration:

```elisp
(setq empv-audiobookshelf-url "https://books.example.org"
      empv-audiobookshelf-api-key (getenv "AUDIOBOOKSHELF_API_KEY"))
```

Use HTTPS outside loopback. The API key goes in the Authorization header for
API requests and in the audio stream URL for mpv. Bookmarks store item details,
not stream URLs. Do not share mpv diagnostics, playlist dumps, or access logs
without removing stream query parameters.

## Use

- `M-x empv-audiobookshelf-browse` selects a library, book, or podcast episode.
- `M-x empv-audiobookshelf-search` prompts for a query and lists books and podcasts.
- `M-x empv-audiobookshelf-continue-listening` opens the server's Continue Listening shelf.
- `M-x empv-audiobookshelf-recent-episodes` lists recent episodes from a podcast library.
- `M-x empv-audiobookshelf-sync-progress` sends the current playback position.

Playback resumes at the position saved on the server when you select the item.
Progress sync runs while playing, on pause, and when leaving the item or
stopping empv. Only natural EOF marks an item finished. Network retries need
Emacs to stay open. If you are about to quit Emacs, sync before closing it.
Embark is optional and adds play, enqueue, and bookmark actions.

## Test

Use Emacs with `s` and `compat` on its load path. Install mpv, FFmpeg, and
darkhttpd. Put the compatible empv on the load path or pass its checkout:

```console
env EMPV_DIR=/path/to/empv.el ./test/run
```

Tests run in an isolated Emacs session with a private mpv socket and synthetic
loopback media. They cover playback, chapters, resume, playback transitions,
and progress retry after a real HTTP error. They do not require a live account.

## Origin

Based on the provider example in [empv PR #111](https://github.com/isamert/empv.el/pull/111)
by Urban Prah and Isa Mert Gurbuz. The code is licensed under GPL-3.0-or-later.
