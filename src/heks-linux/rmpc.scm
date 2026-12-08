;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (heks-linux rmpc)
  #:declarative? #t
  #:use-module (heks-linux palette)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (rmpc-keybinds rmpc-cava
                          rmpc-search-and-artists
                          rmpc-tabs
                          rmpc-config
                          rmpc-password
                          rmpc-theme-filename
                          rmpc-theme
                          install-rmpc-config))

(define s
  (scriba-auto-logger))

;; The palette a theme fragment is drawn with, and each colour as the RON string
;; the document needs: a colour is a setting a person edits in
;; @file{local-settings.scm}, so it goes through the serializer rather than
;; between two quotes that the value itself could close.
(define (ron-color palette role)
  "Return the @var{role} colour of @var{palette} as a RON string."
  (serialize-ron (get-color palette role)))

;; The password @file{config.ron} carries.  The file is written 0600 - it holds
;; this - so a machine that sets a real one here is not publishing it to every
;; other account on the machine.
(define rmpc-password
  (make-parameter "***"))

;; The stream the on-song-change script starts mpv on, and the MPD the client
;; talks to.
;;
;; Both default to this machine: @code{localhost} is the MPD a desktop's own
;; package starts, and the stream is empty, which is a machine with no radio
;; rather than a machine pointed at somebody else's.  The pair this desktop was
;; built around is a remote server over plain @code{http:} and a remote MPD with
;; a password on port 6600 - and neither of those is a default to hand every
;; install: plaintext @code{http:} is listening habits on the wire, and a
;; hostname in a public tree is one person's server.
;;
;; A machine that has a radio sets its own in
;; @code{$XDG_CONFIG_HOME/heks-linux/rmpc-settings.scm}, and prefers
;; @code{https:} or a tunnel where the server speaks it:
;;
;; @example
;; (rmpc-mpd-url "192.0.2.10:6600")
;; (rmpc-audio-stream-url "https://music.example.com/radio.opus")
;; @end example
(define rmpc-audio-stream-url
  (make-parameter ""))

(define rmpc-mpd-url
  (make-parameter "localhost:6600"))

;; Core connection & general settings
(define (rmpc-header)
  "Return the preamble of the rmpc configuration file.
It enables the RON language extensions the rest of the document relies on and
opens the top-level map."
  (format #f
          "
#![enable(implicit_some)]
#![enable(unwrap_newtypes)]
#![enable(unwrap_variant_newtypes)]
(
    address: ~a,
    password: ~a,
    theme: \"heks-rmpc\",
    cache_dir: None,
    on_song_change: [
          \"bash\", \"-c\",
          \"~~/.config/rmpc/on-song-change\"
        ],
    volume_step: 2,
    max_fps: 60,
    scrolloff: 3,
    wrap_navigation: true,
    enable_mouse: true,
    scroll_amount: 1,
    enable_config_hot_reload: true,
    enable_lyrics_hot_reload: true,
    status_update_interval_ms: 500,
    rewind_to_start_sec: None,
    keep_state_on_song_change: true,
    reflect_changes_to_playlist: false,
    select_current_song_on_change: true,
    ignore_leading_the: false,
    browser_song_sort: [Disc, Track, Artist, Title],
    directories_sort: SortFormat(group_by_type: true, reverse: false),
    auto_open_downloads: true,
    album_art: (
        method: Auto,
        max_size_px: (width: 1200, height: 1200),
        disabled_protocols: [\"http://\", \"https://\"],
        vertical_align: Center,
        horizontal_align: Center,
    ),"
          (serialize-ron (rmpc-mpd-url))
          (serialize-ron (rmpc-password))))

;; Keybindings configuration
;; Keybindings configuration
;;
;; An Emacs map where rmpc has the action, the defaults where it does not.
;; Written as one string so a binding is a line and a scope is a block, which
;; is also what the spec reads to prove no key is bound twice.
;; Keybindings configuration
;;
;; An Emacs map where rmpc has the action, the defaults where it does not.
;; One string, one binding per line, one block per scope - which is also
;; what the spec reads to prove that no key is bound twice.
(define rmpc-keybinds
  (make-parameter
   (string-append
    "    keybinds: (\n        // Emacs is the model: C-n/C-p/C-f/C-b move, C-v and M-v page,\n"
    "        // C-s searches, C-g quits a menu, C-x C-c leaves, C-x C-s saves a\n        // "
    "playlist, C-SPC sets the mark, C-k kills the current row, C-h is the\n        // help "
    "prefix (C-h k, C-h s, C-h o).  Keys rmpc binds by default and\n        // Emacs has no "
    "meaning for stay where they were.\n        global: {\n            \"<C-x><C-c>\": Quit,\n"
    "            \"<C-x>o\": NextTab,\n            \"<C-x>O\": PreviousTab,\n            "
    "\"<A-x>\": CommandMode,\n            \"<C-h>k\": ShowHelp,\n            \"<C-h>s\": "
    "ShowCurrentSongInfo,\n            \"<C-h>o\": ShowOutputs,\n            \"<C-h>d\": "
    "ShowDownloads,\n            \"<C-h>p\": ShowDecoders,\n            \"p\": TogglePause,\n "
    "           \"s\": Stop,\n            \">\": NextTrack,\n            \"<\": PreviousTrack,"
    "\n            \"f\": SeekForward,\n            \"b\": SeekBack,\n            \"<A-Up>\": "
    "VolumeUp,\n            \"<A-Down>\": VolumeDown,\n            \"z\": ToggleRepeat,\n     "
    "       \"x\": ToggleRandom,\n            \"c\": ToggleConsume,\n            \"v\": "
    "ToggleSingle,\n            \"u\": Update,\n            \"U\": Rescan,\n            "
    "\"R\": AddRandom,\n            \"oP\": Partition(),\n            \"<Tab>\": NextTab,\n   "
    "         \"<S-Tab>\": PreviousTab,\n            \"1\": SwitchToTab(\"Queue\"),\n         "
    "   \"2\": SwitchToTab(\"Directories\"),\n            \"3\": SwitchToTab(\"Artists\"),\n  "
    "          \"4\": SwitchToTab(\"Album Artists\"),\n            \"5\": "
    "SwitchToTab(\"Albums\"),\n            \"6\": SwitchToTab(\"Playlists\"),\n            "
    "\"7\": SwitchToTab(\"Search\"),\n        },\n        navigation: {\n            "
    "\"<C-n>\": Down,\n            \"<Down>\": Down,\n            \"j\": Down,\n            "
    "\"<C-p>\": Up,\n            \"<Up>\": Up,\n            \"k\": Up,\n            "
    "\"<C-f>\": Right,\n            \"<Right>\": Right,\n            \"l\": Right,\n          "
    "  \"<C-b>\": Left,\n            \"<Left>\": Left,\n            \"h\": Left,\n            "
    "\"<C-v>\": PageDown,\n            \"<PageDown>\": PageDown,\n            \"<A-v>\": "
    "PageUp,\n            \"<PageUp>\": PageUp,\n            \"<C-a>\": Top,\n            "
    "\"gg\": Top,\n            \"<C-e>\": Bottom,\n            \"G\": Bottom,\n            "
    "\"<C-u>\": UpHalf,\n            \"<C-d>\": DownHalf,\n            \"<C-w>k\": PaneUp,\n  "
    "          \"<C-Up>\": PaneUp,\n            \"<C-w>j\": PaneDown,\n            "
    "\"<C-Down>\": PaneDown,\n            \"<C-w>h\": PaneLeft,\n            \"<C-Left>\": "
    "PaneLeft,\n            \"<C-w>l\": PaneRight,\n            \"<C-Right>\": PaneRight,\n   "
    "         \"K\": MoveUp,\n            \"J\": MoveDown,\n            \"<Space>\": Select,\n"
    "            \"<C-Space>\": InvertSelection,\n            \"<C-g>\": Close,\n            "
    "\"<Esc>\": Close,\n            \"<CR>\": Confirm,\n            \"<C-s>\": EnterSearch,\n "
    "           \"/\": EnterSearch,\n            \"<C-r>\": PreviousResult,\n            "
    "\"n\": NextResult,\n            \"N\": PreviousResult,\n            \"<C-k>\": Delete,\n "
    "           \"D\": Delete,\n            \"a\": Add,\n            \"A\": AddAll,\n         "
    "   \"<C-x><C-s>\": Save(kind: Modal(all: false, duplicates_strategy: Ask)),\n            "
    "\"<C-x><C-w>\": Save(kind: Modal(all: true, duplicates_strategy: Ask)),\n            "
    "\"<C-x>k\": Close,\n            \"<C-x><C-r>\": Rename,\n            \"i\": FocusInput,\n"
    "            \"oi\": ShowInfo,\n            \"<C-z>\": ContextMenu(),\n            \"r\": "
    "Rate(),\n        },\n        queue: {\n            \"<CR>\": Play,\n            \"d\": "
    "Delete,\n            \"D\": DeleteAll,\n            \"<C-k>\": Delete,\n            "
    "\"<C-l>\": JumpToCurrent,\n            \"C\": JumpToCurrent,\n            \"X\": Shuffle,"
    "\n        },\n    ),")))

;; CAVA visualizer configuration
(define rmpc-cava
  (make-parameter "cava: (
    framerate: 60,
    autosens: true,
    sensitivity: 100,
    lower_cutoff_freq: 50,
    higher_cutoff_freq: 10000,
    input: (
        method: Pipewire,
        source: \"\",
        sample_rate: 44100,
        channels: 2,
        sample_bits: 16,
    ),
    smoothing: (
        noise_reduction: 77,
        monstercat: false,
        waves: true,
    ),
    eq: []
),"))

;; Search and artist view settings
(define rmpc-search-and-artists
  (make-parameter
   "    search: (
        case_sensitive: false,
        ignore_diacritics: false,
        search_button: false,
        mode: Contains,
        tags: [
            (value: \"any\",         label: \"Any Tag\"),
            (value: \"artist\",      label: \"Artist\"),
            (value: \"album\",       label: \"Album\"),
            (value: \"albumartist\", label: \"Album Artist\"),
            (value: \"title\",       label: \"Title\"),
            (value: \"filename\",    label: \"Filename\"),
            (value: \"genre\",       label: \"Genre\"),
        ],
    ),
    artists: (
        album_display_mode: SplitByDate,
        album_sort_by: Date,
        album_date_tags: [Date],
    ),"))

;; UI Layout / Tabs configuration
(define rmpc-tabs
  (make-parameter
   (string-append
    "    tabs: [
        (
            name: \"Queue\",
            pane: Split(
                direction: Horizontal,
                panes: [
                    (
                        size: \"35%\",
                        pane: Split(
                            direction: Vertical,
                            panes: [
                                (
                                    size: \"100%\",
                                    borders: \"LEFT | RIGHT | TOP\",
                                    border_symbols: Rounded,
                                    pane: Pane(AlbumArt)
                                ),
                                (
                                    size: \"7\",
                                    borders: \"ALL\",
                                    border_symbols: Inherited(parent: Rounded, top_left: "
    "\"├\", top_right: \"┤\",),
                                    border_title: [(kind: Text(\" Lyrics \"))],
                                    border_title_alignment: Right,
                                    pane: Pane(Lyrics)
                                ),
                            ],
                        ),
                    ),
                    (
                        size: \"65%\",
                        pane: Split(
                            direction: Vertical,
                            panes: [
                                (
                                    size: \"3\",
                                    borders: \"ALL\",
                                    border_symbols: Inherited(parent: Rounded, bottom_left: "
    "\"├\", bottom_right: \"┤\",),
                                    pane: Split(
                                        direction: Horizontal,
                                        panes: [
                                            (
                                                size: \"1\",
                                                pane: Pane(Empty())
                                            ),
                                            (
                                                size: \"100%\",
                                                pane: Pane(QueueHeader())
                                            ),
                                        ]
                                    )
                                ),
                                (
                                    size: \"100%\",
                                    borders: \"LEFT | RIGHT | BOTTOM\",
                                    border_symbols: Rounded,
                                    pane: Split(
                                        direction: Vertical,
                                        panes: [
                                            (
                                                size: \"1\",
                                                pane: Pane(Empty())
                                            ),
                                            (
                                                size: \"80%\",
                                                pane: Pane(Queue)
                                            ),
                                            (size: \"20%\", pane: Pane(Cava)),
                                        ]
                                    )
                                ),
                            ],
                        )
                    ),
                ],
            ),
        ),
        (
            name: \"Directories\",
            borders: \"ALL\",
            border_symbols: Rounded,
            pane: Split(
                size: \"100%\",
                direction: Vertical,
                panes: [(pane: Pane(Directories), size: \"100%\", borders: \"ALL\", "
    "border_symbols: Rounded)],
            )
        ),
        (
            name: \"Artists\",
            borders: \"ALL\",
            border_symbols: Rounded,
            pane: Split(
                size: \"100%\",
                direction: Vertical,
                panes: [(pane: Pane(Artists), size: \"100%\", borders: \"ALL\", "
    "border_symbols: Rounded)],
            )
        ),
        (
            name: \"Album Artists\",
            borders: \"ALL\",
            border_symbols: Rounded,
            pane: Split(
                size: \"100%\",
                direction: Vertical,
                panes: [(pane: Pane(AlbumArtists), size: \"100%\", borders: \"ALL\", "
    "border_symbols: Rounded)],
            )
        ),
        (
            name: \"Albums\",
            borders: \"ALL\",
            border_symbols: Rounded,
            pane: Split(
                size: \"100%\",
                direction: Vertical,
                panes: [(pane: Pane(Albums), size: \"100%\", borders: \"ALL\", "
    "border_symbols: Rounded)],
            )
        ),
        (
            name: \"Playlists\",
            borders: \"ALL\",
            border_symbols: Rounded,
            pane: Split(
                size: \"100%\",
                direction: Vertical,
                panes: [(pane: Pane(Playlists), size: \"100%\", borders: \"ALL\", "
    "border_symbols: Rounded)],
            )
        ),
        (
            name: \"Search\",
            borders: \"ALL\",
            border_symbols: Rounded,
            pane: Split(
                size: \"100%\",
                direction: Vertical,
                panes: [(pane: Pane(Search), size: \"100%\", borders: \"ALL\", "
    "border_symbols: Rounded)],
            )
        ),
    ],
)")))

(define (rmpc-config)
  "Return the complete @file{config.ron} for rmpc.
The header, key bindings, cava settings, search layout and tabs are concatenated
in order and the top-level map is closed."
  (format #f
          "~a~%~a~%~a~%~a~%~a~%)"
          (rmpc-header)
          (rmpc-keybinds)
          (rmpc-cava)
          (rmpc-search-and-artists)
          (rmpc-tabs)))

;; ===========================

;; Pragmas and opening brace
(define (rmpc-theme-pragmas)
  "Return the pragma and opening-parenthesis header of the rmpc theme.
RON requires the language extensions to be enabled before the map opens."
  (format #f "#![enable(implicit_some)]
#![enable(unwrap_newtypes)]
#![enable(unwrap_variant_newtypes)]
(
"))

;; Global application settings and colors
(define (rmpc-theme-globals)
  "Return the theme's global defaults.
Covers the album-art fallback path, the tag separator, the browser column widths
and the base colours."
  (format #f "    default_album_art_path: None,
    format_tag_separator: \" | \",
    browser_column_widths: [20, 38, 42],
    background_color: None,
    text_color: None,
    header_background_color: None,
    modal_background_color: None,
    modal_backdrop: false,
"))

;; Styling for UI elements, symbols, and log levels
(define (rmpc-theme-styles)
  "Return the theme's named styles, taken from the current palette.

The chrome - previews, the highlighted row, the current row, the borders and
the bookkeeping symbols - follows the palette, so a palette switch repaints the
player with everything else.  The log levels keep their semantic colours: an
error stays red whichever palette is on."
  (let* ((palette (heks-linux-palette))
         (accent (ron-color palette 'primary))
         (accent-l (ron-color palette 'primary-l))
         (ink-l (ron-color palette 'text-l))
         (bg (ron-color palette 'background)))
    (format #f "    preview_label_style: (fg: ~a),
    preview_metadata_group_style: (fg: ~a, modifiers: \"Bold\"),
    highlighted_item_style: (fg: ~a, modifiers: \"Bold\"),
    current_item_style: (fg: ~a, bg: ~a, modifiers: \"Bold\"),
    borders_style: (fg: ~a),
    highlight_border_style: (fg: ~a),
    symbols: (
        song: \"♪\",
        dir: \"▸\",
        playlist: \"≡\",
        marker: \"•\",
        ellipsis: \"…\",
        song_style: (fg: ~a),
        dir_style: (fg: ~a),
        playlist_style: (fg: ~a),
    ),
    level_styles: (
        info: (fg: \"blue\"),
        warn: (fg: \"yellow\"),
        error: (fg: \"red\", modifiers: \"Bold\"),
        debug: (fg: \"green\"),
        trace: (fg: \"magenta\"),
    ),
"
            accent accent accent-l bg accent ink-l accent accent ink-l ink-l)))

;; Cava theme
(define (rmpc-cava-theme)
  "Return the theme's cava visualiser settings.
Configures the bar width and the symbol set of the spectrum analyser drawn
behind the player."
  (format #f
          "
cava: (
    //bar_symbols: ['▁', '▂', '▃', '▄', '▅', '▆', '▇', '█'],
    inverted_bar_as_mask: false,
    bar_width: 3,
    bar_spacing: 1,
    orientation: Bottom,
    bar_color: Gradient({
          0: ~a,
         30: ~a,
         50: ~a,
        100: ~a,
    })
),
"
          (ron-color (heks-linux-palette) 'primary)
          (ron-color (heks-linux-palette) 'text-l)
          (ron-color (heks-linux-palette) 'primary-l)
          (ron-color (heks-linux-palette) 'primary)))

;; Core widgets setup (Progress bar, Scrollbar, Tabs, Lyrics)
(define (rmpc-theme-widgets)
  "Return the theme's widget styling.
Covers the progress bar symbols and the track, elapsed and thumb styles, all
coloured from the current palette."
  (format #f
          "    progress_bar: (
        symbols: [\"█\", \"█\", \"█\", \"░\", \"█\"],
        track_style: None,
        elapsed_style: (fg: ~a),
        thumb_style: (fg: ~a),
        use_track_when_empty: true,
    ),
    scrollbar: (
        symbols: [\"│\", \"█\", \"▲\", \"▼\"],
        track_style: (),
        ends_style: (),
        thumb_style: (fg: ~a),
    ),
    tab_bar: (
        active_style: (fg: \"black\", bg: ~a, modifiers: \"Bold\"),
        inactive_style: (),
    ),
    lyrics: (
        timestamp: false
    ),
"
          (ron-color (heks-linux-palette) 'primary-l)
          (ron-color (heks-linux-palette) 'primary-l)
          (ron-color (heks-linux-palette) 'primary-l)
          (ron-color (heks-linux-palette) 'primary)))

;; Formats for the browser and song table
(define (rmpc-theme-formats)
  "Return the theme's song-format definitions.
These decide how a track is rendered in the browser and the queue: track number,
title, artist and duration in a fixed order."
  (format #f
          "    browser_song_format: [
        (
            kind: Group([
                (kind: Property(Track)),
                (kind: Text(\" \")),
            ])
        ),
        (
            kind: Group([
                (kind: Property(Artist)),
                (kind: Text(\" - \")),
                (kind: Property(Title)),
            ]),
            default: (kind: Property(Filename))
        ),
    ],
    song_table_format: [
        (
            prop: (kind: Property(Artist),
                default: (kind: Text(\"Unknown\"))
            ),
            label_prop: (kind: Text(\"Artist\")),
            width: \"20%\",
        ),
        (
            prop: (kind: Property(Title),
                default: (kind: Text(\"Unknown\"))
            ),
            label_prop: (kind: Text(\"Title\")),
            width: \"35%\",
        ),
        (
            prop: (kind: Property(Album),
                default: (kind: Text(\"Unknown Album\"))
            ),
            label_prop: (kind: Text(\"Album\")),
            width: \"30%\",
        ),
        (
            prop: (kind: Property(Duration),
                default: (kind: Text(\"-\"))
            ),
            label_prop: (kind: Text(\"Duration\")),
            width: \"15%\",
            alignment: Right,
        ),
    ],
"))

;; The main layout structure
(define (rmpc-theme-layout)
  "Return the theme's pane layout.
A vertical split stacking the header, the tab bar and the content area with the
proportions the theme expects."
  (format #f
          (string-append
           "    layout: Split(
        direction: Vertical,
        panes: [
            (
                size: \"4\",
                pane: Split(
                    direction: Horizontal,
                    panes: [
                        (
                            size: \"35\",
                            borders: \"LEFT | TOP | BOTTOM\",
                            border_symbols: Inherited(parent: Rounded, bottom_left: \"├\"),
                            pane: Component(\"header_left\")
                        ),
                        (
                            size: \"100%\",
                            borders: \"ALL\",
                            border_symbols: Inherited(parent: Rounded, top_left: \"┬\", "
           "top_right: \"┬\", bottom_left: \"┴\", bottom_right: \"┴\"),
                            pane: Component(\"header_center\")
                        ),
                        (
                            size: \"35\",
                            borders: \"RIGHT | TOP | BOTTOM\",
                            border_symbols: Inherited(parent: Rounded, bottom_right: \"┤\"),
                            pane: Component(\"header_right\")
                        ),
                    ]
                )
            ),
            (
                pane: Pane(Tabs),
                borders: \"RIGHT | LEFT | BOTTOM\",
                border_symbols: Rounded,
                size: \"2\",
            ),
            (
                pane: Pane(TabContent),
                size: \"100%\",
            ),
            (
                size: \"3\",
                pane: Split(
                    direction: Horizontal,
                    panes: [
                        (
                            size: \"6\",
                            borders: \"ALL\",
                            border_symbols: Inherited(parent: Rounded, top_right: \"┬\", "
           "bottom_right: \"┴\"),
                            pane: Component(\"input_mode\")
                        ),
                        (
                            size: \"100%\",
                            borders: \"TOP | BOTTOM | RIGHT\",
                            border_symbols: Rounded,
                            border_title: [(kind: Text(\" \")), (kind: "
           "Property(Status(QueueLength()))), (kind: Text(\" songs / \")), "
           "(kind: Property(Status(QueueTimeTotal()))), (kind: Text(\" total "
           "time \"))],
                            border_title_alignment: Right,
                            pane: Component(\"progress_bar\"),
                        ),
                    ]
                ),
            ),
        ],
    ),
")))

;; The components dictionary and closing brace
(define (rmpc-theme-components)
  "Return the theme's component definitions.
Each key binds a pane -- state, progress, lyrics, queue and the rest -- to its
rendered content and to the styles of the individual elements inside it."
  (format #f
          (string-append
           "    components: {
        \"state\": Pane(Property(
            content: [
                (kind: Text(\"[\"), style: (fg: \"yellow\", modifiers: \"Bold\")),
                (kind: Property(Status(StateV2( ))), style: (fg: \"yellow\", modifiers: "
           "\"Bold\")),
                (kind: Text(\"]\"), style: (fg: \"yellow\", modifiers: \"Bold\")),
            ], align: Left,
        )),
        \"title\": Pane(Property(
            content: [
                (kind: Property(Song(Title)), style: (modifiers: \"Bold\"),
                    default: (kind: Text(\"No Song\"), style: (modifiers: \"Bold\"))),
            ], align: Center, scroll_speed: 1
        )),
        \"elapsed_and_bitrate\": Pane(Property(
            content: [
                (kind: Property(Status(Elapsed))),
                (kind: Text(\" / \")),
                (kind: Property(Status(Duration))),
                (kind: Group([
                    (kind: Text(\" (\")),
                    (kind: Property(Status(Bitrate))),
                    (kind: Text(\" kbps)\")),
                ])),
            ],
            align: Left,
        )),
        \"artist_and_album\": Pane(Property(
            content: [
                (kind: Property(Song(Artist)), style: (fg: \"yellow\", modifiers: \"Bold\"),
                    default: (kind: Text(\"Unknown\"), style: (fg: \"yellow\", modifiers: "
           "\"Bold\"))),
                (kind: Text(\" - \")),
                (kind: Property(Song(Album)), default: (kind: Text(\"Unknown Album\"))),
            ], align: Center, scroll_speed: 1
        )),
        \"states\": Split(
            direction: Horizontal,
            panes: [
                (
                    size: \"1\",
                    pane: Pane(Empty())
                ),
                (
                    size: \"100%\",
                    pane: Pane(Property(content: [(kind: Property(Status(InputBuffer())), "
           "style: (fg: \"blue\"), align: Left)]))
                ),
                (
                    size: \"6\",
                    pane: Pane(Property(content: [
                        (kind: Text(\"[\"), style: (fg: \"blue\", modifiers: \"Bold\")),
                        (kind: Property(Status(RepeatV2(
                            on_label: \"z\",
                            off_label: \"z\",
                            on_style: (fg: \"yellow\", modifiers: \"Bold\"),
                            off_style: (fg: \"blue\", modifiers: \"Dim\"),
                        )))),
                        (kind: Property(Status(RandomV2(
                            on_label: \"x\",
                            off_label: \"x\",
                            on_style: (fg: \"yellow\", modifiers: \"Bold\"),
                            off_style: (fg: \"blue\", modifiers: \"Dim\"),
                        )))),
                        (kind: Property(Status(ConsumeV2(
                            on_label: \"c\",
                            off_label: \"c\",
                            oneshot_label: \"c\",
                            on_style: (fg: \"yellow\", modifiers: \"Bold\"),
                            off_style: (fg: \"blue\", modifiers: \"Dim\"),
                            oneshot_style: (fg: \"red\", modifiers: \"Dim\"),
                        )))),
                        (kind: Property(Status(SingleV2(
                            on_label: \"v\",
                            off_label: \"v\",
                            oneshot_label: \"v\",
                            on_style: (fg: \"yellow\", modifiers: \"Bold\"),
                            off_style: (fg: \"blue\", modifiers: \"Dim\"),
                            oneshot_style: (fg: \"red\", modifiers: \"Bold\"),
                        )))),
                        (kind: Text(\"]\"), style: (fg: \"blue\", modifiers: \"Bold\")),
                        ],
                        align: Right
                    ))
                ),
            ]
        ),
        \"input_mode\": Pane(Property(
            content: [
                (kind: Transform(Replace(content: (kind: Property(Status(InputMode()))), "
           "replacements: [
                    (match: \"Normal\", replace: (kind: Text(\" ꞷ \"), style: (fg: \"black\", "
           "bg: ~a))),
                    (match: \"Insert\", replace: (kind: Text(\" Δ \"), style: (fg: \"black\", "
           "bg: \"green\"))),
                ])))
            ], align: Center
        )),
        \"volume\": Split(
            direction: Horizontal,
            panes: [
                (size: \"1\", pane: Pane(Empty())),
                (size: \"100%\", pane: Pane(Volume(kind: Slider(symbols: (filled: \"─\", "
           "thumb: \"●\", track: \"─\"))))),
                (size: \"4\", pane: Pane(Property(content: [(kind: Property(Status(Volume)))],"
           " align: Right))),
                (size: \"2\", pane: Pane(Property(content: [(kind: Text(\"%\"))]))),
            ]
        ),
        \"header_left\": Split(
            direction: Vertical,
            panes: [
                (size: \"1\", pane: Component(\"state\")),
                (size: \"1\", pane: Component(\"elapsed_and_bitrate\")),
            ]
        ),
        \"header_center\": Split(
            direction: Vertical,
            panes: [
                (size: \"1\", pane: Component(\"title\")),
                (size: \"1\", pane: Component(\"artist_and_album\")),
            ]
        ),
        \"header_right\": Split(
            direction: Vertical,
            panes: [
                (size: \"1\", pane: Component(\"states\")),
                (size: \"1\", pane: Component(\"volume\")),
            ]
        ),
        \"progress_bar\": Split(
            direction: Horizontal,
            panes: [
                (
                    size: \"1\",
                    pane: Pane(Empty())
                ),
                (
                    size: \"100%\",
                    pane: Pane(ProgressBar)
                ),
                (
                    size: \"1\",
                    pane: Pane(Empty())
                ),
            ]
        )
    },
)
")
          (ron-color (heks-linux-palette) 'primary-l)))

;; The joined final theme
(define (rmpc-theme)
  "Return the complete RON theme for rmpc.
Concatenates the pragmas, globals, cava theme, styles, widgets, formats,
components and layout sections into a single document."
  (format #f
          "~a~a~a~a~a~a~a~a"
          (rmpc-theme-pragmas)
          (rmpc-theme-globals)
          (rmpc-cava-theme)
          (rmpc-theme-styles)
          (rmpc-theme-widgets)
          (rmpc-theme-formats)
          (rmpc-theme-layout)
          (rmpc-theme-components)))

;; ================

(define (rmpc-notify)
  "Return the shell script that announces the current song.
It saves the album art rmpc reports to a temporary file, posts a desktop
notification carrying that image, and falls back to a bundled picture when a
track has no art."
  (format #f "
#!/usr/bin/env bash

# Directory where to store temporary data
TMP_DIR=\"/tmp/rmpc\"

# Ensure the directory is created
mkdir -p \"$TMP_DIR\"

# Where to temporarily store the album art received from rmpc
ALBUM_ART_PATH=\"$TMP_DIR/notification_cover\"

# Path to fallback album art if no album art is found by rmpc/mpd
# Change this to your needs
DEFAULT_ALBUM_ART_PATH=\"$TMP_DIR/default_album_art.jpg\"

# Save album art of the currently playing song to a file
if ! rmpc albumart --output \"$ALBUM_ART_PATH\"; then
    # Use default album art if rmpc returns non-zero exit code
    ALBUM_ART_PATH=\"${DEFAULT_ALBUM_ART_PATH}\"
fi

# Send the notification
fyi -i \"${ALBUM_ART_PATH}\" \"Now Playing\" \"$ARTIST - $TITLE\"
"))

(define (rmpc-on-song-change)
  "Return the shell script rmpc runs whenever the song changes.
It triggers the notification script and, on a machine that has a radio, makes
sure the radio is playing.  The stream is continuous, so an MPV that is already
running carries the next song by itself: restarting it would only cost a
reconnect, a fresh buffer and the silence while both happen.

A machine with no stream gets the notification and nothing else: @command{mpv}
handed an empty URL fails into a log at every track boundary, which is a log
nobody reads filled by a program that was never meant to run."
  (let ((stream (rmpc-audio-stream-url)))
    (format #f "
#!/usr/bin/env bash

bash \"$HOME/.config/rmpc/notify\" || true
~a"
            (if (string-null? stream)
              "
# No radio on this machine: set rmpc-audio-stream-url in
# ~/.config/heks-linux/rmpc-settings.scm and this script starts mpv for it.
"
              (format #f "
# The song changed inside MPV, not for it.  Start the radio's MPV on the first
# song, or when it is no longer running, and leave the playing one alone so
# the stream runs without a break at every track boundary.
if ! pgrep -f -- 'mpv .*radio[.]opus' >/dev/null; then
  setsid sh -c 'mpv -v --no-video ~a > /tmp/heks-mpv.log 2>&1' &
fi
" stream)))))

;; =====================================================================
;; Configuration Parameters
;; =====================================================================

(define rmpc-config-dir
  (make-parameter (format #f "~a/.config/rmpc"
                          (or (getenv "HOME") "/tmp"))))

(define rmpc-config-filename
  (make-parameter "config.ron"))

(define rmpc-notify-filename
  (make-parameter "notify"))

(define rmpc-on-song-change-filename
  (make-parameter "on-song-change"))

(define rmpc-theme-dir
  (make-parameter (format #f "~a/.config/rmpc/themes"
                          (or (getenv "HOME") "/tmp"))))

(define rmpc-theme-filename
  (make-parameter "heks-rmpc.ron"))

;; ============

(define (install-rmpc-config)
  "Generate and serialize the target Heks Linux system active attributes pipeline
configuration directly to disk space."
  (log-info s "Installing Rmpc configuration")
  (load-local-overrides '(heks-linux rmpc)
                        'rmpc-settings)
  (install-config-file! #:name (rmpc-config-filename)
                        #:dir (rmpc-config-dir)
                        #:contents (rmpc-config)
                        ;; 0600: the file carries the MPD password, and the
                        ;; default 0644 is readable by every account on the
                        ;; machine.  The directory stays 0755 - the theme and
                        ;; the two scripts beside it are not secrets.
                        #:perms 384)
  (install-config-file! #:name (rmpc-theme-filename)
                        #:dir (rmpc-theme-dir)
                        #:contents (rmpc-theme))
  (install-config-file! #:name (rmpc-notify-filename)
                        #:dir (rmpc-config-dir)
                        #:contents (rmpc-notify)
                        #:perms 493)
  (install-config-file! #:name (rmpc-on-song-change-filename)
                        #:dir (rmpc-config-dir)
                        #:contents (rmpc-on-song-change)
                        #:perms 493)
  (log-success s "Installed RMPC configuration"))
