# Forms for Express: design

A toolkit for desktop windows, written in Express, as `system/ui.xpr`. Every step of the
[build order](#8-build-order) is built, but for a run on a Mac. How to use it is in [the guide](ui.md).
This says why it is made as it is, what Express needed first, and
in which order it was built.

**The yardstick.** Three programs should be comfortable to write with it: a small
Simba, a small paint program and a small Discord. Between them they need text, canvas
and rich lists. Showing web pages is not a goal, and neither is a phone.

**What is decided.** From the discussion:

- capable, but compact, without the LCL's hierarchy; not rigid about colour or style
- it learns from CSS 3
- controls are nested where they are created
- desktop only, on five platforms that all count the same: Windows 32 and 64-bit, Linux 32 and 64-bit,
  and macOS on ARM64
- a window can block the script, or run beside it
- lambdas work as handlers, and own what they use

The rest is a proposal. The choices that shape the most work are listed under
[Open choices](#open-choices).

**What was tested.** The code here is Express as it is on 26 December 2026, unless it says
otherwise. The three sample programs were compiled and run against a mock of the
API. Windows open on Linux and under Wine. The layer for macOS is written, but has **not run on a Mac yet**.
See [What was measured](#what-was-measured).

---

## 1. How a program looks

```pascal
type TIDE = class
  var win: TWindow
  var editors: TTabs
  var log: TLog
  var run, save: TCommand
  var job: TJob

  constructor Create()
    // one command feeds the button, the menu and the shortcut
    self.run     := Command('Run',  'F9',     addr(self.DoRun)).Icon('play')
    self.save    := Command('Save', 'Ctrl+S', addr(self.DoSave))
    self.editors := Tabs().Closable().Movable()
    self.log     := Log().MaxLines(100000)

    self.win := Window('Mini Simba', 1200, 800)
    self.win.Menu([
      SubMenu('File',   [self.save]),
      SubMenu('Script', [self.run])
    ])
    self.win.Content(Column([
      Row([
        Button(self.run).Style('primary'),
        Button(self.save),
        Spacer(),
        Input().Style('search').Hint('Search').OnChange(addr(self.Search)).Debounce(200)
      ]).Style('toolbar'),

      Dock().Left('Files', FileTree('Scripts').OnOpen(addr(self.Open)), 220)
            .Center(self.editors)
            .Bottom('Output', self.log, 180)
            .Remember('layout.json')
    ]))

LoadTheme('dark.style', live := True)
var ide := new TIDE()
ide.win.Run()
```

Four rules keep it small:

1. **A control is a value.** A function makes it, and it is nested where it belongs.
   Only what is needed later gets a variable.
2. **Setting up is done by methods that return the control**, in a chain or later on:
   `view.OnPick(addr(self.Picked))`. **What changes while the program runs is a property:**
   `label.Text := 'x'`, `slider.Value`, `run.Enabled := False`. Nothing is both.
3. **The code says what something is, the theme says how it looks.** `primary`,
   `keyword` and `error` are names. A light theme is another file.
4. **The built-in controls use only the public API.** What they can do, yours can.

### What changed from the sketch in the chat

| Sketch | Here | Why |
|---|---|---|
| `@self.DoRun` | `addr(self.DoRun)` | `@` works in the Pascal mode only. See [F7](#7-what-express-needs-first). |
| `view.OnPick := f` and also `.OnPick(f)` | `.OnPick(f)` only | A property and a method can't have the same name. |
| `case x of`, `else if` | `switch x of` with `case`, `elif` | Express syntax |
| Lines that start with `.` | only inside brackets | Elsewhere a new line ends the statement, unless the line before ends with an operator. `Dock()` above is inside `Content(...)`. |
| `Background(@self.Execute, src)` | a `TJob` class | What goes in, comes out and fails has one place, with its type. |
| `toolbar { }` and `.keyword { }` | `.toolbar { }` | No dot is a kind of control, a dot is a name from `.Style()`. |
| Own drawing in software, GPU later | the drawing library of the system | See [section 3](#3-windows-and-drawing). |

---

## 2. The widget

There is one base class, and no level between it and a control:

```pascal
type TPixelView = class(TWidget)
  var img: TImage
  var zoom: Double

  @override
  func Paint(c: TCanvas)
    c.Save()
    c.Scale(self.zoom)
    c.Draw(self.img, 0, 0)
    c.Rect(self.Mouse.x, self.Mouse.y, 1, 1, 'crosshair')   // the look is in the theme
    c.Restore()

  @override
  func Input(e: TInputEvent)
    if e.Kind = EEvent.Wheel then
      self.zoom := Min(32.0, Max(0.25, self.zoom * (1 + e.Delta * 0.1)))
      e.Handled := True
      self.Repaint()
```

A widget overrides at most four methods: `Measure`, `Arrange`, `Paint` and `Input`.
The first two are only for a control that lays out its children in its own way.

**The settings that all controls share** are generic extension methods:

```pascal
func T.Style<T>(cls: String): T
  self.Cls := cls
  return self
```

`T` is the type the chain started with, so `Input().Style('search').Hint('Search')`
compiles. If `Style` returned `TWidget`, `Hint` would be gone after it. Express can do
this today. The shared ones are `Style`, `Css` (style text for this one control),
`Named`, `Grow`, `Size`, `Tip`, `Hidden`, `Disabled`, `ContextMenu`, and the
common events.

### Ownership and memory

- A parent owns its children through its list. A child knows its parent by an uncounted
  pointer, so the tree itself is no cycle.
- `addr(self.DoRun)` keeps `self` alive. An object that owns a button that calls the
  object is a cycle, and nearly every form has one. So a window that closes takes its
  tree apart: it stops the timers, cancels the jobs and clears every handler.
- A control of a closed window can still be called. It does nothing.
- A control removed from its parent is taken apart the same way, unless it is put
  somewhere else before the current event is over. That is what lets a tab or a panel move.

This does not depend on the cycle collector, so it happens at once.

---

## 3. Windows and drawing

### The layer per system

One file per system implements the same short interface: windows, input, clipboard,
drag and drop, cursors, monitors and their scale, a canvas, text shaping, image files,
system dialogs, and "wait for an event or a wake-up". Nothing above it knows which
system it runs on.

| | Windows | Linux | macOS |
|---|---|---|---|
| Window | user32 | X11 (Wayland through XWayland) | AppKit |
| Drawing | Direct2D | cairo | Core Graphics |
| Text | DirectWrite | Pango | Core Text |
| Image files | WIC | gdk-pixbuf | ImageIO |
| Dialogs | the system's | our own `FileBrowser` first | the system's |

**Why the system's drawing library and not our own rasteriser.** Shapes with smooth
edges, clipping and gradients are a project of their own, and text is a bigger one. These
libraries are on the machine already, and Direct2D uses the GPU. Only x64 has the full JIT,
too. Three of the five platforms don't, and a Mac is one of them. One blended 1080p frame in our
own pixel loop takes 6 to 9 ms at `jit max` and 60 to 100 ms without it. A 60 Hz frame is 16 ms.

Layout and style can stay in Express everywhere: laying out 2000 controls takes 1.6 ms with the
JIT off.

All of it goes through FFI. That keeps a host like Simba free of new dependencies, and
the toolkit is an ordinary import. Direct2D and DirectWrite are COM, which means calling
function pointers out of a table. That form of call works in Express today.

**One pixel layout everywhere:** 32-bit BGRA with premultiplied alpha. Direct2D and
cairo both draw to it directly, on the little-endian machines that matter.

`TCanvas` hides all this. Its interface is `Save`, `Restore`, `Clip`, `Translate`,
`Scale`, `Rect`, `RoundRect`, `Circle`, `Line`, `Path`, `Draw`, `Text`, `Shadow` and
`Layer(opacity)`. Colours come as a style name, or as a colour where the program really
means one.

### Painting

- `Repaint()` marks a control. A hundred calls give one paint, at the next frame.
- Only marked areas are drawn again. A scrolled area moves its old pixels when it can.
- When nothing happens, nothing runs. The test window woke up 0 times while idle.

### Scale

Sizes are in logical units. Each window has the scale of the monitor it is on and
is laid out again when that changes. Lines and edges snap to whole pixels, so a border of
1 is sharp at 150%. Icons are vectors.

### What step 1 has

```pascal
import 'system/ui.xpr' as *

var win := Window('Hello', 400, 300)
win.OnPaint(lambda(c: TCanvas)
  c.RoundRect(20, 20, 160, 60, 8, $4C8DFF)
  c.Text(40, 40, 'Hello', $FFFFFF, Font(16, 700)))
win.Run()
```

`examples/window.xpr` is a longer one. The parts:

| File | |
|---|---|
| `system/ui.xpr` | `TWindow`, the loop, timers, `Sync` and `Post` |
| `system/ui/canvas.xpr` | `TCanvas` and `TImage`. It works alone, for drawing without a window. |
| `system/ui/base.xpr` | colours, fonts, paths, events, and what a layer has to offer |
| `system/ui/windows.xpr`, `linux.xpr`, `macos.xpr` | the layers |

- **Rounding, clips in clips, shadows and rounded corners are done above the layers**, in `TCanvas`. A layer
  gets rectangles and outlines in pixels. So a picture is laid out the same everywhere, and only the letters and the
  smooth edges differ.
- **A colour is a number, `$RRGGBB`.** The byte above it says how much one sees through, so `$4C8DFF` is solid,
  and `Fade($4C8DFF, 0.5)` is half see-through. Style names come with step 2.
- **`TImage`** has a canvas and its pixels: `img.Pixels[x, y]`, and `img.Data` for loops over many.
- **`win.Render()`** paints a window into an image, also when it was never on a screen. The tests look at that.
- **Keys are named by what is on them**, `a`, `F9`, `Enter`, and `e.Keys` is `Ctrl+Shift+S`. What was typed comes
  as its own event, `Text`.
- **On a Mac dead keys and input methods don't work yet.** They come with the text engine, and need F10.
- `win.Every` and `win.After` give a timer with `Stop()`. Their exceptions, and those of handlers and of
  `Post`, go to `OnUnhandled`.
- Shadows are a stack of see-through shapes, one per pixel of blur up to 24. That is fast enough for a few of them;
  a kept picture of the shadow can replace it later.

### Kinds of windows

| Kind | For | Notes |
|---|---|---|
| normal | most programs | |
| `Frame('custom')` | a look like Discord | Our own title bar. `.Drag()` makes a row move the window. Snapping, resizing at the edges, shadow and double-click to maximise stay the system's: Windows is told which part is a border, a caption or the maximise button. |
| `tool` | torn-off panels, palettes | floats above its owner, no taskbar button |
| `popup` | menus, completion, tooltips | takes no focus, may go outside the window, closes on a click elsewhere |
| `overlay` | status over a game client | see-through, always on top, lets clicks pass, can follow another window |
| full screen | video, presentations | |

On Wayland a program can't place its own top-level windows, so an overlay can't follow a
client there. Overlays are for Windows and X11. A game in exclusive full screen hides
them anywhere.

---

## 4. Layout and style

### Layout

`Row`, `Column`, `Grid`, `Stack` (one on top of another), `Wrap`, `Scroll`, `Split` and
`Dock`. Each child has a size that is fixed, fits its content, or grows by a share, with an
optional minimum and maximum. The parent gives gap, padding and alignment.

There are two passes: down with the room there is, up with the size each one takes. A
control is measured again only if it or something in it changed. There are no
anchors, and no positions in pixels except inside a canvas.

### Style

```css
$bg: #1E1F22;  $text: #D5D7DB;  $accent: #4C8DFF;

window          { back: $bg; color: $text; font: Inter 13; }
button          { pad: 5 12; radius: 4; transition: back 120ms; }
button:hover    { back: lighten($bg, 8%); }
button:disabled { opacity: 0.4; }
button.primary  { back: $accent; color: white; }
scrollbar-thumb { back: #FFFFFF30; radius: 4; }

.toolbar        { pad: 6; gap: 6; border-bottom: 1 #333; }
.keyword        { color: $accent; bold: true; }
.error          { underline: wavy #FF5C57; }

.actions                { opacity: 0; }
.message:hover .actions { opacity: 1; }     // one level of "inside", never more

@when window.width < 700 { .sidebar { width: 48; } }
```

**A selector** is a kind, a name or both, with an optional state, and may name one
control around it. States are `hover`, `focus`, `active`, `disabled`, `checked` and
`selected`. Parts of a control have kinds of their own, like `scrollbar-thumb`.

**Who wins:** the later rule, and `.Css('pad: 4')` on a control wins over all.
Specificity, `!important`, floats and collapsing margins are left out.

**Inherited:** `color`, `font`, `line-height` and `cursor`. Nothing else is.

**Properties:** `width`, `height`, `min-`/`max-` of both, `pad`, `gap`, `align`, `back`,
`color`, `border` and its sides, `radius`, `shadow`, `opacity`, `font`, `bold`, `italic`,
`underline`, `strike`, `line-height`, `cursor`, `move`, `transition`.

**Names, not strings, at run time.** Each name becomes a small number when it is first
seen, and a control keeps its resolved style until its names or state change. A
highlighter can set thousands of ranges without comparing text.

**A mistake in a theme** gives the file and the line, and the last good theme stays.
With `live := True` the file is read again when it changes.

**The library ships one dark and one light theme**, finished enough that an unstyled
form looks good.

### Background

A background is a colour, a gradient or an image, with the colour below the image:

```css
.hero { back: $bg image('bg.jpg') cover; }     // cover, contain, tile, center or slice 8
```

```pascal
panel.Back := $1E1F22        // a colour
panel.Back := img            // an image that exists already, such as one drawn on
```

### Motion

`transition` covers nearly all of it. `self.Animate(150, addr(self.FadeIn))` calls with
0.0 to 1.0 each frame. Lists can slide and fade rows in and out. If the system asks for
less motion, durations become 0.

---

## 5. Events, timers and threads

**One thread owns all controls, the UI thread. The others send it messages.** So
controls need no locks. There is one such thread per program, with all windows on it.

### Events

- `OnClick`, `OnChange`, `OnOpen` and so on are for programs, `Input(e)` is for controls.
- An event goes to the control under the mouse, or to the focused one for keys. It then
  goes up through the parents until one sets `e.Handled`.
- A pressed button captures the mouse until it is released, so a slider keeps working
  outside its track. Escape cancels a drag.
- The pen gives pressure and tilt. `e.Path` has every position since the last event, so a
  fast brush stroke is not cut into straight lines.
- **A shortcut goes to the focused control first**, then to the window's commands, then to the
  program's. Ctrl+C in an input is the input's.
- **An exception in a handler** ends that event, not the program. It goes to
  `OnUnhandled`, which writes it to the output by default.

`TCommand` has a title, shortcut, icon and state, and one handler. Buttons and menu items
made from it follow it, so `run.Enabled := False` greys out all of them.

### Timers

```pascal
self.Every(500, addr(self.Blink))
self.After(2000, addr(self.HideTip))
```

They run on the UI thread, belong to their control and stop with it. A tick that comes
late is merged with the next.

### The window and the main body

```pascal
win.Run()                      // waits here until the window closes
win.Start()                    // the window runs beside the script
win.Sync(addr(self.Update))    // runs Update on the UI thread, and waits for it
win.Post(addr(self.Update))    // the same, without waiting
```

- `Run` uses the calling thread as the UI thread. If there is one already, it waits for
  the window to close.
- After `Start`, the window closes when the script ends. `win.Wait()` keeps it.
- **Simple settings hop over by themselves.** `label.Text := 'x'` from another thread is a
  `Post`, and reading a value is a `Sync`. What can't hop, such as changing the tree,
  raises an error that names the control and says to use `Sync`.
- `Sync` from the UI thread itself just calls. The UI thread never waits for a job, which
  rules out the usual deadlock.
- **macOS handles events on the main thread only.** So there, the host runs every script on a second
  thread and keeps the main one for windows. `Run` and `Start` ask the main thread to run the loop, and
  then `Run` waits. The script looks the same on all systems, and nothing in it has to know. This
  is [F9](#7-what-express-needs-first).

### Jobs

```pascal
type TRunJob = class(TJob)
  var source: String              // what it needs and what it finds are its fields
  var write: TTextProc

  @override
  func Execute()                  // on a worker thread
    self.write('running')         // log.Post, which any thread may call

self.job := new TRunJob(self.Current().Text, addr(self.log.Post))
self.job.OnDone(addr(self.Finished)).OnError(addr(self.Failed)).Start()
```

- `OnProgress`, `OnDone` and `OnError` run on the UI thread. An exception in
  `Execute` arrives as `OnError`.
- `Cancel()` sets a flag that `Execute` looks at. `Restart()` cancels and starts again,
  for a preview that follows a slider.
- A job that belongs to a control is cancelled with it, and a late result is dropped.
- `log.Post` collects lines and shows them once per frame. 100,000 lines don't freeze it.

**Handing over data.** Counts of strings, arrays and objects are atomic, so threads can
share them. The variable that holds one is not protected: replacing a string while
another thread copies it crashes. The rule is: *give a job its data before it starts, and
take the results after it is done.* The job's fields do exactly that. Everything else goes through
`Post`.

### In a host like Simba

- The host's own forms keep their thread. On Windows and Linux ours gets another one. On macOS they share
  the main thread and the host's loop: Cocoa has one loop for all windows of a program.
- `Script.Stop()` is seen at the next round of a loop, not inside a native wait. An idle
  window waits in one, so a second thread wakes it. See [F4](#7-what-express-needs-first).

---

## 6. The parts that are hard to add later

These are in the design from the start, because each changes what is under it.

### Text

One engine is under label, input, memo, editor and rich text.

- **A document** is a list of lines in blocks, so inserting a line in a file of a million is
  cheap. Positions are bytes in UTF-8, as in Express strings. The caret moves by what a
  reader sees as one character, which the system's text library knows.
- **Ranges** are on top of it, with a name and optional data: selection, highlighting,
  search hits, errors, breakpoints, the running line. They move with the text.
- **Selection** is a list of carets from the first version, even while only one is used.
- **Undo** is in groups: typing a word is one step.
- **Input methods** (Chinese, Japanese and others) show the unfinished text as a range.
- **Inline widgets:** a range can be a control with a size. Emoji, mentions and images in a
  chat message are that.
- **Selecting across controls:** a container can be `Selectable()`. Selecting then goes over
  all text in it, as in a chat.

**A highlighter is a function.** It gets a line and the state the line before ended in, and
returns the state for the next one:

```pascal
func Highlight(line: String; state: Int; spans: TSpans): Int
  var i := 0
  var start := 0
  while i < line.Len() do
    start := i
    if (state = COMMENT) or (line[i] = OPENS) then
      state := COMMENT
      while (i < line.Len()) and (state = COMMENT) do
        if line[i] = CLOSES then state := NORMAL
        i += 1
      spans.Add(start, i, 'comment')
    else
      i += 1
  return state
```

After an edit it runs from the changed line until the state is what it was before.
Lines out of view are done when the program is idle. `TScanner` will help with words, numbers and quoted text.

The editor adds a gutter with parts of your own, folding, completion, matching brackets, and
`Mark(name, ranges, tip)`.

### Lists

One engine is under list, table, tree, grid, log and chat.

- Only rows in view exist as controls. They are reused while scrolling.
- **Rows can differ in height.** The list guesses until a row is measured, and holds on to the
  first visible row, not to a scroll position. So nothing jumps when an image arrives, or when
  older messages are added above.
- `StickToEnd()` follows new rows, until the user scrolls up.
- **From data:** `new TList<TMessage>(messages, MessageRow)` makes rows with a function. After the data
  changes, `Update()` compares keys and keeps rows, selection and position.
- **A table asks for cells** by row and column, so a million rows cost nothing until they are
  seen. It has frozen headers, sorting, resizable columns, editing in the cell, and copy and paste as
  text with tabs, which spreadsheets read.

### Images

- `LoadImage(path)`, `TImage.FromRaw(data, w, h, format)`, `TImage.FromBytes(content)`, or an empty one.
  Whatever comes in becomes the one 32-bit layout. `ToRaw` and `Save` go the other way.
- `img.Canvas` draws shapes and text on it. `img.Pixels[x, y]` reads and writes one pixel, and
  `img.Data` is the pointer for loops.
- `Pixels` takes and gives ordinary colours. `Data` is premultiplied, which loses detail in nearly
  transparent pixels. An image can be made with straight alpha for editing, and is
  converted when shown.
- One thread uses an image at a time. A bot that shows its client draws to a second image and swaps.
- `Picture(source)` shows a placeholder, loads in a job, and keeps a cache. Animations pause when
  they are out of view.
- Large images are kept in tiles, so zooming draws only what is seen.

### Popups and dialogs

A window has a layer above its content for menus, completion, tooltips, toasts and dimmed dialogs. What
has to go outside the window becomes a `popup` window by itself.

```pascal
path := OpenFile('Open image', 'Images|*.png;*.jpg')   // '' if cancelled
if Confirm('Overwrite?') then self.Save()
list.ContextMenu([self.copy, self.delete])             // right click, and the menu key
list.Icon(addr(self.IconFor))                          // an image per row
```

Dialogs wait for the answer while the windows stay alive, and can be called from any thread.
`FileBrowser` is also a control of its own, with search, filters, previews and thumbnails, for a program
that wants its own look or an open dialog inside a form.

### Docking

Panels can be dragged, stacked as tabs, split, and torn off as windows on another monitor. A control
therefore can move between windows, with another scale, from the first version. `Remember(file)` keeps
the layout.

### Accessibility and keyboard

Every control has a role, a name and a value from the start, and can be used from the keyboard in the
order of the tree. Screen readers get it by AT-SPI on Linux, IAccessible on Windows and NSAccessibility on macOS.

### Finding out what is wrong

- **F12 opens an inspector.** It shows the box of the control under the mouse, its style, and which rule
  of which line gave each value.
- **Tests need no screen.** The canvas draws to an image, input is made up, and the clock is
  set by the test. Layout and behaviour can so be tested in the existing CI.

### The controls

| Group | Controls |
|---|---|
| Basic | `Text`, `RichText`, `Picture`, `Button`, `Check`, `Radio`, `Toggle`, `Slider`, `Progress`, `Spacer` |
| Input | `Input`, `Memo`, `Editor`, `Number`, `Select`, `ColorPicker`, `DatePicker` |
| Data | `List`, `Table`, `Tree`, `Log`, `Chart` |
| Containers | `Row`, `Column`, `Grid`, `Stack`, `Wrap`, `Scroll`, `Split`, `Tabs`, `Dock`, `Group` |
| Files | `FileTree`, `FileBrowser` |
| Free | `Canvas`, and `World`: a canvas without end, with zoom and pan, for maps and node graphs |

Tray icon, badge and notifications belong to the program, not to a control. HTTPS, WebSockets and JSON, which
a chat program needs too, belong to the RTL.

### What each example program adds

| Program | Needs | Where |
|---|---|---|
| Simba, VS Code | editor, dock, log, tree, commands | text, lists, docking |
| Photoshop | tiles, pen, live preview, palettes | images, events, jobs, `tool` windows |
| Discord | own frame, rich rows, motion | window kinds, lists, style |
| Excel, database tools | a million rows, editing in cells | table |
| Task Manager, Grafana | live charts | `Chart`, one paint per frame |
| Blender, Blueprints | zoomable node graph | `World` |
| Explorer, Total Commander | drag and drop with other programs, thumbnails, renaming in place | platform layer, lists |
| Windows Terminal | fast text in a grid | `Log`, text runs kept between frames |
| VLC, OBS | frames, full screen | `TImage`, window kinds |
| Spotify | adapts to width | `@when` |
| A bot's status box | see-through, clicks pass | `overlay` |
| Settings, installers | input checks, steps | `Input` with a check; pages are a `Stack` |

---

## 7. What Express needs first

### Works today

| | |
|---|---|
| `addr(obj.Method)` carries its object, and keeps it alive | can be stored, passed and compared with `nil` |
| Plain functions as handlers | |
| Chains that keep their type | generic extension methods |
| Nested array literals of different controls | |
| Strings, arrays and objects shared between threads | counts are atomic; 40,000 objects through a locked queue arrived whole |
| A window, its events and a wake-up, all through FFI | on Linux; written for macOS, not run yet |
| Calls through a table of functions, as in COM | tried on Linux, with a table made in Express |
| An exception in a C callback | raised after the C function returns |

### Done in step 0

| | What | How |
|---|---|---|
| **F1** | `ThreadSpawn(addr(a.Run), 7)` | The thread holds the closure and what it uses. |
| **F2** | An event to wait on, with a time limit | `TSignal` in `system/threading.xpr`: `Signal()`, `Reset()` and `Wait(ms)`. `new TSignal(True)` stays set until it is reset. |
| **F3** | Cycles are collected while another thread waits | A thread that sleeps, joins, waits for a `TSignal`, a lock or a socket is outside of the VM. So is one in a `@native` function marked `@waits`, for the system's own wait such as `MsgWaitForMultipleObjects`. |
| **F4** | `Script.Stop()` wakes a waiting thread | `TSignal.Wait` and `Sleep` end. It can't end a wait inside native code, see below. |
| **F5** | UTF-8 to UTF-16 and back | A `UnicodeString` and a `String` can be assigned to each other. In words: `s.ToUTF16()`, `u.ToUTF8()`, and `UTF16ToStr(p, count)` for what native code gives. |
| **F6** | A lambda owns what it uses | See below. |
| **F9** | Scripts beside the main thread on macOS | `main` does it. A host calls `RunBesideMainThread` (`xpr.MainThread`), or sets `OnMainThread` if it has a loop of its own. A script asks with `RunOnMainThread(lambda() ...)`. Tried on Linux, **not on a Mac yet**. |

**About F6.** A variable that a lambda uses does not live on the stack, but on the heap, from the moment it is declared.
The function and all its lambdas share that one variable. Nothing is copied, and it goes when the last one
that uses it goes. Every call has its own, and so has every round of a loop. Two things can't be owned: a `ref`
parameter, which is the caller's variable, and `self` in a method of a *record*. A lambda that uses
one of those must not outlive the call.

**Stopping a window that is idle.** A UI thread waits in the system's code, where `Stop` can't reach it. So the
toolkit has a thread that waits for a `TSignal`, which `Stop` does end, and that one wakes the window. `Stop` doesn't run
`finally` blocks, so the loop closes its windows after them. A handler that itself never ends is not stopped: `Stop`
reaches the main body and what waits, not another thread that calculates.

### Done in step 1

- **`{$ifdef WINDOWS}`** and `{$ifndef}`, `{$else}`, `{$endif}` in Express source, with FPC's names for the platforms. A
  library that isn't there is a compile error, so each system must see its own layer only.
- A host's `Stop` was lost if it came just before compiled code called interpreted code.
- `raise obj.field` freed the exception too early, and one that was raised again was never freed.
- `Max(1, 2)` and `Max(1.5, 2.5)` in one program: the first use of a generic function hid it from the second.

### Needed

The crashes and wrong results have scripts that show them, in the project's `forms/repros`.

| | What | Why it matters here | Needed |
|---|---|---|---|
| **F7** | `@self.DoRun` as a short form of `addr(self.DoRun)` | Only nicer to read. | any time |
| **F10** | A native callback that takes or returns a record by value. Today that is a compile error. | Cocoa passes rectangles to a view that way. On ARM64 four `Double` parameters do the same for `drawRect:`, but telling an input method where the caret is means *returning* one. | before step 3 |
| **F8** | Smaller: `addr(rec.Method)` on a record doesn't compile, and `tests/test_boundmethod.xpr` fails on it. A property and a method of the same name crash the compiler. A property with only a setter isn't found. Of two generic extension methods with the same name, the last one is always taken. | Can be avoided. | any time |

The work on the RTL for Lape is not in the way. The toolkit needs no more from it, and would
be a folder of its own next to it.

---

## 8. Build order

Each step ends in something that runs, and in a check that decides if it is done. Windows, Linux and
macOS are done together from step 1, because a layer made for one system alone gets its shape.

| | Step | Done when |
|---|---|---|
| **0** (done) | F1 to F6, and F9 | their scripts pass and are in the tests; F9 still has to run on a Mac |
| **1** (done, but for a run on a Mac) | Window, canvas, loop, `Run`/`Start`/`Sync`/`Post`, timers, scale, drawing without a screen | A window redraws at 60 Hz while the main body calculates, and uses no CPU when idle. |
| **2** (done) | Widget, layout, style with live reload, inspector, `Text`, `Button`, `Check`, `Slider`, both themes | A settings form looks good without any style of its own. |
| **3** (done) | Text engine, `Input`, `Editor` with highlighter, marks, undo and input methods | A file of 100,000 lines scrolls and types without a hitch. |
| **4** (done) | Popups, menus, commands, shortcuts, tooltips, dialogs, jobs (with F4) | Completion in the editor; right click everywhere. |
| **5** (done) | List engine, tree, tabs, dock, log, `FileTree`, `FileBrowser` | **Mini Simba** is comfortable to use. |
| **6** (done) | Overlay and tool windows, images, `Canvas`, tiles, pen, tear-off panels | **Paint** zooms a 50-megapixel image smoothly. A status box floats over a client. |
| **7** (done) | Rich text, rows of different heights, motion, custom frame, tray | **Chat** scrolls up through 100,000 messages without a jump. |
| **8** (done) | Table, charts, `World` | A table of a million rows sorts and edits. |
| **9** (done, but for native Wayland) | Screen readers | A program that reads by the interface of the system finds, presses and focuses every control. |

**Done means tried on Linux, 64 and 32-bit, and on Windows under Wine.** The part for macOS is written for all of the
steps and checked against the compiler, but has not run on a Mac.

**There is no layer for Wayland itself.** Such a window can't be placed by its program, can't stay above others, and has
no icon beside the clock, so it would do less than the X11 one does through XWayland, which was tried.

**The editor comes early on purpose.** It uses text, scrolling, popups, style and speed at once. If it feels
good, the rest is easier.

**A step is done when it is done on all five platforms.** The CI tests Windows and Linux, 32 and 64-bit, on every
push. GitHub's Macs are often not available, so macOS has a workflow that is started by hand. It has to pass before
a step counts as done. How typing and scrolling feel needs somebody with a Mac now and then.

**Where it goes wrong, if it does:**

1. *Text.* Input methods, mixed directions and fonts for missing characters. This is why the systems' libraries do the
   shaping. It should be tried with Japanese, Arabic and emoji in step 3, not later.
2. *Speed without the JIT*, on a Mac and on 32-bit. Layout is fine. The highlighter is the next one
   to measure, in step 3: it is the user's own code, and runs per character.
3. *Size.* The way back to the LCL is one special case at a time. A new control should be a file that uses the
   public API, and the base class should not grow for it.

---

## Open choices

| | Choice | Proposed | Instead |
|---|---|---|---|
| 1 | Who draws the controls | we do | the system's own controls: free text input and accessibility, hard to style |
| 2 | What draws the shapes and text | the system's libraries | our own rasteriser: the same pixels everywhere, much more work, slow without the JIT |
| 3 | Themes | a text format | Express code: no parser, no live reload |
| 4 | A setting changed from another thread | hops over by itself | always an error, so the author has to write `Sync` |

---

## What was measured

On x64 Linux in a cloud machine, so the times are a rough guide.

| | |
|---|---|
| Fill a 1920×1080 frame, in Express | 3.8 ms at `jit max`, 24 ms at `low`, 32 ms at `off` |
| Blend a 1920×1080 frame, in Express | 9.5 ms at `max`, 45 ms at `low`, 100 ms at `off` |
| Copy a 1920×1080 frame with `Memmove` | 1.8 ms |
| One FFI call, with the JIT | 0.03 µs |
| Test window: 40 rounded buttons with text, drawn with cairo | 0.5 ms per paint |
| Test window: `Sync` from the main body, on average over 200 calls | 0.4 ms |
| Test window: wake-ups in 700 ms without input | 0 |

| Step 1: frames in a second while the main body calculates | 60, also on 32-bit and under Wine |
| Step 1: wake-ups and CPU time in 5 seconds of an idle window | none |
| Step 1: `Sync` from the main body | 0.04 ms, 0.25 ms under Wine |
| Step 1: from `Stop` of the host to the end of a script with an idle window | 3 ms |
| Step 3: a key or a step of the wheel in 66,000 lines of code | less than 5 ms |
| Step 7: a step of the wheel in a chat of 100,000 messages | 6 ms |
| Step 8: the first paint of a chart of a million points | 20 ms |
| Starting a script that imports all of `system/ui.xpr` | 2.3 s, 1.3 s with the unit cache |

The test window has its own thread, a locked queue and a wake-up, as in section 5. It is `forms/spike` in the
project's files, and the mock with the three sample programs is `forms/mock`.

**Not tested:** anything on macOS, input methods, a scale other than 100% on a real screen, more than one monitor.
Mouse and keyboard were tried on Linux and under Wine by sending them, not by hand.

**Read, not tested:**
[Direct2D pixel formats](https://learn.microsoft.com/en-us/windows/win32/direct2d/supported-pixel-formats-and-alpha-modes),
[AppKit and threads](https://developer.apple.com/library/archive/documentation/cocoa/conceptual/Multithreading/ThreadSafetySummary/ThreadSafetySummary.html),
[window positions on Wayland](https://wiki.libsdl.org/SDL3/README-wayland).
