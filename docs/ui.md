# Forms: the guide

`system/ui.xpr` makes windows with controls on Windows, Linux and macOS. It is written in Express, and
needs nothing but the libraries of the system: X11, cairo and Pango on Linux.

```pascal
import 'system/ui.xpr' as *

var win := Window('Hello', 420, 220)
var name := Input().Hint('Your name')
var answer := Text('')

win.Content(Column([
  Text('Who are you?').Style('title'),
  name,
  Row([Spacer(), Button('Say hello').Style('primary').OnClick(lambda()
    answer.Text := 'Hello ' + name.Text)]),
  answer
]))
win.Run()
```

Programs to read, from small to large: `examples/settings.xpr`, `examples/window.xpr` (drawing by hand),
`examples/chat.xpr`, `examples/paint.xpr`, and `examples/simba.xpr`, a small editor for scripts.
Why it is made like this is in [ui-design.md](ui-design.md).

![The editor of examples/simba.xpr](pictures/simba.png)

**Contents:** [Windows and threads](#windows-and-threads) · [Layout](#layout) · [Style](#style) ·
[Controls](#controls) · [Menus, commands and dialogs](#menus-commands-and-dialogs) ·
[Work that takes long](#work-that-takes-long) · [Lists, trees and tables](#lists-trees-and-tables) ·
[Tabs and docking](#tabs-and-docking) · [Files](#files) · [The editor](#the-editor) ·
[Drawing and images](#drawing-and-images) · [Rich text](#rich-text) · [Charts](#charts) ·
[Other windows](#other-windows) · [A control of your own](#a-control-of-your-own) ·
[Tests without a screen](#tests-without-a-screen) · [Good to know](#good-to-know)

## Windows and threads

| | |
|---|---|
| `win.Run()` | opens it and waits until it is closed |
| `win.Start()` | opens it, and the script goes on beside it. `win.Wait()` waits for it later |
| `win.Close()` | closes it. `win.AskToClose()` asks `OnClose` first, as the X of the window does |
| `win.OnClose(f)` | `f` returns `False` to keep it open |
| `win.Every(ms, job)`, `win.After(ms, job)` | timers, which end with the window. `timer.Stop()` |
| `win.Sync(job)` | has the windows do it, and waits for it |
| `win.Post(job)` | the same, but goes on at once |

The windows have a thread of their own. A script calculates in its main body, and the window still moves,
scrolls and answers:

```pascal
var win := Window('Counting', 320, 120)
var text := Text('0')
win.Content(Column([text]))
win.Start()
for(var i := 0; (i < 50) and win.IsOpen; i += 1) do
  text.Text := i.ToStr()          // from the main body, without a lock
  Sleep(20)
win.Close()
```

**The rules, all three of them:**

1. What you give to `OnClick`, `Every` and the like runs in the thread of the windows. As long as it runs, the
   windows wait. Long work belongs in the main body or in a [job](#work-that-takes-long).
2. The properties of a control can be set from any thread, as above. They go over by themselves.
3. What changes which controls there are (`Add`, `Remove`, `Clear`) goes into `win.Sync`. Without it you get an
   error that says so, not a crash later.

## Layout

```pascal
var win := Window('Layout', 500, 300)
win.Content(Column([
  Row([Text('Name').Style('heading'), Spacer(), Button('Edit')]),
  Grid(2, [
    Text('Volume'), Slider(0, 100, 50),
    Text('Name'),   Input('one').Grow()
  ]),
  Memo('As high as there is room').Grow()
]))
```

| | |
|---|---|
| `Row([..])`, `Column([..])` | beside and below each other |
| `Grid(columns, [..])` | columns that are as wide as their widest |
| `Wrap([..])` | a row that goes on below when it is full |
| `Stack([..])` | on top of each other |
| `Scroll(content)` | scrolls what is larger |
| `Spacer()` | takes the room that is left |
| `Group(title, [..])` | a box with a title |

A control is as large as what is in it. `.Grow()` has it take what is left, and `.Grow(2)` twice as much as one with
`.Grow()`. Sizes are given in the style: `.Css('width: 220')`. They are logical: on a screen with 150% they are larger
by themselves.

## Style

Controls get their look from a theme. An unstyled window looks finished in the dark and in the light one:
`UseTheme('light')`. `Style` puts names on a control, as classes in CSS do, and `Css` changes one control alone:

```pascal
AddTheme('mine', '
  .card           { back: panel; radius: 10; pad: 14; transition: back 120ms; }
  .card:hover     { back: mix(panel, text, 8%); }
  .tools          { opacity: 0; transition: 120ms; }
  .card:hover .tools { opacity: 1; }
  @when window.width < 500 { .side { width: 60; } }
')
var win := Window('Style', 600, 300)
win.Content(Row([
  Column([Text('Side')]).Style('side').Css('width: 160'),
  Column([Text('A card'), Row([Button('Edit')]).Style('tools')]).Style('card').Grow()
]))
```

**F12 opens the inspector**: point at a control, and see its size and which rule gave it which look.

- **A rule** starts with a kind (`button`), names (`.card`) or both, a state (`hover`, `focus`, `active`, `disabled`,
  `checked`, `selected`), and may name something around it. The later rule wins. `Css` wins over all.
- **What can be set:** `width`, `height`, `min-width` and so on, `pad`, `gap`, `align`, `back`, `color`, `border` and
  its sides, `radius`, `shadow`, `outline`, `opacity`, `font`, `bold`, `italic`, `underline`, `strike`,
  `line-height`, `cursor`, `move`, `wrap`, `transition`.
- **Colours** are names of the theme (`bg`, `panel`, `text`, `muted`, `line`, `accent`, `danger` ..), `#4C8DFF`,
  `#4C8DFF80` with transparency, `mix(a, b, 20%)` and `fade(a, 50%)`.
- **A background** can also be `gradient(180, a, b)`, or a picture: `panel image("bg.jpg") cover`. `.BackImage(img)`
  takes one from memory.
- **Text in a string:** write `accent`. `$accent` would mean the variable of your script there. In a file both are right.

`LoadTheme('my.css', True)` reads a file, and reads it again each time you save it. A mistake is told with the line,
and the look from before stays. A theme of a few lines that set `$bg`, `$text` and `$accent` recolours everything.

`TextScale(1.2)` makes all text of the program a fifth larger, and the rows of lists with it. `examples/settings.xpr` has sliders for that.

## Controls

| | |
|---|---|
| `Text(s)` | `.Text`. Names of the theme: `title`, `heading`, `muted`, `hint`, `error` |
| `Button(caption)` | `.OnClick(f)`, `.Icon('save')`, `.IconOnly()`. Names: `primary`, `danger`, `plain` |
| `IconButton(icon, tip)` | a button that is an icon |
| `Check(text, yes)`, `Toggle(text, yes)` | `.Checked`, `.OnChange(lambda(yes: Bool) ..)` |
| `Radio(items, now)` | `.OnChange(lambda(i: Int) ..)` |
| `Slider(least, most, value)` | `.Value`, `.Step(1)`, `.OnChange(lambda(x: Double) ..)` |
| `Number(least, most, value)` | a number to type, with the arrow keys as well |
| `Select(items, now)` | one of a list. `.Selected`, `.Text` |
| `Input(text)` | one line. `.Hint(s)`, `.OnChange(f)`, `.OnEnter(f)`, `.Debounce(200)`, `.Secret()` |
| `Memo(text)` | more lines |
| `Progress(part)` | `.Value := 0.4` |
| `ColorField(color)` | a colour, and a way to choose another one |
| `Icon(name)` | `IconNames()` has them all. `AddIcon(name, path)` takes the path of an SVG icon. `ColorIcon(name, color)` gives one a colour of its own |
| `Divider()` | a line |

All of them have `.Style`, `.Css`, `.Grow`, `.Named(id)` for `win.Find(id)`, `.Tip(text)`, `.OnClick`,
`.ContextMenu([..])`, `.Hidden()`, `.Disabled()`, `.FadeIn()`, `.Visible`, `.Enabled` and `.Focus()`.

## Menus, commands and dialogs

A command is something the program can do. Every button and menu item that is made from it follows it:

```pascal
var win := Window('Commands', 500, 300)
var save := Command('Save', 'Ctrl+S', lambda()
  win.Toast('Saved')).Icon('save')
var quit := Command('Quit', 'Ctrl+Q', addr(win.AskToClose))

win.Menu([SubMenu('File', [save, Separator(), quit])])
win.Content(Row([Button(save)]).ContextMenu([save]))
save.Enabled := False         // the button, both menu items and the keys
```

`Checkable(True)` gives it a mark. `SubMenu('Recent', []).Fill(f)` asks `f` for its items each time it opens.
`win.Shortcuts([..])` is for keys without a menu. On macOS `Ctrl` in a shortcut is the Command key.

| | |
|---|---|
| `Alert(text)` | |
| `Confirm(text)` | `True` for OK |
| `Choose(text, ['Save', 'Throw away', 'Cancel'])` | the caption of the button |
| `Prompt(text, s)` | `True` for OK, and `s` is what was typed |
| `OpenFile(title, 'Pictures|*.png;*.jpg')`, `SaveFile`, `ChooseFolder` | the path, or `''` |
| `win.Toast(text)` | a message that goes away by itself |
| `Dialog(title, content, ['Cancel', 'OK']).Show()` | the caption, for a dialog of your own |

They wait for the answer while the windows go on, and any thread can ask.

## Work that takes long

```pascal
type
  TSum = class(TJob)
    var Total: Int

    @override
    func Execute()              // in a thread of its own
      for(var i := 0; (i < 1000000) and not self.Cancelled; i += 1) do
        self.Total += i
        if i % 10000 = 0 then self.Progress(Double(i) / 1000000)

var win := Window('Job', 300, 120)
var bar := Progress()
win.Content(Column([bar]))
var job := new TSum()
job.OnProgress(lambda(part: Double)
  bar.Value := part)
job.OnDone(lambda()
  win.Toast('It is ' + job.Total.ToStr()))
job.Start()
```

Fill in its fields before it starts and read them in `OnDone`, then nothing has to be locked. An error in
`Execute` comes to `OnError`. `job.ForControl(w)` cancels it when the control is gone, and `Restart` starts it anew, as
for a search while somebody types. For a few lines without a class: `Job(lambda(j: TJob) ..)`.

`Program_('git', ['status']).OnLine(f).OnDone(g).Start()` runs another program and gives you what it prints, line by
line.

## Lists, trees and tables

Only the rows that can be seen exist, so a million rows cost what twenty do.

```pascal
type
  TFriend = class
    var Name: String
    var Age: Int
    constructor Create(name: String; age: Int)
      self.Name := name
      self.Age  := age
  TFriends = specialize TList<TFriend>

var win := Window('Friends', 640, 400)
var all := [new TFriend('Ada', 36), new TFriend('Niklaus', 90)]

// a list of text
var names := List(['one', 'two', 'three']).OnPick(lambda(i: Int)
  win.Toast('Row ' + i.ToStr()))

// a list where a row is what you like. Rows can differ in height
var friends := new TFriends(all, lambda(f: TFriend): TWidget
  return Row([Icon('user'), Text(f.Name).Grow(), Text(f.Age.ToStr()).Style('muted')]))

// a table that asks for each cell when it is seen
var table := Table(['Name', 'Age'])
table.Cells(all.Len(), lambda(row, col: Int): String
  return if(col = 0) all[row].Name else all[row].Age.ToStr())
table.Sortable()

var tree := Tree([Node('Fruit', [Node('Apple'), Node('Pear')]), Node('Bread')])
win.Content(Row([names.Grow(), friends.Grow(), table.Grow(2), tree.Grow()]).Css('align: stretch'))

friends.Append(new TFriend('Grace', 85))
```

- `.Many()` lets the user pick several, `.OnOpen(f)` is a double click or Enter, `.WhenEmpty(text)` is shown if there is
  nothing.
- `friends.Update(items)` compares with what was there and keeps the place. `.StickToEnd()` follows new rows, as a chat does.
- `table.OnEdit(lambda(row, col: Int; s: String): Bool ..)` makes the cells editable. It returns whether it takes the
  text. Ctrl+C and Ctrl+V exchange cells with a spreadsheet. `Values(f)` has it sort by numbers, `CellStyles(f)` gives names of the
  theme to cells.
- A node of a tree can be filled the first time it is opened. `FileTree(path, '*.xpr')` does that with folders, and its
  `Search(text)` looks for files in them.

## Tabs and docking

```pascal
var win := Window('Dock', 800, 500)
var pages := Tabs().Closable().Movable()
pages.Page('new.xpr', Editor('print 1'))
var output := Log()
win.Content(Dock()
  .Left('Files', FileTree('.'), 220)
  .Center(pages)
  .Bottom('Output', output, 150)
  .Remember('layout.txt'))
output.Post('Ready', 'comment')          // from any thread
```

The user drags a panel by its tab to another side, onto other tabs, or out of the window, where it becomes a window of
its own. The button at the end of the tabs does that too, or `dock.PopOut('Output')`, and in that window it brings the panel
back to where it was, as closing the window does. `Remember` keeps it all in a file for the next start.
`dock.IsShown['Output'] := False` hides a panel.
`Tabs().Detachable()` has the same button for pages: the tab stays, and the page comes back when its window is closed.
`Split([a, b])` is only the bar between two controls.

## Files

`FileBrowser(folder, mask)` is what the file dialogs are made of, as a control: folders, search, sorting, going back, new
folder, rename, delete. `OnOpen` and `OnPick` get the path, and `Selection` has all that are picked.

`win.OnInput` and the `Input` of a control get files that are dropped from another program: `e.Kind = EEvent.Drop`, and
`e.Files`.

## The editor

```pascal
func Shout(line: String; state: Int; spans: TSpans): Int
  for(var i := 0; i < line.Len(); i += 1) do
    if line[i] in ['A'..'Z'] then spans.Add(i, i + 1, 'keyword')
  return state

var win := Window('Editor', 700, 500)
var ed := Editor(ReadFile('examples/pi.xpr'))
ed.Language(ExpressLanguage()).Gutter('numbers folds signs').CompleteWords()
var other := Editor('ONLY capitals').Highlighter(Shout)
win.Content(Column([ed.Grow(), other.Css('height: 60')]))

ed.Mark('error-mark', 2, 0, 5, 'What is wrong with it')     // line, from, to
ed.MarkLine('running', 4)
ed.ShowHits('digit')
```

**A highlighter** gets a line and the state that the line before it ended in, puts names of the theme on parts of it, and
returns the state for the next line, such as 1 for "in a comment". It is only called again for lines that changed. The
looks are in the theme: `.keyword { color: accent; bold: true; }`, and any name of your own will do.

`TLanguage` has words, comments and quotes to fill in, which gives you highlighting, Ctrl+/ and indenting at once.
`OnComplete(f)` offers what your program knows: it gets the line up to the caret and returns `Suggest(text, icon, detail)`s.
`GutterPart(width, f)` draws in a part of the margin of your own, and `OnGutter(f)` is a click there, as for breakpoints.
Alt and click sets more carets, Ctrl+D the next one at the same word.
Ctrl with the wheel, or with + and -, changes the size of the text, and Ctrl+0 takes it back. `ed.Zoom := 2` does it from the program,
and `OnZoom(f)` tells, for more editors that go together. A `Log` can do it as well.

### What an IDE needs

Each of these is off until you ask for it:

```pascal
var win := Window('Code', 900, 600)
var ed := Editor(ReadFile('examples/pi.xpr')).Language(ExpressLanguage()).Gutter('numbers folds signs')
ed.HighlightSelection()          // what is selected is marked wherever else it is
ed.Declarations()                // hints, calls and F12, from the text itself
ed.Guides().StickyLines(3)       // how deep a block is, and what it is inside of, at the top
ed.Minimap().Overview()          // the whole text, small, and where marks are, next to the scrollbar
ed.ShowSpaces().RulerAt(100).ShowTips()
ed.ChangesFrom(ReadFile('examples/pi.xpr')) // the margin shows what is not as it was
ed.OnMenu(lambda(word: String; p: TPos): array of TCommand
  return [Command('Look up ' + word, 'Ctrl+J', lambda()
    print word)])
ed.OnComplete(lambda(before: String): array of TSuggestion
  return [Suggest('print', 'code'), Snippet('for', 'for var {1:x} in {2:list} do')])
win.Content(ed)
```

| | |
|---|---|
| `OnHint(f)` | what a tip says while the mouse is over a word. `f` gets the word and its place |
| `OnCall(f)` | how the routine is declared whose parameters are typed now. The current one is bold. Ctrl+Shift+Space opens it |
| `OnGo(f)` | F12, and Ctrl and a click on a word. Alt+Left goes back |
| `OnMenu(f)` | commands for the word, or for what is selected, in the menu of the text |
| `OnFix(f)` | the menu that Ctrl+. opens: ways to correct what is there |
| `Snippet(name, body)` | a suggestion with places to fill in. Tab goes to the next one, and `{0}` is the end. `ed.PutSnippet(body)` does it from the program |
| `ed.Offer(text)` | grey text behind the caret that Tab takes |
| `ed.Note(line, text)` | a note behind a line, which is not in the text. `Unmark('note')` takes all away |
| `ed.SelectAllSame()` | a caret at each place of the selection: Ctrl+Shift+L |

`Declarations` goes by how the lines look, in this text only: it takes the nearest declaration of that name. A program that
knows more, from a compiler for example, gives its own `OnHint`, `OnCall` and `OnGo`.
Alt and Shift with the mouse selects a block of columns.

```pascal
var win := Window('Code', 900, 600)
var view := SideBySide('one', 'two', ExpressLanguage())  // two texts, and what is different
win.Content(view)
win.CommandPalette()             // Ctrl+Shift+P or F1 finds any command of the menus by its name
var files := ['main.xpr', 'text.xpr']
Palette('Go to file', files, lambda(i: Int)
  print files[i]).Open(win)
```

`view.NextChange()` goes from one difference to the next, and `CompareTexts(old, new)` returns them without a window.

The text itself is `ed.Document`. Two editors can show the same one: `second.Document := first.Document`.

## Drawing and images

Everything that paints gets a `TCanvas`: `Rect`, `RoundRect`, `Circle`, `Line`, `Path`, `Shadow`, `Text`, `Draw` and
`DrawPart` for images, `Clip`, `Translate`, `Scale`, and `Layer` for transparency. An image has one as well, without any
window:

```pascal
var img := new TImage(200, 100)
img.Canvas.RoundRect(10, 10, 180, 80, 12, $4C8DFF)
img.Canvas.Text(30, 38, 'Hello', $FFFFFF, Font(18, 700))
img.Pixels[0, 0] := $FF0000
img.Save('hello.png')

var win := Window('Images', 600, 400)
var world := World().OnPaint(lambda(c: TCanvas)
  c.Line(0, 0, 300, 200, $8E6CEF, 3))
world.Put(Button('A node'), 100, 50)
win.Content(Row([
  Picture(img).Fit('contain').Css('width: 200'),
  world.Grow()
]).Css('align: stretch'))
```

- `LoadImage(path)` and `ImageFrom(bytes)` read png, jpg, gif, bmp and what else the system can. `Picture('photo.jpg')`
  loads in the background. GIF files move.
- `ImageFromRaw(data, w, h)` takes pixels from memory, for pictures that come from elsewhere. `img.Data` is a pointer to its
  pixels. Call `img.Touched(x, y, w, h)` after writing there.
- `Canvas(img).OnDraw(f)` shows an image to work on, with zoom, and tells where the pen is on it, how hard it is
  pressed, and which button. Tell it `Touched` on the image after painting. An image of 50 megapixels is no problem.
  For a quick brush repaint only what changed: `view.Changed_(x, y, w, h)` does that for a part of the image, as `examples/paint.xpr` shows.
- `World()` has no end: for maps and for nodes with lines between them.

![examples/paint.xpr](pictures/paint.png)

## Flowcharts

```pascal
var chart := Flowchart()
var ask  := chart.Node('Ask', 'Shall we go on?').Icon('question').Out('yes', GreenWire()).Out('no', RedWire())
var work := chart.Node('Work').Out('')
var stop := chart.Node('Stop', '', $A04848)
chart.Wire(ask, 'yes', work).Wire(ask, 'no', stop).Wire(work, '', stop)
chart.Tidy()
chart.OnEdit(lambda()
  print 'the user made a change')
```

Boxes with wires between them, on a `World`: for automation, dialogues, state machines, build steps. The chart does not know
what the boxes mean. The user moves boxes, draws a wire from an output to a box, pulls either end of a wire to another box or
off, selects with a frame, and deletes with Del. The right button has a menu that connects the boxes that are selected.

- `node.Put(control)` puts any control in a box, `node.Thumb` is a small picture, `node.Problem` a warning sign.
- `node.Key` is yours, for the id of what the box stands for. `chart.Nodes()` and `chart.Wires` are what there is now, and
  `chart.Next(node, 'yes')` is where an output leads to.
- `OnLooseWire` tells where a wire was dropped with nothing there: the place to offer a new box.
- A program that walks the chart sets `node.State_` to `'running'`, `'done'` or `'failed'` and calls `chart.Follow(node)`.
- `chart.WireCommands()` are the lines of that menu, for a program that has its own with `MenuFrom`.
- `Tidy()` puts all of it in order, and `ReadOnly` makes it one for looking at.

![examples/flowchart.xpr](pictures/flowchart.png)

## Rich text

```pascal
var win := Window('Rich', 500, 300)
var text := RichText('**Bold**, *not bold*, `code` and [a link](https://example.org)' + Chr(10) + '- one' + Chr(10) + '- two')
text.Write(' A word in ').Write('colour', 'accent-word').Put(Button('and a button'))
win.Content(Scroll(text))
```

It reads the common part of Markdown: bold, italic, struck, code, links, lists, quotes, headings. The text can be
selected and copied.

![examples/chat.xpr](pictures/chat.png)

## Charts

```pascal
var win := Window('Charts', 700, 400)
win.Content(Column([
  Chart(['Mon', 'Tue', 'Wed']).Bars('Runs', [12.0, 19, 7]).Bars('Errors', [2.0, 1, 4]).Grow(),
  Chart().Line('Memory', [10.0, 12, 11, 15]).Keep(500).Limit('Most', 20).Grow()
]))
```

`Line`, `Area`, `Bars` and `Dots`, with `.Stacked()`. The mouse shows the numbers, and the menu copies them. `Push([..])`
adds a point from any thread, and `Keep(500)` drops the oldest.

![Charts](pictures/charts.png)

## Other windows

```pascal
var win := Window('Main', 500, 300)
win.Framed(TitleBar('Main', [Input().Hint('Search').Css('width: 200')]), Text('My own frame'))

var tools := ToolWindow('Tools', 160, 240, win)      // stays above its owner
var box := Overlay(220, 60).PlaceAt(100, 100)        // no frame, on top, one can see through it
box.ClicksPass()                                     // and the mouse goes through it, too
box.Content(Text('Score: 12').Css('color: white; back: #000000A0; radius: 8; pad: 10'))
```

`win.State := EWindowState.FullScreen`, `win.Hide()`, `win.Show()`, `win.MoveTo(x, y)`, `win.Desk` for the screen it is
on. Coordinates on the screen are pixels, so they fit what a program finds there.

`TrayIcon('bell', 'My program', [open, Separator(), quit])` puts an icon beside the clock, with `OnClick`,
`Message(title, text)` and a menu. `Notify(title, text)` shows a notice of the system without an icon.

## A control of your own

A class that overrides what it needs:

```pascal
type
  TDot = class(TWidget)
    var Level: Double

    @override
    func Measure(maxWidth: Double): TPoint       // how large it wants to be
      return [40.0, 40.0]

    @override
    func Paint(c: TCanvas)                       // 0, 0 is its top left corner
      c.Circle(20, 20, 8 + 12 * self.Level, self.Color('accent'))

    @override
    func Input(e: TInputEvent)                   // e.Pos is in the control
      if e.Kind = EEvent.MouseDown then
        self.Animate(200, lambda(part: Double)   // from 0 to 1
          self.Level := part
          self.Repaint())
        e.Handled := True

    @override
    func Describe(s: TSpoken)                    // for a screen reader
      s.Role := 'button'
      s.Name := 'Dot'

var win := Window('Dot', 200, 120)
win.Content(Row([new TDot(), new TDot()]))
```

- **In a theme** it is `dot`, the name of the class. Background, border, padding and shadow come from there.
- **`Repaint`** when it looks different, **`Relayout`** when it has another size.
- **`Arrange`** gives the controls inside of it their places, with `kid.Place(x, y, w, h)`.
- **A control has what it uses:** timers of `self.Every` end with it, and so does a job with `ForControl(self)`.
- **Without a class:** `win.OnPaint(f)` and `win.OnInput(f)` are for a window that is painted by hand.

**Screen readers** read the controls of the toolkit by themselves, and a control of your own when it has `Role`, or
`Describe`. An `IconButton` is read by its tip, and a field by the text before it.

## Tests without a screen

A window can be painted into an image, and the mouse, the keyboard and the clock can be made up. This needs no
display:

```pascal
var win := Window('Test', 300, 200)
var pressed := 0
var button := Button('Go').OnClick(lambda()
  pressed += 1)
var field := Input()
win.Content(Column([button, field]))
win.Render(1)
win.Click(button)
win.Click(field)
win.TypeText('abc')
win.Key('Ctrl+Z')
win.Advance(500)                                  // half a second goes by
print pressed, field.Text
win.Render(2).Save('test.png')                    // as on a screen with 200%
```

## Good to know

- **Starting takes a moment.** All of it is compiled with your script: about 2.3 seconds on the machine it was written on, 1.3 with
  `--unit-cache=<folder>` (`UnitCacheDir` of `TExpress` in a host). A script that needs few controls can import fewer files, such as
  `system/ui/controls.xpr`, and starts in about one second.
- **In a host** such as an editor for scripts, `Stop` ends the windows too. On macOS windows need the main thread of the
  program: the host calls the script in another thread and has `RunOnMainThread` served, see the README.
- **An error in a callback** ends the script with its message, like any other. `OnUnhandled(f)` gets them instead.
- **Linux** uses X11. On a Wayland desktop it runs through XWayland. Overlays stay where they are put, but Wayland does not
  tell where the windows of other programs are. An icon beside the clock needs a panel that shows those, which GNOME has as an
  extension.
- **macOS** (ARM64) is written, and has not run on a Mac yet.
- **Not there yet:** a caret that follows right-to-left text in its own direction, input methods that show their text in the
  line, the pressure of a pen on Linux, and printing.
