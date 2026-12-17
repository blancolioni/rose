# 66. User interfaces in HTML and CSS, loaded into a tree of controls

- **Status:** Accepted
- **Date:** 2026-12-16
- **Related:** #1668 (this decision), project 54 (Display server), [ADR 0022](0022-display-server.md) (the display server: clients draw their own surfaces), [ADR 0025](0025-shared-regions.md) (shared regions), [ADR 0045](0045-opening-files-by-name.md) (opening files by name), [ADR 0050](0050-the-library-directory.md) (the library directory), [ADR 0051](0051-display-configuration.md) (display configuration), [ADR 0058](0058-the-toolbar.md) (the toolbar), [ADR 0059](0059-scripted-layouts.md) (trellis never evaluates a client's text), [ADR 0062](0062-library-roles.md) (library roles), #1554 (line editing)
- **Amended by:** #1671, where a page may say that it is UTF-8 and name its language, an image may have a text alternative, and the subset of CSS has `auto`, `none` and `currentcolor` where CSS gives them (sections 2 and 3); #1673, where layout is simpler than CSS's in four places (section 3); #1675, where a window on a surface is a `Rose.UI.Windows.Window`, built only for Rose, and a page takes its events as values on any host (section 6)

## Context

A program with a window gets a `Screens.Surface` (ADR 0022): a buffer of XRGB pixels that it shares with the display server, and a stream of events (keys, pointer, focus, size, wheel, close). Everything on the surface is the client's to draw. Today that means drawing pixels by hand with `Rose.Drawing`, and text one 8 by 16 cell at a time with `Rose.Drawing.Text`. `window-terminal` and `dial` do this, and both are a single kind of thing on the whole surface.

A program that wants buttons, text fields, lists and labels has nothing to build them from. Each such program would otherwise carry its own layout arithmetic, hit testing, focus handling and drawing, and their windows would look and behave differently.

GTK separates the design of a window from the program behind it. A designer writes a description of the window in XML (Glade's format), and `GtkBuilder` reads it at run time into a tree of widgets. The program looks widgets up by their `id`, and connects its handlers to them by name. The window can change without the code changing.

HTML and CSS already do the same two jobs: HTML describes a tree of elements, and CSS says how they look and where they go. They are known to most people who will write a window. Editors check them, and a browser shows them. Both are far larger than a toolkit needs, though: a browser's layout engine is millions of lines.

## Decision

### 1. A window is described by an HTML file, and loaded into a tree of controls

- **A library, `Rose.UI`, reads an HTML document into a tree of controls,** one control for each element, as `GtkBuilder` reads a Glade file into widgets. It reads the CSS that the document names, works out each control's style, lays the tree out in the surface's size, and draws it into the surface's buffer.
- **The program finds controls by `id`:**

  ```ada
  Page   : Rose.UI.Pages.Page;
  Title  : Rose.UI.Controls.Text_Input;
  ...
  Page.Load ("//library/notes/notes.html");
  Title := Page.Text_Input ("title");
  Title.Set_Text ("Untitled");
  ```

  Asking for an `id` that the page doesn't have, or one whose element is another kind of control, raises an exception. A page and its program can't drift apart without the first run saying so.
- **The page can also be loaded from a string,** as `gtk_builder_add_from_string` does, for a program that carries its own page, and for tests.
- **A program can add to the tree at run time,** from an HTML fragment, under a control that it names. A list of notes grows by one `<option>` for each note.
- **The tree lives in the program's memory.** A checkpoint saves it with the rest of the process, and a restore brings the window back as it was, with what was typed into it. Nothing is written out or read back to do this.

### 2. Plain HTML names, in a strict subset

Every element and attribute that `Rose.UI` reads is HTML's own, with its HTML meaning. A page that `Rose.UI` loads is a valid HTML document, so an editor can check it and a browser can show it.

| Element | Control |
|---|---|
| `<html>`, `<head>`, `<body>` | the document; `<body>` is the root control |
| `<title>` | the window's title, for when surfaces have one |
| `<link rel="stylesheet" href="...">`, `<style>` | the page's CSS (section 3) |
| `<div>`, `<section>`, `<header>`, `<footer>`, `<nav>`, `<main>` | a container |
| `<p>`, `<h1>` to `<h3>`, `<span>`, `<b>`, `<i>`, `<br>` | text |
| `<label for="...">` | text; a click on it focuses the control it names |
| `<button>` | a button |
| `<input type="text">`, `<input type="password">` | a one-line text field, edited with `Rose.Line_Editors` (#1554) |
| `<input type="checkbox">`, `<input type="radio" name="...">` | a check box, a radio button in a group |
| `<textarea>` | a text area of several lines |
| `<select>`, `<option>` | a drop-down list, or with `size="N"` a list box of N rows |
| `<progress value="..." max="...">` | a progress bar |
| `<img src="...">` | a QOI image (`Rose.Images.QOI`, ADR 0051) |
| `<canvas width="..." height="...">` | pixels that the program draws, with `Rose.Drawing` |

The attributes are `id`, `class`, `style`, `disabled`, `hidden`, `title`, `data-action` (section 4), and those that an element above names, with `value`, `checked`, `selected`, `placeholder` and `maxlength` on the controls that have them.

- **The syntax is strict.** Every element that isn't void is closed (`<p>...</p>`, never a bare `<p>`). Void elements (`<br>`, `<img>`, `<input>`, `<link>`) may be written `<input>` or `<input/>`. Attribute values are quoted, except that `disabled`, `checked`, `selected` and `hidden` may stand alone. HTML's error recovery, which mends a broken document into some tree, is not implemented: a page means exactly what it says.
- **An element or attribute outside the subset is refused,** and the load raises an exception naming the file, the line and the name. A browser ignores what it doesn't know, which hides a mistake until someone notices the window looks wrong.
- **Text is UTF-8,** with the entities `&amp;`, `&lt;`, `&gt;`, `&quot;`, `&nbsp;` and numeric ones (`&#233;`, `&#xE9;`). The font has glyphs for Latin-1 only (`Rose.Drawing.Text.Font`), and draws any other character as a box until there is a font with more.
- **`<canvas>` is Rose's way out of the subset.** A control that the page can't describe, such as a graph or a game board, is a canvas, and the program draws it, then tells the page which part changed. The page draws everything around it, and sends the canvas's pointer and key events to the program's handler.

Amended by #1671. Most HTML files, and every validator, expect a page to say what it is written in, and an image to have a text alternative, so the subset has them too:

- **`<meta charset="utf-8">`** may be in `<head>`, and no other `<meta>`: a page is UTF-8 whether it says so or not.
- **`<html lang="...">`** names the page's language.
- **`<img alt="...">`** is the image's text alternative.

### 3. A subset of CSS

- **Selectors:** `*`, type (`button`), `.class`, `#id`, compounds of these (`button.primary`), descendant (`nav a`) and child (`ul > li`) combinators, lists separated by commas, and the pseudo-classes `:hover`, `:focus`, `:active`, `:disabled` and `:checked`. Specificity and the order of rules work as in CSS.
- **Where styles come from, lowest first:** the library's default stylesheet (section 5), the page's `<link>` and `<style>` elements in document order, and each element's `style` attribute. There is no `!important`.
- **Properties:**

  | Kind | Properties |
  |---|---|
  | Box | `width`, `height`, `min-width`, `min-height`, `max-width`, `max-height`, `margin`, `padding`, `border`, `border-width`, `border-style` (`solid`, `none`), `border-color`, and their `-top` and other sides |
  | Layout | `display` (`block`, `flex`, `none`), `flex-direction` (`row`, `column`), `justify-content`, `align-items`, `align-self`, `flex-grow`, `flex-shrink`, `flex-basis`, `gap`, `overflow` (`visible`, `hidden`, `auto`) |
  | Text | `color`, `font-weight` (`normal`, `bold`), `font-style` (`normal`, `italic`), `text-align`, `white-space` (`normal`, `pre`) |
  | Other | `background-color`, `cursor` (`default`, `text`, `crosshair`, `wait`: the surface's `Cursor_Shape`s), `visibility` |

- **Values:** lengths in `px`, `0`, and percentages of the containing block for widths and heights. Colours as `#rgb`, `#rrggbb`, `rgb(r, g, b)`, CSS's sixteen basic colour names, and `transparent`.
- **`display: block`** stacks the children from the top, each as wide as its parent, as in CSS. Text and inline elements inside a block flow as lines, wrapped between words. A block whose children are both text and blocks gives each run of text a block of its own, as CSS's anonymous blocks do.
- **`overflow: auto` scrolls,** with a scroll bar that the library draws, moved by the wheel, by dragging it, and by the focus moving to a control that is out of sight.
- **Bold is drawn by striking each glyph twice,** a pixel apart, and italic by slanting it, because there is one font (section 7).
- **A declaration outside the subset is dropped, with a warning.** CSS itself drops what it can't read, and a stylesheet stays usable when a declaration is only for browsers. `Load` returns the warnings, and the host tests treat any warning as a failure.
- **Not in the subset:** `position`, `float`, `grid`, `transform`, transitions and animations, `@media`, `@import`, `@font-face`, `::before` and `::after`, custom properties, and units other than `px` and `%`.

Amended by #1671. Some properties need a keyword that CSS gives them, so the subset has these too:

- **`auto`** for `width`, `height`, `min-width`, `min-height`, `flex-basis` and the margins. It is their initial value, and `margin: auto` is how a flex item is centred or pushed to one end.
- **`none`** for `max-width` and `max-height`, their initial value.
- **`currentcolor`** as a colour: the element's own `color`. It is what `border` gives a border whose colour it doesn't name.

Amended by #1673. Layout is simpler than CSS's in four places, each of which a page can work around:

- **Controls are boxes in the lines of text,** as `display: inline-block` makes them in CSS, since the subset has no `inline-block`. A button and a field side by side are on one line, and `display: flex` makes any element a block.
- **Inline elements have no box of their own.** The margins, borders and padding of `<span>`, `<b>`, `<i>` and `<label>` are ignored, and their text is centred on the line with the controls beside it.
- **Margins don't collapse.** Two blocks one above the other are as far apart as both their margins.
- **A flex item's minimum size is its `min-width` or `min-height`, or 0,** where CSS's is its content's smallest size. An item shrinks until it reaches its minimum, and its text may then be cut.

### 4. Handlers are connected by name, never by script

- **A control's action is its `data-action`,** or its `id` if it has none. The program connects a handler to an action:

  ```ada
  Page.Connect ("save", On_Save'Access);
  ```

  Several controls can share an action, such as a menu item and a button that both save.
- **Each kind of control has the events a program would want of it:** a button is clicked, a text field's text changes or Enter is pressed in it, a check box or radio button changes, a selection changes, a canvas gets pointer and key events. A handler gets the control and the event.
- **`onclick` and the other `on` attributes are refused.** In HTML their values are JavaScript, and `Rose.UI` never runs text from a page, for the reason ADR 0059 gives for trellis: the page is data, and whoever can write it shouldn't be able to run code in the program. `data-*` attributes are HTML's own place for a program's data, and a browser ignores them.
- **The program changes controls through the tree:** text, values, `disabled`, `hidden`, and classes. Changing a class restyles the control and its descendants, lays out what moved, and draws what changed.

### 5. The library's files and the program's files

- **`Rose.UI` declares a library role (ADR 0062),** `UI.Html_Library : Files.Directory with Library => "UI.Html"`, for its default stylesheet, `//library/ui-html/default.css`. Every program that links the library declares the role, so `--help` shows that the program reads it.
- **The default stylesheet gives every control its look:** buttons, fields, the focus ring, scroll bars, and the colours of ADR 0051's display defaults. A page styles only what it wants to differ.
- **A program's pages and stylesheets are its package's files,** installed in `library/<package>` and opened through `Package_Library`, as `//library/<package>/...` (ADR 0062, section 4). A relative `href` or `src` in a page is relative to the page.
- **A page reads no file outside its program's reach.** `Rose.UI` opens files with the program's own caps (ADR 0045), so a page can name only what the program could open itself.

### 6. Input, focus and drawing

- **The page runs the surface's events.** `Page.Run (Surface)` reads events until the surface is closed, and calls the handlers. A program that is a server and can't wait in a `Read` gives each event to `Page.Handle` after its surface's signal (`Notify`), as ADR 0022, as amended by #653, describes.
- **Tab and Shift+Tab move the focus** among the controls that take it, in document order. Enter clicks a focused button, Space toggles a check box, and arrow keys move in a list box and among the radio buttons of a group. A pointer click focuses what it lands on. Keys reach the focused control as code points and named keys (`Rose.Keys`, #734).
- **A Size event lays the whole tree out again** in the new size, and draws it all. Any other change draws only the controls that changed, and tells the surface with `Damage`.
- **The surface's cursor follows the control under the pointer,** from its `cursor` property.
- **The same tree runs on any surface,** a tile or a toolbar surface (ADR 0058), at whatever size the display gives it.

Amended by #1675. A page is built and tested on the development host, where there is no surface, so the part that reads a surface is a separate type:

- **`Rose.UI.Windows.Window` is a `Page` with a surface,** and is built only for Rose. `Window.Run (Surface)` attaches to the surface, mapping its buffer, and reads events until the surface is closed, as `Page.Run (Surface)` above was to. A server calls `Window.Attach (Surface)`, then `Window.Handle_Events` after each of its surface's signals. `Window.Detach` lets the surface go.
- **`Page.Handle (Event)` takes an event as a value,** from `Rose.UI.Events`: a key, the pointer, the wheel, focus, a size or a close. A `Window` decodes the surface's events into these, and the host tests give them directly. Damage that a change leaves is collected by the page and sent to the surface by the `Window`.
- **There is a typed lookup for each kind of control:** `Button`, `Text_Input`, `Text_Area`, `Check_Box`, `Select_Box`, `Image` and `Canvas`, and `Element` for any element. The `<select>` lookup is `Select_Box`, since `select` is a reserved word in Ada.
- **A text field edits its value with `Rose.Line_Editors.Lines`,** the editing of one line that the terminal's line editor also uses, moved into a child package so that a field needs no terminal. A `<textarea>` edits several lines with the same operations, and moves between lines with the up and down arrows.

### 7. One font, for now

`Rose.Drawing.Text.Font` is the only font: Spleen, 8 by 16 pixels, Latin-1. Until there is another:

- **`font-family` and `font-size` are accepted only as `monospace` and `16px`,** and any other value is dropped with a warning (section 3), so that a stylesheet already says what it means when there are fonts.
- **Text is measured in cells:** a line is 16 pixels high, and each character 8 pixels wide. Layout code asks the font for widths, never multiplies by 8 itself, so a proportional font later changes no layout code.

### 8. On the host, too

`Rose.UI` builds for `--target host`. Its tests there load pages from strings, lay them out at fixed sizes, and check the boxes, and draw them into a buffer and check its pixels, as `Rose.Drawing`'s tests do. On Rose, test-screen checks a demonstration page drawn on a real surface.

## Consequences

- **A program with a window is mostly a page and a few handlers.** The layout, focus, input and drawing are the library's, and every program's controls look and behave alike.
- **Windows can be designed without the code,** in any HTML editor, and previewed in a browser, which shows them close to how Rose does. It isn't exact: a browser uses its own fonts and default styles unless the page links Rose's default stylesheet, and the default stylesheet should be written so that linking it in a browser gives the same look.
- **A page that loads on Rose is valid HTML, but most valid HTML won't load on Rose.** Pages are written for Rose, and the refusal names what is wrong.
- **Programs link a larger library.** The parser, the cascade, the layout and the controls are code in every program that has a window. They are shared code, not a shared process, so a fault in one window's page can't affect another's.
- **The window survives a checkpoint with no work by the program,** because the tree is the program's memory.
- **The default stylesheet is the system's look,** in one installed file.

## Alternatives considered

- **A vocabulary of Rose's own, in XML,** as Glade has (`<window>`, `<entry>`, `<listbox>`). It could say exactly what Rose's controls are, but no editor or browser would know it, and everyone would learn it new. HTML's names cover the common controls, and `<canvas>` covers the rest.
- **Building windows in Ada,** as Turbo Vision and the AdaVision port (after 0.4.0) do. The layout is then code: changing a window means rebuilding the program, and the window can't be seen without running it.
- **Describing windows in a script,** in Raven or Leander. A script is a program, where a page is data that can't run anything. A program that wants to compute its window can still add fragments to the tree (section 1).
- **A full HTML and CSS engine,** ported from a browser. It would load any page, but the HTML and CSS specifications are far beyond what a window needs, and a large engine in every program with a window is a large risk in every such program.
- **HTML's error recovery and lenient parsing.** It would load more pages, but it mends mistakes silently, and it is much of the size of an HTML parser.
- **Controls drawn by the display server,** as in Windows's `USER` or an X server with a toolkit inside it. ADR 0022 puts drawing in clients: the server would have to know every control, and a bug in one would be in every window.
- **`onclick` attributes naming handlers.** A browser would run their values as script. `data-action` is inert in a browser and in Rose.
- **CSS grid,** in place of or beside flex. Flex covers rows, columns and forms. Grid can come later without changing a page that doesn't use it.

## Open questions

- **Fonts:** proportional fonts, sizes, and characters beyond Latin-1, which section 7 waits for.
- **A user's own stylesheet,** a theme over the default one, perhaps from the user's `//state` as ADR 0060 layers a package's files.
- **Tables:** `<table>` layout is large. Flex rows may be enough for forms and lists.
- **Dialogs and more windows:** a second page on a second surface, and how a program asks for one.
- **The clipboard,** for copying between text fields of different programs.
- **`tabindex`,** to change the focus order.
- **Scaling** for displays with many pixels to the inch.

## Implementation

1. The HTML and CSS parsers, to the subsets of sections 2 and 3, with their refusals and warnings, and host tests.
2. The cascade: each control's style from the default stylesheet, the page's CSS and `style` attributes, with host tests.
3. Layout: blocks, flex, wrapped text and scrolling, with host tests that check boxes.
4. Drawing, with `Rose.Drawing` and the font, into a buffer, with host tests that check pixels.
5. The controls, focus, keys, the pointer and handlers, with `Rose.Line_Editors` in the text fields.
6. The library role and the default stylesheet, installed in `library/ui-html`.
7. A demonstration command with a page, a test-screen check of it, and a book chapter on writing a window.
