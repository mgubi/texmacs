
/******************************************************************************
* MODULE     : TMView.mm
* DESCRIPTION: Main TeXmacs view
* COPYRIGHT  : (C) 2007  Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#import "TMView.h"

#include "converter.hpp"
#include "message.hpp"

#include "ns_utilities.h"
#include "ns_renderer.h"
#include "ns_gui.h"
#include "scheme.hpp"
#include "MacOS/mac_images.h"
#include "editor.hpp"

//extern bool ns_update_flag;
//extern int time_credit;
//extern int timeout_time;

hashmap<int,string> nskeymap("");

static int ns_wheel_over_bar (NSScrollView* sv, NSEvent* event, int step,
                              qt_wheel_axis& x, qt_wheel_axis& y);

@interface TMView (Private)
- (void) focusIn;
- (void) focusOut;
- (BOOL) scrollLikeQt: (NSEvent*) event;
@end

/******************************************************************************
* Dropped documents (see QTMWidget::dropEvent)
******************************************************************************/

int drop_payload_serial= 0;
hashmap<int,tree> payloads;

static int
ns_drop_payload (tree doc) {
  int ticket= drop_payload_serial++;
  payloads (ticket)= doc;
  return ticket;
}

static void
ns_pretty_image_size (int ww, int hh, string& w, string& h) {
  // As qt_pretty_image_size: in points, or the width of a paragraph
  SI pt = get_current_editor()->as_length ("1pt");
  SI par= get_current_editor()->as_length ("1par");
  if (ww <= 0 || hh <= 0 || ww * pt > par) { w= "1par"; h= ""; }
  else { w= as_string (ww) * "pt"; h= as_string (hh) * "pt"; }
}

static tree
ns_raw_image (NSData* data, string format, int ww, int hh) {
  string w= "", h= "";
  if (ww > 0) ns_pretty_image_size (ww, hh, w, h);
  return tree (IMAGE, tree (RAW_DATA, string ((char*) [data bytes],
                                              (int) [data length]), format),
               w, h, "", "");
}

static tree
ns_dropped_document (NSPasteboard* pb) {
  tree doc (CONCAT);
  NSArray* urls= [pb readObjectsForClasses: [NSArray arrayWithObject: [NSURL class]]
                                   options: nil];
  if ([urls count] > 0) {
    for (NSURL* u in urls) {
      if ([u isFileURL]) {
        // NOTE: the name in the Cork encoding, as in QTMWidget::dropEvent
        // (from_qstring): it is a string of the document, and the images
        // are read with cork_to_utf8 of their names (see mac_images.mm);
        // the UTF-8 bytes would give an empty image for a name like "é.png"
        // It names one file: a*b.png or a:b.png is not a pattern nor a
        // list of paths, which inserted it as text (#905)
        string name= from_nsstring ([u path]);
        string ext= locase_all (suffix (url_system_literal (name)));
        if (ext == "eps" || ext == "ps" || ext == "svg" || ext == "pdf" ||
            ext == "png" || ext == "jpg" || ext == "jpeg") {
          string w= "", h= "";
          int ww, hh;
          if (ext != "pdf" && ext != "ps" && ext != "eps" &&
              mac_image_size (url_system_literal (name), ww, hh))
            ns_pretty_image_size (ww, hh, w, h);
          doc << tree (IMAGE, name, w, h, "", "");
        }
        else doc << name;
      }
      else {
        // not a local file: a link to it
        string link= from_nsstring ([u absoluteString]);
        string label= link;
        NSString* txt= [pb stringForType: NSPasteboardTypeString];
        if (txt) {
          // the first line, if it is not blank, cut at a CR LF as well (#928)
          string first= dropped_link_label (from_nsstring_utf8 (txt));
          if (N(first) > 0) label= first;
        }
        doc << tree (HLINK, label, link);
      }
    }
  }
  else if ([pb dataForType: NSPasteboardTypePNG] ||
           [pb dataForType: NSPasteboardTypeTIFF]) {
    NSData* d= [pb dataForType: NSPasteboardTypePNG];
    if (!d) {
      NSBitmapImageRep* rep= [NSBitmapImageRep imageRepWithData:
                                [pb dataForType: NSPasteboardTypeTIFF]];
      d= [rep representationUsingType: NSBitmapImageFileTypePNG
                            properties: [NSDictionary dictionary]];
    }
    NSBitmapImageRep* rep= [NSBitmapImageRep imageRepWithData: d];
    doc << ns_raw_image (d, "png", (int) [rep size].width, (int) [rep size].height);
  }
  else if ([pb dataForType: NSPasteboardTypePDF])
    doc << ns_raw_image ([pb dataForType: NSPasteboardTypePDF], "pdf", 0, 0);
  else if ([pb stringForType: NSPasteboardTypeHTML]) {
    // read as a pasted HTML (#927, see get_selection in ns_gui.mm), with
    // its links, emphasis, lists..., or as its plain text in code: the
    // HTML and the text are given to dropped-object (kbd-handlers.scm),
    // which chooses by the mode where the drop lands
    NSString* txt= [pb stringForType: NSPasteboardTypeString];
    doc << compound ("dropped-html",
                     from_nsstring_utf8 (
                       [pb stringForType: NSPasteboardTypeHTML]),
                     txt ? from_nsstring_utf8 (txt) : string (""));
  }
  else if ([pb stringForType: NSPasteboardTypeString])
    // read as a pasted plain text (#918, see get_selection in ns_gui.mm):
    // utf8_to_cork of the whole text kept its newlines and tabs, which are
    // the dot accents and macrons of Cork
    doc << as_tree (call ("dropped-text", from_nsstring_utf8 (
                            [pb stringForType: NSPasteboardTypeString])));
  if (N(doc) == 1) return doc[0];
  if (N(doc) > 1) {
    tree sec (CONCAT, doc[0]);
    for (int i=1; i<N(doc); i++) sec << " " << doc[i];
    return sec;
  }
  return doc;
}

@implementation TMView

inline void
map (int code, string name)
{
  nskeymap(code) = name;
}

void
initkeymap () {
  map(0x0d,"return");
  map(0x09,"tab");
  map(0xf728,"backspace");
  map(0xf003,"enter");
  map(0x1b,"escape");
  map(0x20,"space");            // as Qt::Key_Space
  map(NSBackTabCharacter,"tab");  // shift-tab, as Qt::Key_Backtab
  map(NSEnterCharacter,"enter");  // the enter of the keypad, or fn-return
  map(0x7f,"backspace");
  
  map( NSUpArrowFunctionKey       ,"up" );
  map( NSDownArrowFunctionKey     ,"down" );
  map( NSLeftArrowFunctionKey     ,"left" );
  map( NSRightArrowFunctionKey    ,"right" );
  map( NSF1FunctionKey    ,"F1" );
  map( NSF2FunctionKey    ,"F2" );
  map( NSF3FunctionKey    ,"F3" );
  map( NSF4FunctionKey    ,"F4" );
  map( NSF5FunctionKey    ,"F5" );
  map( NSF6FunctionKey    ,"F6" );
  map( NSF7FunctionKey    ,"F7" );
  map( NSF8FunctionKey    ,"F8" );
  map( NSF9FunctionKey    ,"F9" );
  map( NSF10FunctionKey   ,"F10" );
  map( NSF11FunctionKey   ,"F11" );
  map( NSF12FunctionKey   ,"F12" );
  map( NSF13FunctionKey   ,"F13" );
  map( NSF14FunctionKey   ,"F14" );
  map( NSF15FunctionKey   ,"F15" );
  map( NSF16FunctionKey   ,"F16" );
  map( NSF17FunctionKey   ,"F17" );
  map( NSF18FunctionKey   ,"F18" );
  map( NSF19FunctionKey   ,"F19" );
  map( NSF20FunctionKey   ,"F20" );
  map( NSF21FunctionKey   ,"F21" );
  map( NSF22FunctionKey   ,"F22" );
  map( NSF23FunctionKey   ,"F23" );
  map( NSF24FunctionKey   ,"F24" );
  map( NSF25FunctionKey   ,"F25" );
  map( NSF26FunctionKey   ,"F26" );
  map( NSF27FunctionKey   ,"F27" );
  map( NSF28FunctionKey   ,"F28" );
  map( NSF29FunctionKey   ,"F29" );
  map( NSF30FunctionKey   ,"F30" );
  map( NSF31FunctionKey   ,"F31" );
  map( NSF32FunctionKey   ,"F32" );
  map( NSF33FunctionKey   ,"F33" );
  map( NSF34FunctionKey   ,"F34" );
  map( NSF35FunctionKey   ,"F35" );
  map( NSInsertFunctionKey        ,"insert" );
  map( NSDeleteFunctionKey        ,"delete" );
  map( NSHomeFunctionKey  ,"home" );
  map( NSBeginFunctionKey         ,"begin" );
  map( NSEndFunctionKey   ,"end" );
  map( NSPageUpFunctionKey        ,"pageup" );
  map( NSPageDownFunctionKey      ,"pagedown" );
  map( NSPrintScreenFunctionKey   ,"printscreen" );
  map( NSScrollLockFunctionKey    ,"scrolllock" );
  map( NSPauseFunctionKey         ,"pause" );
  map( NSSysReqFunctionKey        ,"sysreq" );
  map( NSBreakFunctionKey         ,"break" );
  map( NSResetFunctionKey         ,"reset" );
  map( NSStopFunctionKey  ,"stop" );
  map( NSMenuFunctionKey  ,"menu" );
  map( NSUserFunctionKey  ,"user" );
  map( NSSystemFunctionKey        ,"system" );
  map( NSPrintFunctionKey         ,"print" );
  map( NSClearLineFunctionKey     ,"clear" );
  map( NSClearDisplayFunctionKey  ,"cleardisplay" );
  map( NSInsertLineFunctionKey    ,"insertline" );
  map( NSDeleteLineFunctionKey    ,"deleteline" );
  map( NSInsertCharFunctionKey    ,"insert" );
  map( NSDeleteCharFunctionKey    ,"delete" );
  map( NSPrevFunctionKey  ,"prev" );
  map( NSNextFunctionKey  ,"next" );
  map( NSSelectFunctionKey        ,"select" );
  map( NSExecuteFunctionKey       ,"execute" );
  map( NSUndoFunctionKey  ,"undo" );
  map( NSRedoFunctionKey  ,"redo" );
  map( NSFindFunctionKey  ,"find" );
  map( NSHelpFunctionKey  ,"help" );
  map( NSModeSwitchFunctionKey    ,"modeswitch" );  
}


- (id) initWithFrame: (NSRect)frame {
  self = [super initWithFrame:frame];
  if (self) {
    // Initialization code here.
    wid = NULL;
    processingCompose = NO;
    workingText = nil;
    // NOTE: as the QTMWidget, the canvas follows the mouse and accepts drops
    NSTrackingArea* ta=
      [[[NSTrackingArea alloc] initWithRect: NSZeroRect
         options: NSTrackingMouseMoved | NSTrackingActiveInKeyWindow |
                  NSTrackingInVisibleRect
           owner: self userInfo: nil] autorelease];
    [self addTrackingArea: ta];
    [self registerForDraggedTypes:
       [NSArray arrayWithObjects: NSPasteboardTypeFileURL, NSPasteboardTypeURL,
                                  NSPasteboardTypePNG, NSPasteboardTypeTIFF,
                                  NSPasteboardTypePDF, NSPasteboardTypeHTML,
                                  NSPasteboardTypeString, nil]];
  }
  return self;
}

-(void) dealloc
{
  [self deleteWorkingText];
  [[NSNotificationCenter defaultCenter] removeObserver: self];
  [super dealloc];
}

- (void) setWidget: (widget_rep*) w
{
	wid = (simple_widget_rep*) w;
}

- (widget_rep*) widget
{
	return  (widget_rep*)wid;
}

/******************************************************************************
* Keyboard focus (see QTMWidget::focusInEvent and focusOutEvent)
******************************************************************************/

// NOTE: as a Qt widget, the canvas has the focus when it is the first
// responder of the key window; a canvas outside a window (the one of a
// hidden buffer) never has it

- (void) viewWillMoveToWindow: (NSWindow *)newWindow
{
  // NOTE: also when the window is released, after the events (#621)
  // query widget preferred size (each part on its own: an error there must
  // not keep the canvas from the notifications of its new window, #660)
  NS_ENTRY_BEGIN
  if (wid) {
    SI w = 0, h = 0;
    wid->handle_get_size_hint (w, h);
    [self setFrameSize: ns_safe_size (to_nssize (w, h),
                                      "-[TMView viewWillMoveToWindow:]")];
  }
  NS_ENTRY_END ("-[TMView viewWillMoveToWindow:] (size hint)")

  // the canvas which leaves its window loses the focus
  NS_ENTRY_BEGIN
  if (newWindow != [self window]) [self focusOut];
  NS_ENTRY_END ("-[TMView viewWillMoveToWindow:] (focus)")

  NS_ENTRY_BEGIN
  // register to receive the focus in/out notifications of the new window
  // (the only notifications which the canvas observes)
  NSNotificationCenter* nc= [NSNotificationCenter defaultCenter];
  [nc removeObserver: self];
  if (newWindow) {
    [nc addObserver: self selector: @selector(windowDidBecomeKey:)
               name: NSWindowDidBecomeKeyNotification object: newWindow];
    [nc addObserver: self selector: @selector(windowDidResignKey:)
               name: NSWindowDidResignKeyNotification object: newWindow];
  }
  NS_ENTRY_END ("-[TMView viewWillMoveToWindow:]")
}

// the window moved to a screen of another scale (or its scale changed): the
// canvas is repainted at the pixels of that screen (#989), the store being
// made again by the repaint (ns_simple_widget_rep::canvas_factor)
- (void) viewDidChangeBackingProperties
{
  [super viewDidChangeBackingProperties];
  if (!wid) return;
  // (also when the view is put in a window of the same scale: nothing then;
  // the update is asked for, not done here, since this may come within a
  // command which builds or switches views)
  NS_ENTRY_BEGIN
    ns_simple_widget_rep* w= (ns_simple_widget_rep*) wid;
    int f= w->canvas_factor ();
    if (w->factor > 0 && f != w->factor) {
      if (getenv ("TEXMACS_NS_DEBUG_DRAW"))
        fprintf (stderr, "CANVAS backing %.1f (factor %d -> %d)\n",
                 [[self window] backingScaleFactor], w->factor, f);
      w->invalidate_all ();
      if (the_gui) the_gui->need_update ();
    }
  NS_ENTRY_END ("-[TMView viewDidChangeBackingProperties]")
}

- (void) viewDidMoveToWindow
{
  [super viewDidMoveToWindow];
  // NOTE: the canvas which comes in a window where nothing has the focus
  // takes it (the canvas of a new window is put in it before the window
  // exists, when it cannot become the first responder): as a Qt canvas,
  // which has the focus by default
  NSWindow* w= [self window];
  if (w && ([w firstResponder] == w || [w firstResponder] == nil))
    [w makeFirstResponder: self];
}

// (the notifications of the window: also when another application or the
// program orders the windows, not only in an event)
- (void) windowDidBecomeKey: (NSNotification*) n
{
  (void) n;
  NS_ENTRY_BEGIN
    if ([[self window] firstResponder] == self) [self focusIn];
  NS_ENTRY_END ("-[TMView windowDidBecomeKey:]")
}

- (void) windowDidResignKey: (NSNotification*) n
{
  (void) n;
  NS_ENTRY_BEGIN
    [self focusOut];
  NS_ENTRY_END ("-[TMView windowDidResignKey:]")
}

- (BOOL) becomeFirstResponder
{
  BOOL ok= [super becomeFirstResponder];
  if (ok && [[self window] isKeyWindow]) [self focusIn];
  return ok;
}

- (BOOL) resignFirstResponder
{
  BOOL ok= [super resignFirstResponder];
  if (ok) [self focusOut];
  return ok;
}

- (void) focusIn
{
  if (hasFocus || !wid || ![self window]) return;
  hasFocus= YES;
  if (DEBUG_EVENTS) cout << "FOCUSIN" << LF;
  if (DEBUG_QT) debug_qt << "FOCUSIN: " << wid->type_as_string () << LF;
  the_gui->process_keyboard_focus (wid, true, texmacs_time ());
}

- (void) focusOut
{
  if (!hasFocus) return;
  hasFocus= NO;
  if (DEBUG_EVENTS)   cout << "FOCUSOUT" << LF;
  if (workingText) {
    // the text being composed by an input method is abandoned
    [[self inputContext] discardMarkedText];
    [self unmarkText];
  }
  if (wid) {
    if (DEBUG_QT) debug_qt << "FOCUSOUT: " << wid->type_as_string () << LF;
    the_gui -> process_keyboard_focus (wid, false, texmacs_time ());
  }
}

- (void) drawRect: (NSRect)rect
{
  // Copy the corresponding part of the backing store, which has
  // retina_factor pixels per point; the view is flipped, and so is the
  // backing store, so that the coordinates correspond directly
  if (!wid || !wid->has_store ()) return;
  static int dbg= -1;
  if (dbg < 0) dbg= (get_env ("TEXMACS_NS_DEBUG_DRAW") != "");
  if (dbg) fprintf (stderr, "DRAWRECT %.0f,%.0f %.0fx%.0f of %.0fx%.0f\n",
                    rect.origin.x, rect.origin.y, rect.size.width, rect.size.height,
                    [self bounds].size.width, [self bounds].size.height);
  // (the display of the windows comes after the events)
  NS_ENTRY_BEGIN
    wid->draw_backing_store (rect);
  NS_ENTRY_END ("-[TMView drawRect:]")
}

/******************************************************************************
* Keyboard (see QTMWidget::keyPressEvent and QTMKeyboardEvent)
******************************************************************************/

static string
ns_key_name (NSString* c) {
  // As QTMKeyboardEvent::computeUnicodeToCork: the character in the Cork
  // encoding, but without the brackets of the TeXmacs symbols, since the
  // keys are named in this way ("alpha" for <alpha>), except < and >
  if ([c length] == 0) return "";
  switch ([c characterAtIndex: 0]) {
    case 96:    return "`";
    case 168:   return "umlaut";
    case 180:   return "acute";
    case 0x300: return "grave";
    case 0x301: return "acute";
    case 0x302: return "hat";
    case 0x308: return "umlaut";
    case 0x33e: return "tilde";
    default: break;
  }
  string s= from_nsstring (c);
  int n= N(s);
  if (n >= 2 && s[0] == '<' && s[1] != '#' && s[n-1] == '>') s= s (1, n-1);
  if (s == "less") return "<";
  if (s == "gtr") return ">";
  return s;
}

static string ns_pending_key;  // the key of the event given to the input method

- (string) texmacsKey: (NSEvent*) theEvent
{
  // The name of the key for TeXmacs, or "" when the key is a character which
  // is left to the input method (as the text of the QKeyEvent in Qt)
  NSString *nss = [theEvent charactersIgnoringModifiers];
  NSEventModifierFlags mods = [theEvent modifierFlags];
  if ([nss length] == 0) return "";
  int key = [nss characterAtIndex:0];
  bool shift= (mods & NSEventModifierFlagShift) != 0;
  bool ctrl = (mods & NSEventModifierFlagControl) != 0;
  bool alt  = (mods & NSEventModifierFlagOption) != 0;
  bool cmd  = (mods & NSEventModifierFlagCommand) != 0;
  if (key == NSBackTabCharacter) shift= true;

  // NOTE: the modifiers in the order of the keyboard shortcuts of TeXmacs
  // ("M-A-C-S-x", see the wildcards of prefix-kbd.scm); command is "M-",
  // option "A-" and control "C-", as in the Qt interface on the Mac
  string modstr;
  if (ctrl) modstr= "C-" * modstr;
  if (alt)  modstr= "A-" * modstr;
  if (cmd)  modstr= "M-" * modstr;

  if (nskeymap->contains (key))
    // the special keys, with shift as a modifier
    return modstr * (shift? string ("S-"): string ("")) * nskeymap[key];
  if (ctrl || cmd)
    // the chords, with the character without the modifiers (but with the
    // shift, which is therefore not a modifier)
    return modstr * ns_key_name (nss);
  if (alt && key >= 32 && key < 128) {
    // As QTMKeyboardEvent::patchForMac: option with a key which does not
    // give an ASCII character is "A-x", but here only when "A-x" is
    // a shortcut, since the kernel only inserts the composed character
    // for the Qt interface (see edit_interface_rep::key_press); otherwise
    // the character (or the dead key) is left to the input method
    NSString* chs= [theEvent characters];
    int c= [chs length] == 1? [chs characterAtIndex: 0]: 0;
    if (c < 32 || c >= 128) {
      string r= "A-" * string ((char) key);
      if (call ("kbd-find-key-binding", r) != object (false)) return r;
    }
  }
  return "";
}

- (void)keyDown:(NSEvent *)theEvent
{
  if (!wid) return;

  static bool fInit = false;
  if (!fInit) {
    if (DEBUG_EVENTS)
      cout << "Initializing keymap\n";
    initkeymap();
    fInit= true;
  }

  string r= [self texmacsKey: theEvent];
  if (r != "" && ![self hasMarkedText]) {
    if (DEBUG_QT && DEBUG_KEYBOARD) debug_qt << "key press: " << r << LF;
    the_gui->process_keypress (wid, r, texmacs_time());
    return;
  }

  // The characters, and all the keys while an input method composes some
  // text (return commits it, escape cancels it, the arrows choose among
  // the candidates...), go to the input method; the keys which it does
  // not want come back in doCommandBySelector:
  ns_pending_key= r;
  [self interpretKeyEvents: [NSArray arrayWithObject: theEvent]];
  ns_pending_key= "";
}


static unsigned int
mouse_state (NSEvent* event, bool flag) {
  // As in the Qt interface on the Mac: the buttons which are pressed (and
  // the button of the event when flag is set, for the releases); control
  // and option emulate the right and middle buttons, but the modifiers are
  // passed anyway
  NSUInteger bstate= [NSEvent pressedMouseButtons];
  NSInteger b= -1;
  switch ([event type]) {
    case NSEventTypeLeftMouseDown: case NSEventTypeLeftMouseDragged:
      b= 0; flag= true; break;
    case NSEventTypeLeftMouseUp:
      b= 0; break;
    case NSEventTypeRightMouseDown: case NSEventTypeRightMouseDragged:
      b= 1; flag= true; break;
    case NSEventTypeRightMouseUp:
      b= 1; break;
    case NSEventTypeOtherMouseDown: case NSEventTypeOtherMouseDragged:
      b= [event buttonNumber]; flag= true; break;
    case NSEventTypeOtherMouseUp:
      b= [event buttonNumber]; break;
    default: break;
  }
  if (flag && b >= 0) bstate |= (1 << b);
  unsigned int i= 0;
  if (bstate & 1 ) i += 1;   // left
  if (bstate & 4 ) i += 2;   // middle
  if (bstate & 2 ) i += 4;   // right
  if (bstate & 8 ) i += 8;
  if (bstate & 16) i += 16;
  NSEventModifierFlags mods = [event modifierFlags];
  if (mods & NSEventModifierFlagControl) i = 1024 + 4;
  if (mods & NSEventModifierFlagOption)  i = 2048 + 2;
  if (mods & NSEventModifierFlagShift)   i += 256;
  if (mods & NSEventModifierFlagCommand) i += 4096;
  return i;
}

// a mouse state (mouse_state) with the modifiers m (QT_WHEEL_..., the
// latched ones of a wheel event) instead of those of the event
static unsigned int
wheel_mouse_state (unsigned int st, int m) {
  // the buttons: control and option made the right and middle buttons
  unsigned int i= st & 31;
  if (st & 1024) i= 0;
  if (st & 2048) i= 0;
  if (m & QT_WHEEL_META) i= 1024 + 4;
  if (m & QT_WHEEL_ALT)  i= 2048 + 2;
  if (m & QT_WHEEL_SHIFT) i += 256;
  if (m & QT_WHEEL_CONTROL) i += 4096;
  return i;
}

static string
mouse_decode (unsigned int mstate) {
  if      (mstate & 1 ) return "left";
  else if (mstate & 2 ) return "middle";
  else if (mstate & 4 ) return "right";
  else if (mstate & 8 ) return "up";
  else if (mstate & 16) return "down";
  return "unknown";
}

- (void) mouseDown: (NSEvent *)event
{
  if (wid) {
    NSPoint point = [[self superview] convertPoint: [event locationInWindow] fromView: nil];
    coord2 pt = from_nspoint (point);
    unsigned int mstate = mouse_state (event, false);
    string s = "press-" * mouse_decode (mstate);
    the_gui -> process_mouse (wid, s, pt.x1, pt.x2, mstate, texmacs_time ());
  }
}

- (void) mouseUp: (NSEvent *)event
{
  if (wid) {
    NSPoint point = [[self superview] convertPoint: [event locationInWindow] fromView: nil];
    coord2 pt = from_nspoint (point);
    unsigned int mstate = mouse_state (event, true);
    string s = "release-" * mouse_decode (mstate);
    the_gui -> process_mouse (wid, s, pt.x1, pt.x2, mstate, texmacs_time ());
  }
}

- (void) mouseDragged: (NSEvent *)event
{
  if (wid) {
    NSPoint point = [[self superview] convertPoint: [event locationInWindow] fromView: nil];
    coord2 pt = from_nspoint (point);
    unsigned int mstate = mouse_state (event, false);
    string s = "move";
    the_gui -> process_mouse (wid, s, pt.x1, pt.x2, mstate, texmacs_time ());
  }
}

- (void) rightMouseDown: (NSEvent *)event { [self mouseDown: event]; }
- (void) rightMouseUp: (NSEvent *)event { [self mouseUp: event]; }
- (void) rightMouseDragged: (NSEvent *)event { [self mouseDragged: event]; }
- (void) otherMouseDown: (NSEvent *)event { [self mouseDown: event]; }
- (void) otherMouseUp: (NSEvent *)event { [self mouseUp: event]; }
- (void) otherMouseDragged: (NSEvent *)event { [self mouseDragged: event]; }

- (void) mouseMoved: (NSEvent *)event
{
  if (wid) {
    NSPoint point = [[self superview] convertPoint: [event locationInWindow] fromView: nil];
    coord2 pt = from_nspoint (point);
    unsigned int mstate = mouse_state (event, false);
    string s = "move";
    the_gui -> process_mouse (wid, s, pt.x1, pt.x2, mstate, texmacs_time ());
  }
}

+ (BOOL) isCompatibleWithResponsiveScrolling { return NO; }

/******************************************************************************
* Gestures (see QTMWidget::gestureEvent)
******************************************************************************/

- (void) gesture: (string) s event: (NSEvent*) event data: (array<double>) data
{
  if (!wid) return;
  NSPoint point = [[self superview] convertPoint: [event locationInWindow] fromView: nil];
  coord2 pt = from_nspoint (point);
  the_gui->process_mouse (wid, s, pt.x1, pt.x2, 0, texmacs_time (), data);
}

- (void) magnifyWithEvent: (NSEvent*) event
{
  static double scale= 1.0;
  array<double> data;
  switch ([event phase]) {
  case NSEventPhaseBegan:
    scale= 1.0;
    [self gesture: "pinch-start" event: event data: data];
    break;
  case NSEventPhaseEnded:
  case NSEventPhaseCancelled:
    [self gesture: "pinch-end" event: event data: data];
    break;
  default:
    scale *= 1.0 + [event magnification];
    data << scale;
    [self gesture: "scale" event: event data: data];
  }
}

- (void) rotateWithEvent: (NSEvent*) event
{
  static double angle= 0.0;
  array<double> data;
  if ([event phase] == NSEventPhaseBegan) angle= 0.0;
  // NOTE: counterclockwise in Cocoa, clockwise in Qt
  angle -= [event rotation];
  data << angle;
  [self gesture: "rotate" event: event data: data];
}

- (void) swipeWithEvent: (NSEvent*) event
{
  array<double> data;
  if ([event deltaX] > 0) [self gesture: "swipe-left" event: event data: data];
  else if ([event deltaX] < 0) [self gesture: "swipe-right" event: event data: data];
  else if ([event deltaY] > 0) [self gesture: "swipe-up" event: event data: data];
  else if ([event deltaY] < 0) [self gesture: "swipe-down" event: event data: data];
}

/******************************************************************************
* Drag and drop (see QTMWidget::dropEvent)
******************************************************************************/

- (NSDragOperation) draggingEntered: (id<NSDraggingInfo>) sender
{
  (void) sender;
  return NSDragOperationCopy;
}

- (NSDragOperation) draggingUpdated: (id<NSDraggingInfo>) sender
{
  (void) sender;
  return NSDragOperationCopy;
}

- (BOOL) performDragOperation: (id<NSDraggingInfo>) sender
{
  // NOTE: a drop from another application does not come as an event
  if (!wid) return NO;
  BOOL done= NO;
  NS_ENTRY_BEGIN
    NSPoint point = [[self superview] convertPoint: [sender draggingLocation]
                                          fromView: nil];
    coord2 pt = from_nspoint (point);
    tree doc= ns_dropped_document ([sender draggingPasteboard]);
    if (N(doc) > 0) {
      int ticket= ns_drop_payload (doc);
      the_gui->process_mouse (wid, "drop", pt.x1, pt.x2, ticket, texmacs_time ());
      done= YES;
    }
  NS_ENTRY_END ("-[TMView performDragOperation:]")
  return done;
}

- (void) scrollWheel: (NSEvent *) event
{
  // As QTMWidget::wheelEvent: the wheel is sent to TeXmacs when it wants it,
  // command zooms, and otherwise the scroll view scrolls
  if (!wid) { [super scrollWheel: event]; return; }
  // (TEXMACS_NS_DEBUG_DRAW: when the event was made and when it is handled,
  // in ms of the clock of the events, that of CACurrentMediaTime, as the
  // SURFACE lines of the presents: the latency of the wheel, issue #988)
  static int dbg= -1;
  if (dbg < 0) dbg= (getenv ("TEXMACS_NS_DEBUG_DRAW") != NULL);
  if (dbg)
    fprintf (stderr, "WHEEL event %.3f now %.3f dy %.2f%s\n",
             [event timestamp] * 1000.0,
             [[NSProcessInfo processInfo] systemUptime] * 1000.0,
             (double) [event scrollingDeltaY],
             [event hasPreciseScrollingDeltas] ? " precise" : "");
  // what -[QNSView scrollWheel:] drops before any widget sees it (the end
  // of a gesture which a momentum follows): neither the capture nor the
  // zoom get it; the deltas of a cancelled gesture are zeroes
  bool qt= !ns_wheel_native ();
  if (qt && ns_wheel_dropped (event)) return;
  // over an overlay scroll bar of its scroll view (which lies over the
  // canvas): that bar scrolls, with no capture and no zoom, as in Qt
  if (qt) {
    NSScrollView* sv= [self enclosingScrollView];
    if (sv != nil && [sv documentView] == [self superview]) {
      int r= ns_wheel_over_bar (sv, event, 0, wheelX, wheelY);
      if (r == 1) return;
      if (r == 2) { [[sv nextResponder] scrollWheel: event]; return; }
    }
  }
  bool cancelled= qt && [event phase] == NSEventPhaseCancelled;
  bool precise= [event hasPreciseScrollingDeltas];
  int px= cancelled? 0: qt_wheel_mac_pixels ([event scrollingDeltaX], precise);
  int py= cancelled? 0: qt_wheel_mac_pixels ([event scrollingDeltaY], precise);
  if (as_bool (call ("wheel-capture?"))) {
    NSPoint point = [[self superview] convertPoint: [event locationInWindow] fromView: nil];
    coord2 pt = from_nspoint (point);
    // the pixel delta of the Qt port (a QPoint): for a mouse wheel, 20
    // points a line
    coord2 wh = from_nspoint (NSMakePoint (px, py));
    array<double> data;
    data << ((double) wh.x1) << ((double) wh.x2);
    // (with the modifiers of the gesture during its momentum, as the
    // wheel_state of the Qt port reads those of the event)
    unsigned int st= mouse_state (event, false);
    if (qt) st= wheel_mouse_state (st, ns_wheel_mods (event));
    the_gui->process_mouse (wid, "wheel", pt.x1, pt.x2,
                            st, texmacs_time (), data);
  }
  else if (qt ? qt_wheel_zooms (ns_wheel_mods (event))
              : ([event modifierFlags] & NSEventModifierFlagCommand) != 0) {
    // as QTMWidget::wheelEvent (Qt 6): command alone (control for Qt), with
    // the modifiers of the gesture during its momentum; by the pixel delta,
    // else the angle
    int ax= cancelled? 0: qt_wheel_mac_angle ([event scrollingDeltaX],
                                              [event deltaX], precise);
    int ay= cancelled? 0: qt_wheel_mac_angle ([event scrollingDeltaY],
                                              [event deltaY], precise);
    double f= qt_wheel_zoom (px, py, ax, ay);
    if (f == 0) return;
    call (f > 0? "zoom-in": "zoom-out", object (fabs (f)));
  }
  else if (![self scrollLikeQt: event]) [super scrollWheel: event];
}

// The wheel scrolls the document as in the Qt port (wheel_steps.hpp, issue
// #971): a notch of a mouse wheel scrolls three single steps of the view (a
// sixteenth of it plus a point) at once, whatever the acceleration, where
// NSScrollView scrolled a line of 10 points; a trackpad an angle delta of
// twice its scrolling delta, the system momentum included, without the
// elastic bounce of AppKit. At the end of the document the event goes to
// the views around the scroll view (a scroll view of the side tools, of a
// dialog), as Qt passes an event which the scroll bar ignores to the
// parent. A canvas which is not the document of a scroll view of its own
// (a box widget, a canvas in the side tools or in a scrollable widget)
// does not scroll: the views around it get the event, as a QTMWidget
// without a scroll range ignores it and its parent QScrollArea scrolls by
// its own steps (TMScrollAreaView). TEXMACS_NS_WHEEL=native leaves it to
// AppKit.
- (BOOL) scrollLikeQt: (NSEvent*) event
{
  if (ns_wheel_native ()) return NO;
  NSScrollView* sv= [self enclosingScrollView];
  if (sv == nil || [sv contentView] == nil ||
      [sv documentView] != [self superview]) {
    [[self nextResponder] scrollWheel: event];
    return YES;
  }
  if (!ns_wheel_like_qt (sv, event, 0, wheelX, wheelY))
    [[sv nextResponder] scrollWheel: event];
  return YES;
}

- (BOOL) isFlipped
{
  return YES;
}

- (BOOL) isOpaque
{
  return NO;  // the parts which TeXmacs does not paint are transparent
}

- (void) resizeWithOldSuperviewSize: (NSSize)oldBoundsSize
{
  [super resizeWithOldSuperviewSize: oldBoundsSize];
  // (in a layout of the window, which may come after the events)
  NS_ENTRY_BEGIN
  if (wid)  {
    NSSize size = [self bounds].size;
    coord2 s = from_nssize (size);
    the_gui -> process_resize (wid, s.x1, s.x2);
  }
  NS_ENTRY_END ("-[TMView resizeWithOldSuperviewSize:]")
}

- (BOOL) acceptsFirstMouse: (NSEvent*) event
{
  // NOTE: a click in an inactive window also positions the cursor, as in
  // the Qt interface
  (void) event;
  return YES;
}

- (BOOL) acceptsFirstResponder
{
	return YES;
}

- (void) deleteWorkingText
{ 
  if (workingText == nil)
    return;
  [workingText release];
  workingText = nil;
  processingCompose = NO;
}

#pragma mark NSTextInputClient protocol implementation

// NOTE: as in QTMWidget::inputMethodEvent, the text being composed by an
// input method is sent to TeXmacs as a key "pre-edit:<pos>:<text>", and the
// composed text as ordinary keys

static NSString*
plain_string (id s) {
  return [s isKindOfClass: [NSAttributedString class]]? [s string]: s;
}

- (void) sendPreEdit: (NSString*) str position: (NSUInteger) pos
{
  if (!wid) return;
  string r= "pre-edit:";
  if ([str length] > 0)
    r= r * as_string ((int) pos) * ":" * from_nsstring (str);
  if (DEBUG_QT && DEBUG_KEYBOARD) debug_qt << "key press: " << r << LF;
  the_gui->process_keypress (wid, r, texmacs_time ());
}

- (void) insertText: (id) aString replacementRange: (NSRange) replacementRange
{
  (void) replacementRange;
  // NOTE: the input methods (the Character Viewer, the dictation) may
  // insert their text outside of a key event
  NS_ENTRY_BEGIN
  NSString *str= plain_string (aString);
  if (workingText) {
    [self deleteWorkingText];
    [self sendPreEdit: @"" position: 0];
  }
  processingCompose = NO;
  if (!wid) return;
  for (NSUInteger i=0; i<[str length]; i++) {
    NSString* c= [str substringWithRange: [str rangeOfComposedCharacterSequenceAtIndex: i]];
    i += [c length] - 1;
    string s= ns_key_name (c);
    if (DEBUG_QT && DEBUG_KEYBOARD) debug_qt << "key press: " << s << LF;
    the_gui->process_keypress (wid, s, texmacs_time ());
  }
  NS_ENTRY_END ("-[TMView insertText:replacementRange:]")
}

- (void) doCommandBySelector: (SEL) aSelector
{
  // NOTE: the keys with a command are handled in keyDown:, but those which
  // an input method which is composing some text does not want are sent
  // to TeXmacs here
  (void) aSelector;
  NS_ENTRY_BEGIN
  if (wid && ns_pending_key != "") {
    if (DEBUG_QT && DEBUG_KEYBOARD) debug_qt << "key press: " << ns_pending_key << LF;
    string key= ns_pending_key;
    ns_pending_key= "";
    the_gui->process_keypress (wid, key, texmacs_time ());
  }
  NS_ENTRY_END ("-[TMView doCommandBySelector:]")
}

- (void) setMarkedText: (id) aString selectedRange: (NSRange) selRange
      replacementRange: (NSRange) replacementRange
{
  (void) replacementRange;
  NSString *str= plain_string (aString);
  [self deleteWorkingText];
  if ([str length] > 0) {
    workingText = [str copy];
    processingCompose = YES;
  }
  NS_ENTRY_BEGIN
    [self sendPreEdit: str position: selRange.location];
  NS_ENTRY_END ("-[TMView setMarkedText:selectedRange:replacementRange:]")
}

- (void) unmarkText
{
  [self deleteWorkingText];
  NS_ENTRY_BEGIN
    [self sendPreEdit: @"" position: 0];
  NS_ENTRY_END ("-[TMView unmarkText]")
}

- (BOOL) hasMarkedText
{
  return workingText != nil;
}

- (NSRange) markedRange
{
  return workingText != nil
    ? NSMakeRange (0, [workingText length]) : NSMakeRange (NSNotFound, 0);
}

- (NSRange) selectedRange
{
  return NSMakeRange (NSNotFound, 0);
}

- (NSAttributedString *) attributedSubstringForProposedRange: (NSRange) range
                                                 actualRange: (NSRangePointer) actualRange
{
  (void) range; (void) actualRange;
  return nil;
}

- (NSArray*) validAttributesForMarkedText
{
  return [NSArray array];
}

- (NSRect) firstRectForCharacterRange: (NSRange) range
                          actualRange: (NSRangePointer) actualRange
{
  // The cursor on the screen, for the windows of the input methods
  (void) range; (void) actualRange;
  NSPoint p= wid? wid->cursor_pos: NSZeroPoint;
  NSRect r= [[self superview] convertRect: NSMakeRect (p.x, p.y, 1, 16) toView: nil];
  return [self window]? [[self window] convertRectToScreen: r]: r;
}

- (NSUInteger) characterIndexForPoint: (NSPoint) point
{
  (void) point;
  return NSNotFound;
}

@end

/******************************************************************************
* Test aid (see TEXMACS_NS_DROP in ns_gui.mm)
******************************************************************************/

void
ns_test_drop (NSView* v, NSString* path) {
  // Drop the file on the middle of the visible part of the canvas v
  if (![v isKindOfClass: [TMView class]]) return;
  TMView* tv= (TMView*) v;
  if (![tv widget]) return;
  NSPasteboard* pb= [NSPasteboard pasteboardWithUniqueName];
  [pb clearContents];
  [pb writeObjects: [NSArray arrayWithObject: [NSURL fileURLWithPath: path]]];
  NSRect r= [tv frame];
  NSPoint point= NSMakePoint (NSMidX (r), NSMidY (r));
  coord2 pt = from_nspoint (point);
  tree doc= ns_dropped_document (pb);
  int ticket= ns_drop_payload (doc);
  the_gui->process_mouse ((ns_simple_widget_rep*) [tv widget], "drop",
                          pt.x1, pt.x2, ticket, texmacs_time ());
  [pb releaseGlobally];
}

/******************************************************************************
* The wheel of the Qt port (issue #971)
******************************************************************************/

bool
ns_wheel_native () {
  static int native= -1;
  if (native < 0) {
    const char* v= getenv ("TEXMACS_NS_WHEEL");
    native= (v != NULL && strcmp (v, "native") == 0);
  }
  return native == 1;
}

// does -[QNSView scrollWheel:] drop the event? The end of a gesture which
// a momentum follows (which Qt finds in the queue); a cancelled gesture is
// sent, its deltas zeroed
bool
ns_wheel_dropped (NSEvent* event) {
  if ([event phase] == NSEventPhaseEnded) {
    NSEvent* n= [NSApp nextEventMatchingMask: NSEventMaskScrollWheel
                                   untilDate: [NSDate distantPast]
                                      inMode: @"TMMomentumEventSearchMode"
                                     dequeue: NO];
    if (n != nil && [n momentumPhase] == NSEventPhaseBegan) return true;
  }
  return false;
}

// the modifiers of a wheel event as Qt has them (qt_wheel_latch): those of
// the gesture during its momentum
int
ns_wheel_mods (NSEvent* event) {
  static qt_wheel_latch latch;
  NSEventModifierFlags f= [event modifierFlags];
  int m= ((f & NSEventModifierFlagShift) ? QT_WHEEL_SHIFT : 0) |
         ((f & NSEventModifierFlagCommand) ? QT_WHEEL_CONTROL : 0) |
         ((f & NSEventModifierFlagOption) ? QT_WHEEL_ALT : 0) |
         ((f & NSEventModifierFlagControl) ? QT_WHEEL_META : 0);
  return latch.update (m, [event momentumPhase] != NSEventPhaseNone);
}

// QAbstractSliderPrivate::scrollByDelta for the bar of the scroll view sv
// along an axis (hor), by an angle, single steps of step points (0: those
// of an editor), a page an event when paging: the fraction of a step is
// kept while the bar can still move that way, and the event is ignored
// (NO: passed to the parent widget) with the fraction dropped when the bar
// is at its end that way
static BOOL
ns_scroll_bar (NSScrollView* sv, bool hor, int angle, int step,
               qt_wheel_axis& a, bool paging) {
  NSClipView* clip= [sv contentView];
  if (clip == nil) return NO;
  if (angle == 0) return YES;
  NSRect b= [clip bounds];
  int view= (int) (hor? b.size.width: b.size.height);
  if (step <= 0) step= qt_wheel_single_step (view);
  // a positive angle scrolls to the start: towards smaller coordinates in
  // a flipped document view (all those of TeXmacs), larger ones otherwise
  CGFloat dir= -1;
  if (!hor && ![[sv documentView] isFlipped]) dir= 1;
  if (angle < 0) dir= -dir;
  // can the view move that way at all? (QAbstractSlider: value > minimum,
  // value < maximum)
  NSPoint o= b.origin, p= o;
  if (hor) p.x += dir; else p.y += dir;
  p= [clip constrainBoundsRect: NSMakeRect (p.x, p.y, b.size.width,
                                            b.size.height)].origin;
  bool taken;
  int n= a.scroll_bar (angle, step, view, !NSEqualPoints (p, o), taken,
                       paging);
  if (!taken) return NO;
  if (n == 0) return YES; // less than a point: kept for the next event
  CGFloat d= dir * (n < 0? -n: n);
  if (hor) o.x += d; else o.y += d;
  o= [clip constrainBoundsRect: NSMakeRect (o.x, o.y, b.size.width,
                                            b.size.height)].origin;
  [clip scrollToPoint: o];
  [sv reflectScrolledClipView: clip];
  [sv flashScrollers];
  return YES;
}

// -[QNSView scrollWheel:] gives the angle deltas of the event, and
// QAbstractScrollArea::wheelEvent gives the event to the bar of the
// dominant axis (ns_scroll_bar), which pages with control or shift
BOOL
ns_wheel_like_qt (NSScrollView* sv, NSEvent* event, int step,
                  qt_wheel_axis& x, qt_wheel_axis& y) {
  if ([sv contentView] == nil) return NO;
  if (ns_wheel_dropped (event)) return YES;
  // (a cancelled gesture: no deltas, nothing to scroll)
  if ([event phase] == NSEventPhaseCancelled) return YES;
  bool precise= [event hasPreciseScrollingDeltas];
  int ax= qt_wheel_mac_angle ([event scrollingDeltaX], [event deltaX], precise);
  int ay= qt_wheel_mac_angle ([event scrollingDeltaY], [event deltaY], precise);
  if (ax == 0 && ay == 0) return YES;
  bool hor= qt_wheel_horizontal (ax, ay);
  return ns_scroll_bar (sv, hor, hor? ax: ay, step, hor? x: y,
                        qt_wheel_pages (ns_wheel_mods (event)));
}

// can the bar of sv along an axis move at all (QAbstractSlider: a range
// which is not empty; Qt shows the bar only then)?
static bool
ns_bar_has_range (NSScrollView* sv, bool hor) {
  NSView* d= [sv documentView];
  NSClipView* c= [sv contentView];
  if (d == nil || c == nil) return false;
  NSSize ds= [d frame].size, cs= [c bounds].size;
  return hor? ds.width > cs.width + 0.5: ds.height > cs.height + 0.5;
}

// a wheel over a scroll bar of sv scrolls that bar, as
// QScrollBar::wheelEvent: a vertical wheel also scrolls a horizontal bar,
// with no capture and no zoom, a page an event with control or shift. A
// legacy bar takes room beside the view; an overlay one (the transient
// bars of QMacStyle) lies over the view and owns its strip at its edge
// whenever its range is not empty, also while it is faded out. The square
// between two legacy bars (the corner widget of Qt) passes the event on.
// 0: not over a bar; 1: done; 2: over a bar which ignores it (the parent
// widget gets it)
static int
ns_wheel_over_bar (NSScrollView* sv, NSEvent* event, int step,
                   qt_wheel_axis& x, qt_wheel_axis& y) {
  NSClipView* clip= [sv contentView];
  if (clip == nil) return 0;
  bool legacy= [sv scrollerStyle] == NSScrollerStyleLegacy;
  NSPoint p= [sv convertPoint: [event locationInWindow] fromView: nil];
  NSScroller* vs= [sv hasVerticalScroller]? [sv verticalScroller]: nil;
  NSScroller* hs= [sv hasHorizontalScroller]? [sv horizontalScroller]: nil;
  bool on_v= vs != nil && (!legacy || ![vs isHidden]) &&
             ns_bar_has_range (sv, false) && NSPointInRect (p, [vs frame]);
  bool on_h= !on_v && hs != nil && (!legacy || ![hs isHidden]) &&
             ns_bar_has_range (sv, true) && NSPointInRect (p, [hs frame]);
  if (!on_v && !on_h) {
    if (legacy && NSPointInRect (p, [sv bounds]) &&
        !NSPointInRect (p, [clip frame]) &&
        (vs == nil || !NSPointInRect (p, [vs frame])) &&
        (hs == nil || !NSPointInRect (p, [hs frame])) &&
        vs != nil && ![vs isHidden] && hs != nil && ![hs isHidden])
      return 2; // the corner
    return 0;
  }
  if (ns_wheel_dropped (event) || [event phase] == NSEventPhaseCancelled)
    return 1;
  bool precise= [event hasPreciseScrollingDeltas];
  int ax= qt_wheel_mac_angle ([event scrollingDeltaX], [event deltaX], precise);
  int ay= qt_wheel_mac_angle ([event scrollingDeltaY], [event deltaY], precise);
  int a;
  if (!qt_wheel_bar_angle (on_h, ax, ay, a)) return 2;
  bool paging= qt_wheel_pages (ns_wheel_mods (event));
  return ns_scroll_bar (sv, on_h, a, step, on_h? x: y, paging)? 1: 2;
}

// A deliberate deviation from the Qt port: a wheel over the margins beside
// a centered page (TMClipView) does nothing in Qt (only the surface of the
// document gets the wheel, QTMScrollView::viewportEvent), and scrolls the
// document here, as over the page, which is more natural. False goes back
// to Qt
static bool
ns_wheel_margins_scroll () {
  return true;
}

@implementation TMEditorScrollView
- (void) scrollWheel: (NSEvent*) event
{
  // the wheel over the scroll bars scrolls them as QScrollBar (with the
  // fractions of the canvas, the same bars in Qt), over the margins beside
  // a centered page see ns_wheel_margins_scroll; never the native
  // scrolling of NSScrollView (10 points a notch, no zoom, no capture)
  static bool busy= false;
  TMView* canvas= nil;
  if (!ns_wheel_native () && !busy)
    for (NSView* v in [[self documentView] subviews])
      if ([v isKindOfClass: [TMView class]]) { canvas= (TMView*) v; break; }
  if (canvas == nil) { [super scrollWheel: event]; return; }
  int r= ns_wheel_over_bar (self, event, 0, canvas->wheelX, canvas->wheelY);
  if (r == 1) return;
  if (r == 2) { [[self nextResponder] scrollWheel: event]; return; }
  if (!ns_wheel_margins_scroll ()) return;
  busy= true;
  @try { [canvas scrollWheel: event]; }
  @finally { busy= false; }
}
@end

@implementation TMScrollAreaView
- (void) scrollWheel: (NSEvent*) event
{
  // QScrollArea: single steps of 20 points (set by its constructor)
  if (ns_wheel_native ()) { [super scrollWheel: event]; return; }
  int r= ns_wheel_over_bar (self, event, QT_WHEEL_AREA_STEP, wheelX, wheelY);
  if (r == 1) return;
  if (r == 0 &&
      ns_wheel_like_qt (self, event, QT_WHEEL_AREA_STEP, wheelX, wheelY))
    return;
  [[self nextResponder] scrollWheel: event];
}
@end
