
/******************************************************************************
* MODULE     : ns_gui.mm
* DESCRIPTION: Cocoa display class
* COPYRIGHT  : (C) 2018 Massimiliano Gubinelli
*******************************************************************************
* This software falls under the GNU general public license version 3 or later.
* It comes WITHOUT ANY WARRANTY WHATSOEVER. For details, see the file LICENSE
* in the root directory or <http://www.gnu.org/licenses/gpl-3.0.html>.
******************************************************************************/

#include "gui_test.hpp"
#include "file_watch.hpp"
#include <locale.h>

#include "iterator.hpp"
#include "dictionary.hpp"
#include "analyze.hpp"
#include "language.hpp"
#include "locale.hpp"
#include "message.hpp"
#include "scheme.hpp"
#include "boot.hpp"
#include "../Vue/vue_gpu.hpp"
#include "sys_utils.hpp"

#include "tm_window.hpp"
#include "editor.hpp"
#include "convert.hpp"
#include "new_window.hpp"
#include "ns_gui.h"
#include "ns_utilities.h"
#include "ns_renderer.h" // for the_ns_renderer
#include "ns_picture.h"  // for ns_icon_theme
#include "MacOS/mac_utilities.h"


//extern hashmap<id, pointer> NSWindow_to_window;
//extern window (*get_current_window) (void);

ns_gui_rep* the_gui= NULL;

int nr_windows = 0; // FIXME: fake variable, referenced in tm_server

bool ns_update_flag= false;

int time_credit;
int timeout_time;

/******************************************************************************
 * Constructor and geometry
 ******************************************************************************/


// the files changed on disk (file_watch.hpp): the thread of the watch of
// the system wakes the run loop (the main queue), which then dispatches
static void
ns_file_watch_wakeup () {
  dispatch_async (dispatch_get_main_queue (), ^{
      if (the_gui == NULL) return; // (closed meanwhile)
      file_watch_dispatch ();
      the_gui->need_update ();
    });
}

ns_gui_rep::ns_gui_rep (int& argc, char** argv)
 : updatetimer (nil), interrupted (false), popup_wid_time (0),
   time_credit (100),
   do_check_events (false), updating (false), needing_update (false),
   selection (NULL)
{
  (void) argc; (void) argv;

  interrupted  = false;
  time_credit  = 100;
  timeout_time = texmacs_time () + time_credit;
  
  set_file_watch_wakeup (ns_file_watch_wakeup);
  set_output_language (get_locale_language ());
  refresh_language();
  
  
  // Each canvas has the pixels of the screen of its window (its factor,
  // see ns_simple_widget_rep::canvas_factor, #989), unless the user fixed
  // them (-retina, -no-retina, TEXMACS_RETINA, the preference retina-factor).
  // retina_factor is the default: for canvases in no window, the images of
  // the widgets (menus, icons) and Scheme; it is the largest scale of the
  // screens, not that of [NSScreen mainScreen] (mac_screen_scale_factor),
  // the screen of the window with the keyboard focus, which may be a
  // terminal on another screen
  bool fixed= retina_manual;
  if (!retina_manual) {
    retina_manual= true;
    double mac_hidpi = mac_screen_scale_factor();
    for (NSScreen* s in [NSScreen screens])
      if ([s backingScaleFactor] > mac_hidpi) mac_hidpi= [s backingScaleFactor];
    if (DEBUG_STD)
      debug_boot << "Mac Screen scale factor: " << mac_hidpi <<  "\n";
    
    if (mac_hidpi == 2) {
      if (DEBUG_STD) debug_boot << "Setting up HiDPI mode\n";
      retina_factor= 2;
      if (!retina_iman) {
        retina_iman  = true;
        retina_icons = 2;
        // retina_icons = 1;
        // retina_icons = 2;  // FIXME: why is this not better?
      }
      // NOTE: as with Qt 6 on the Mac (the points already follow the screen)
      retina_scale = 1.0;
    }
  }
  if (has_user_preference ("retina-factor")) {
    retina_factor= get_user_preference ("retina-factor") == "on"? 2: 1;
    fixed= true;
  }
  ns_simple_widget_rep::default_factor= retina_factor;
  ns_simple_widget_rep::factor_fixed= fixed;
  if (has_user_preference ("retina-icons"))
    retina_icons= get_user_preference ("retina-icons") == "on"? 2: 1;
  if (has_user_preference ("retina-scale"))
    retina_scale= as_double (get_user_preference ("retina-scale"));
  // the shaders of the canvases drawn by the GPU, compiled while TeXmacs
  // boots (gpu_layers_enabled waits for them)
  const char* ns_gpu= getenv ("TEXMACS_NS_GPU");
  if (ns_gpu == NULL || strcmp (ns_gpu, "0") != 0) vue_gpu_warm_up ();
}


/* important routines */
void
ns_gui_rep::get_extents (SI& width, SI& height) {
  coord2 size = from_nssize ([[NSScreen mainScreen] visibleFrame].size);
  width  = size.x1;
  height = size.x2;
}

void
ns_gui_rep::get_max_size (SI& width, SI& height) {
  width = 8000 * PIXEL;
  height= 6000 * PIXEL;
}

ns_gui_rep::~ns_gui_rep()  {
  // FIXME: update this
#if 0
  delete gui_helper;
  
  while (waitDialogs.count()) {
    waitDialogs.last()->deleteLater();
    waitDialogs.removeLast();
  }
  if (waitWindow) delete waitWindow;
  
  // delete updatetimer; we do not need this given that gui_helper is the
  // parent of updatetimer
#endif
}


/******************************************************************************
 * interclient communication
 ******************************************************************************/

/* NOTE: as in the Qt interface, the clipboard contains the selection in the
 format of TeXmacs (with the process which put it there), and as text or
 HTML for the other applications */

static NSString* texmacs_clipboard_type= @"org.texmacs.clipboard";
static NSString* texmacs_pid_type= @"org.texmacs.pid";

/* The pasteboard of the clipboard commands of TeXmacs, or nil. In the
 headless mode, as in Qt (#708), there is none: the selections are only kept
 in selection_t and selection_s, so that scripts and tests never touch the
 clipboard of the user. TEXMACS_NS_PASTEBOARD=private (a testing aid, for
 the runs with a window of the test suites) gives a pasteboard of this
 process alone, made with a unique name and released at the exit; a session
 with a window uses the general pasteboard. (Copy and cut in the native text
 fields of the dialogs are done by AppKit, on the general pasteboard.) */

static NSPasteboard* private_pasteboard= nil;

static void
release_private_pasteboard () {
  @autoreleasepool {
    if (private_pasteboard) {
      [private_pasteboard releaseGlobally];
      [private_pasteboard release];
      private_pasteboard= nil;
    }
  }
}

static NSPasteboard*
system_pasteboard () {
  if (is_headless ()) return nil;
  if (get_env ("TEXMACS_NS_PASTEBOARD") == "private") {
    if (!private_pasteboard) {
      private_pasteboard= [[NSPasteboard pasteboardWithUniqueName] retain];
      atexit (release_private_pasteboard);
    }
    return private_pasteboard;
  }
  return [NSPasteboard generalPasteboard];
}

static bool
owns_pasteboard (NSPasteboard* pb) {
  NSString* pid= [pb stringForType: texmacs_pid_type];
  return pid && [pid intValue] == [[NSProcessInfo processInfo] processIdentifier];
}

bool
ns_gui_rep::get_selection (string key, tree& t, string& s, string format) {
  bool direct_selection= (key == "extern");
  if (direct_selection) key= "primary";
  s= "";
  t= "none";
  NSPasteboard *pb = system_pasteboard ();
  if (!pb) {
    // headless: the selection kept by TeXmacs ("extern" is "primary")
    if (!selection_t->contains (key)) return false;
    t= copy (selection_t [key]);
    s= copy (selection_s [key]);
    return true;
  }
  bool owns= (format != "temp" && format != "wrapbuf" && key != "primary") ||
             (key == "primary" && owns_pasteboard (pb));
  if (owns) {
    if (!selection_t->contains (key)) return false;
    t= copy (selection_t [key]);
    s= copy (selection_s [key]);
    return true;
  }
  if (key != "primary") return false;

  string input_format;
  NSData* data= nil;
  int pic_w= 0, pic_h= 0;
  NSArray* img_types= [NSArray arrayWithObjects: NSPasteboardTypePNG,
                                                 NSPasteboardTypeTIFF, nil];
  if (format == "default") {
    if ((data= [pb dataForType: texmacs_clipboard_type]))
      input_format= "texmacs-snippet";
    else if ([pb availableTypeFromArray: img_types]) {
      // pictures, as in the Qt interface: a file, or the image itself
      NSArray* urls= [pb readObjectsForClasses:
                        [NSArray arrayWithObject: [NSURL class]] options: nil];
      if ([urls count] == 1 && [[urls firstObject] isFileURL]) {
        data= [[[urls firstObject] path] dataUsingEncoding: NSUTF8StringEncoding];
        input_format= "linked-picture";
      }
      else {
        NSBitmapImageRep* rep= [NSBitmapImageRep imageRepWithData:
          [pb dataForType: [pb availableTypeFromArray: img_types]]];
        data= [rep representationUsingType: NSBitmapImageFileTypePNG
                                properties: [NSDictionary dictionary]];
        pic_w= (int) [rep size].width;
        pic_h= (int) [rep size].height;
        input_format= "picture";
      }
    }
    else if ((data= [[pb stringForType: NSPasteboardTypeHTML]
                      dataUsingEncoding: NSUTF8StringEncoding]))
      input_format= "html-snippet";
    else if ((data= [[pb stringForType: NSPasteboardTypeString]
                      dataUsingEncoding: NSUTF8StringEncoding]))
      input_format= "verbatim-snippet";
  }
  else data= [[pb stringForType: NSPasteboardTypeString]
               dataUsingEncoding: NSUTF8StringEncoding];
  if (data && [data length] > 0)
    s << string ((char*) [data bytes], (int) [data length]);
  bool picture= (input_format == "picture" || input_format == "linked-picture");
  if (input_format == "linked-picture") s= utf8_to_cork (s);
  if (input_format == "html-snippet" && seems_buggy_html_paste (s))
    s= correct_buggy_html_paste (s);
  if (!picture && seems_buggy_paste (s))
    s= correct_buggy_paste (s);
  if (input_format != "" && !picture && !direct_selection)
    s= as_string (call ("convert", s, input_format, "texmacs-snippet"));
  if (input_format == "html-snippet") {
    tree h= as_tree (call ("convert", s, "texmacs-snippet", "texmacs-tree"));
    h= default_with_simplify (h);
    s= as_string (call ("convert", h, "texmacs-tree", "texmacs-snippet"));
  }
  if (input_format == "picture") {
    // the size as qt_pretty_image_size
    string w= "", h= "";
    SI pt = get_current_editor()->as_length ("1pt");
    SI par= get_current_editor()->as_length ("1par");
    if (pic_w <= 0 || pic_h <= 0 || pic_w * pt > par) w= "1par";
    else { w= as_string (pic_w) * "pt"; h= as_string (pic_h) * "pt"; }
    tree im (IMAGE, tuple (tree (RAW_DATA, s), "png"), w, h, "", "");
    s= as_string (call ("convert", im, "texmacs-tree", "texmacs-snippet"));
  }
  if (input_format == "linked-picture") {
    tree im (IMAGE, s, "", "", "", "");
    s= as_string (call ("convert", im, "texmacs-tree", "texmacs-snippet"));
  }
  t= tuple ("extern", s);
  return true;
}

bool
ns_gui_rep::set_selection (string key, tree t,
                           string s, string sv, string sh, string format) {
  (void) sh;
  selection_t (key)= copy (t);
  selection_s (key)= copy (s);
  if (key != "primary") return true;
  NSPasteboard *pb = system_pasteboard ();
  if (!pb) return true;
  [pb clearContents];
  string text= s;
  if (format == "default") {
    c_string cs (s);
    [pb setData: [NSData dataWithBytes: (char*) cs length: N(s)]
        forType: texmacs_clipboard_type];
    [pb setString: [NSString stringWithFormat: @"%d",
                      [[NSProcessInfo processInfo] processIdentifier]]
          forType: texmacs_pid_type];
    text= sv;
  }
  c_string ct (text);
  NSString* str= [[[NSString alloc] initWithBytes: (char*) ct length: N(text)
                                         encoding: NSUTF8StringEncoding] autorelease];
  if (!str)
    str= [[[NSString alloc] initWithBytes: (char*) ct length: N(text)
                                 encoding: NSISOLatin1StringEncoding] autorelease];
  if (format == "html") [pb setString: str forType: NSPasteboardTypeHTML];
  else [pb setString: str forType: NSPasteboardTypeString];
  return true;
}

void
ns_gui_rep::clear_selection (string key) {
  selection_t->reset (key);
  selection_s->reset (key);
  if (key != "primary") return;
  NSPasteboard *pb = system_pasteboard ();
  if (!pb) return;
  // as in Qt: when a TeXmacs (this one or another) put it there
  if ([pb stringForType: texmacs_pid_type]) [pb clearContents];
}


/******************************************************************************
 * Miscellaneous
 ******************************************************************************/

void ns_gui_rep::set_mouse_pointer (string name) { (void) name; }
// FIXME: implement this function
void ns_gui_rep::set_mouse_pointer (string curs_name, string mask_name)  { (void) curs_name; (void) mask_name; } ;

/******************************************************************************
 * Main loop
 ******************************************************************************/

static bool check_mask(int mask)
{
  NSEvent * event = [NSApp nextEventMatchingMask: mask
                                       untilDate: nil
                                          inMode: NSDefaultRunLoopMode
                                         dequeue: NO];
  // if (event != nil) NSLog(@"%@",event);
  return (event != nil);
  
}



static NSPanel* wait_window= nil;
static NSTextField* wait_label= nil;
static NSMutableArray* wait_messages= nil;

/*! A window with the icon of TeXmacs and the message, at the center of the
 window of w (see qt_gui_rep::show_wait_indicator); the messages are stacked,
 and an empty message removes the last one. As in Qt, the next update closes
 it (several callers never remove their message). */
void
ns_gui_rep::show_wait_indicator (widget w, string message, string arg) {
  if (!wait_window) {
    wait_window= [[NSPanel alloc] initWithContentRect: NSMakeRect (0, 0, 300, 60)
                   styleMask: NSWindowStyleMaskBorderless |
                              NSWindowStyleMaskNonactivatingPanel
                     backing: NSBackingStoreBuffered defer: YES];
    [wait_window setReleasedWhenClosed: NO];
    [wait_window setLevel: NSFloatingWindowLevel];
    [wait_window setHasShadow: YES];
    NSStackView* sv= [[[NSStackView alloc] init] autorelease];
    [sv setEdgeInsets: NSEdgeInsetsMake (12, 12, 12, 16)];
    [sv setSpacing: 12];
    NSImageView* icon= [NSImageView imageViewWithImage:
                          [NSApp applicationIconImage]];
    [[icon.widthAnchor constraintEqualToConstant: 32] setActive: YES];
    [[icon.heightAnchor constraintEqualToConstant: 32] setActive: YES];
    wait_label= [[NSTextField wrappingLabelWithString: @""] retain];
    [sv addArrangedSubview: icon];
    [sv addArrangedSubview: wait_label];
    [wait_window setContentView: sv];
    wait_messages= [[NSMutableArray alloc] init];
  }
  if (N(message) > 0) {
    string tmp= message;
    if (arg != "") tmp= tmp * " " * arg * "...";
    [wait_messages addObject: to_label (tmp)];
  }
  else if ([wait_messages count] > 0) [wait_messages removeLastObject];
  if ([wait_messages count] > 0) {
    NSString* msg= [wait_messages firstObject];
    if ([wait_messages count] >= 2)
      msg= [NSString stringWithFormat: @"%@\n%@", msg, [wait_messages lastObject]];
    [wait_label setStringValue: msg];
    [wait_window setContentSize: [[wait_window contentView] fittingSize]];
    NSWindow* win= nil;
    if (!is_nil (w)) {
      NSView* v= concrete (w)->as_nsview ();
      win= [v window];
    }
    if (!win) win= [NSApp mainWindow];
    NSRect f= [wait_window frame];
    NSRect r= win? [win frame]: [[NSScreen mainScreen] visibleFrame];
    [wait_window setFrameOrigin:
       NSMakePoint (NSMidX (r) - f.size.width / 2,
                    NSMidY (r) - f.size.height / 2)];
    if (!is_headless ()) {
      [wait_window orderFront: nil];
      [wait_window displayIfNeeded];
    }
  }
  else [wait_window orderOut: nil];
}


void
exec_pending_commands () {
  // The delayed commands, while the sockets wait (see tm_sockets.cpp): a
  // server in this process answers with them, so they run here (queuing
  // them would only run them when the wait is over)
  if (the_gui && the_gui->delayed_commands.must_wait (texmacs_time ()))
    the_gui->delayed_commands.exec_pending ();
}

void (*the_interpose_handler) (void) = NULL;

void gui_interpose (void (*r) (void)) { the_interpose_handler= r; }

/*! Put the image of a file on the clipboard (see the Qt interface): the
 bitmaps as images, the other formats by their type. */
bool
ns_gui_rep::put_graphics_on_clipboard (url file) {
  string ext= locase_all (suffix (file));
  NSPasteboard* pb= system_pasteboard ();
  if (!pb) return false; // headless, as in Qt (#708)
  NSString* path= to_nsstring_utf8 (concretize (file));
  if (ext == "bmp" || ext == "png" || ext == "jpg" || ext == "jpeg" ||
      ext == "tif" || ext == "tiff") {
    NSImage* im= [[[NSImage alloc] initWithContentsOfFile: path] autorelease];
    if (!im) return false;
    [pb clearContents];
    return [pb writeObjects: [NSArray arrayWithObject: im]];
  }
  NSData* data= [NSData dataWithContentsOfFile: path];
  if (!data) return false;
  NSString* type= @"public.data";
  if (ext == "pdf") type= NSPasteboardTypePDF;
  else if (ext == "eps" || ext == "ps") type= @"com.adobe.encapsulated-postscript";
  else if (ext == "svg") type= @"public.svg-image";
  [pb clearContents];
  return [pb setData: data forType: type];
}

bool
ns_put_graphics_on_clipboard (url file) {
  return the_gui->put_graphics_on_clipboard (file);
}

/******************************************************************************
* Queued processing (see qt_gui.cpp)
******************************************************************************/

@interface TMUpdateHelper : NSObject
- (void) doUpdate: (NSTimer*) timer;
@end

@implementation TMUpdateHelper
- (void) doUpdate: (NSTimer*) timer
{
  (void) timer;
  bool done= false;
  NS_ENTRY_BEGIN
    the_gui->update ();
    done= true;
  NS_ENTRY_END ("the update of the interface")
  if (!done) the_gui->update_failed ();
}
@end

static TMUpdateHelper* update_helper= nil;

static void
start_update_timer (time_t delay) {
  // Run update () after delay milliseconds, when the other events are done
  if (!update_helper) update_helper= [[TMUpdateHelper alloc] init];
  NSTimer* t= [NSTimer timerWithTimeInterval: ((double) delay) / 1000.0
                                      target: update_helper
                                    selector: @selector(doUpdate:)
                                    userInfo: nil
                                     repeats: NO];
  [[NSRunLoop currentRunLoop] addTimer: t forMode: NSRunLoopCommonModes];
  [[NSRunLoop currentRunLoop] addTimer: t forMode: NSModalPanelRunLoopMode];
  if (the_gui->updatetimer) [the_gui->updatetimer invalidate];
  the_gui->updatetimer= t;
}

static int keyboard_events = 0;
static int keyboard_special= 0;

// The widget of a queued event, if it was not deleted since (the events name
// it by its serial number: they do not keep it alive, see ns_simple_widget.h).
// A widget whose count of references is 0 is being deleted (in the destructor
// of a derived class, before ~ns_simple_widget_rep forgets its number): it
// is not taken again
static widget
queued_widget (long long serial) {
  ns_simple_widget_rep* w= ns_simple_widget_rep::by_serial (serial);
  if (w == NULL || w->ref_count <= 0) return widget ();
  return widget (w);
}

static long long
serial_of (ns_simple_widget_rep* w) {
  return w == NULL? 0: w->serial; // 0: no widget
}

void
ns_gui_rep::process_queued_events (int max) {
  int count = 0;
  while (max < 0 || count < max)  {
    const queued_event& ev = waiting_events.next();
    if (ev.x1 == qp_type::QP_NULL) break;
    switch (ev.x1) {
      case qp_type::QP_NULL :
        break;
      case qp_type::QP_KEYPRESS :
      {
        typedef triple<long long, string, time_t > T;
        T x = open_box <T> (ev.x2);
        widget w= queued_widget (x.x1);
        if (!is_nil (w)) {
          ((ns_simple_widget_rep*) w.rep)->handle_keypress (x.x2, x.x3);
          keyboard_events++;
          if (N(x.x2) > 1) keyboard_special++;
        }
      }
        break;
      case qp_type::QP_KEYBOARD_FOCUS :
      {
        typedef triple<long long, bool, time_t > T;
        T x = open_box <T> (ev.x2);
        widget w= queued_widget (x.x1);
        if (!is_nil (w))
          ((ns_simple_widget_rep*) w.rep)->handle_keyboard_focus (x.x2, x.x3);
      }
        break;
      case qp_type::QP_MOUSE :
      {
        typedef sextuple<string, SI, SI, int, time_t, array<double> > T1;
        typedef pair<long long, T1> T;
        T x = open_box <T> (ev.x2);
        widget w= queued_widget (x.x1);
        if (!is_nil (w))
          ((ns_simple_widget_rep*) w.rep)->handle_mouse (x.x2.x1, x.x2.x2,
                                                            x.x2.x3, x.x2.x4,
                                                            x.x2.x5, x.x2.x6);
        else if (x.x2.x1 == "drop") {
          // the document dropped on a deleted widget (see ns_drop_payload)
          extern hashmap<int, tree> payloads;
          payloads->reset (x.x2.x4);
        }
      }
        break;
      case qp_type::QP_RESIZE :
      {
        typedef triple<long long, SI, SI > T;
        T x = open_box <T> (ev.x2);
        widget w= queued_widget (x.x1);
        if (!is_nil (w))
          ((ns_simple_widget_rep*) w.rep)->handle_notify_resize (x.x2, x.x3);
      }
        break;
      case qp_type::QP_COMMAND :
      {
        command cmd = open_box <command> (ev.x2) ;
        cmd->apply();
      }
        break;
      case qp_type::QP_COMMAND_ARGS :
      {
        typedef pair<command, object> T;
        T x = open_box <T> (ev.x2);
        x.x1->apply (x.x2);
      }
        break;
      case qp_type::QP_DELAYED_COMMANDS :
        delayed_commands.exec_pending();
        break;
      default:
        FAILED ("Unexpected queued event");
    }
    switch (ev.x1) {
      case qp_type::QP_COMMAND:
      case qp_type::QP_COMMAND_ARGS:
      case qp_type::QP_RESIZE:
      case qp_type::QP_DELAYED_COMMANDS:
        break;
      default:
        count++;
        break;
    }
  }
}

void
ns_gui_rep::process_keypress (ns_simple_widget_rep *wid, string key, time_t t) {
  typedef triple<long long, string, time_t > T;
  add_event (queued_event (qp_type::QP_KEYPRESS,
                           close_box<T> (T (serial_of (wid), key, t))));
}

void
ns_gui_rep::process_keyboard_focus (ns_simple_widget_rep *wid, bool has_focus,
                                    time_t t) {
  typedef triple<long long, bool, time_t > T;
  add_event (queued_event (qp_type::QP_KEYBOARD_FOCUS,
                           close_box<T> (T (serial_of (wid), has_focus, t))));
}

void
ns_gui_rep::process_mouse (ns_simple_widget_rep *wid, string kind, SI x, SI y,
                           int mods, time_t t, array<double> data) {
  typedef sextuple<string, SI, SI, int, time_t, array<double> > T1;
  typedef pair<long long, T1> T;
  add_event (queued_event (qp_type::QP_MOUSE,
                           close_box<T> (T (serial_of (wid),
                                            T1 (kind, x, y, mods, t, data)))));
}

void
ns_gui_rep::process_resize (ns_simple_widget_rep *wid, SI x, SI y) {
  typedef triple<long long, SI, SI > T;
  add_event (queued_event (qp_type::QP_RESIZE,
                           close_box<T> (T (serial_of (wid), x, y))));
}

void
ns_gui_rep::process_command (command _cmd) {
  add_event (queued_event (qp_type::QP_COMMAND, close_box<command> (_cmd)));
}

void
ns_gui_rep::process_command (command _cmd, object _args) {
  typedef pair<command, object > T;
  add_event (queued_event (qp_type::QP_COMMAND_ARGS,
                           close_box<T> (T (_cmd,_args))));
}

void
ns_gui_rep::process_delayed_commands () {
  add_event (queued_event (qp_type::QP_DELAYED_COMMANDS, blackbox()));
}

bool
ns_gui_rep::check_event (int type) {
  // do not interrupt if not updating (e.g. while painting the icons in menus)
  if (!updating || !do_check_events) return false;
  switch (type) {
    case INTERRUPT_EVENT:
      if (interrupted) return true;
      else {
        time_t now = texmacs_time ();
        if (now - timeout_time < 0) return false;
        timeout_time = now + time_credit;
        interrupted  = !waiting_events.is_empty();
        return interrupted;
      }
    case INTERRUPTED_EVENT:
      return interrupted;
    default:
      return false;
  }
}

void
ns_gui_rep::set_check_events (bool enable_check) {
  do_check_events = enable_check;
}

void
ns_gui_rep::add_event (const queued_event& ev) {
  waiting_events.append (ev);
  if (updating) needing_update = true;
  else need_update();
}

// The icon set of the preferences, followed at once (as vue_follow_icon_set):
// when it changes, it is put on the path of the icons (apply_icon_set), and
// the icons are drawn again from it (their images call xpm_image when they
// are drawn, see to_nsimage in ns_ui_element.mm; the menus are made again
// when they open). The loop calls it at each update: a lookup in the
// preferences
static bool
ns_follow_icon_set () {
  static string current;
  string now= get_user_preference ("icon set", "neo-classical");
  if (N(current) == 0) { current= now; return false; }
  if (now == current) return false;
  current= now;
  apply_icon_set ();
  ns_icon_generation++;
  return true;
}

// The theme of the preferences (TEXMACS_NS_THEME overrides it, for the
// tests): light or dark, or by default that of the system. It is followed at
// once: the update loop calls this at each update (a lookup in the
// preferences), and a new appearance draws everything again (the icons
// follow the appearance, see TMAppearanceObserver)
static void
ns_follow_theme () {
  static string current= "?";
  string theme= get_env ("TEXMACS_NS_THEME");
  if (N(theme) == 0) theme= get_user_preference ("gui theme", "default");
  if (theme == current) return;
  current= theme;
  NSAppearance* a= nil;  // the one of the system
  if (theme == "light") a= [NSAppearance appearanceNamed: NSAppearanceNameAqua];
  else if (theme == "dark") a= [NSAppearance appearanceNamed: NSAppearanceNameDarkAqua];
  [NSApp setAppearance: a];
}

// The surround of the pages (tm_background): mid grey in the light
// appearance, a dark tone in the dark one (30,30,32, as the canvas of the
// theme of Vue). It follows the effective appearance of the application,
// so the theme of the preferences (ns_follow_theme) and that of the
// system. The scroll views of the windows take the new colour (see
// TMCanvasChanged in ns_tm_widget.mm); the pages are drawn with it at each
// repaint.
static bool
ns_follow_canvas () {
  static string current= "?";
  string now= ns_icon_theme ();
  if (now == current) return false;
  bool first= (current == "?");
  current= now;
  tm_background= (now == "dark")? rgb_color (30, 30, 32)
                                : rgb_color (160, 160, 160);
  if (!first)
    [[NSNotificationCenter defaultCenter]
      postNotificationName: @"TMCanvasChanged" object: nil];
  return !first;
}

// The place of the icon bars (the preference "icon bars"): the windows are
// laid out again when it changes (they read it, see ns_icon_bars_place)
int ns_icon_bars_place (); // ns_tm_widget.mm
static void
ns_follow_icon_bars () {
  static int current= -1;
  int now= ns_icon_bars_place ();
  if (now == current) return;
  bool first= current < 0;
  current= now;
  if (!first)
    [[NSNotificationCenter defaultCenter]
      postNotificationName: @"TMIconBarsChanged" object: nil];
}

static void
ns_redisplay_views (NSView* v) {
  if (v == nil) return;
  [v setNeedsDisplay: YES];
  for (NSView* sub in [v subviews]) ns_redisplay_views (sub);
}

void
ns_gui_rep::update () {
  time_t std_delay= 90 / 6;
  if (updating) {
    cout << "NESTED UPDATING: This should not happen" << LF;
    need_update();
    return;
  }
  if (updatetimer) { [updatetimer invalidate]; updatetimer= nil; }
  updating = true;

  // the wait indicator ends with the work it was shown for (as in Qt)
  if (wait_messages && [wait_messages count] > 0) {
    [wait_messages removeAllObjects];
    [wait_window orderOut: nil];
  }

  static int count_events    = 0;
  static int max_proc_events = 40;

  time_t     now = texmacs_time();
  needing_update = false;
  time_credit    = 9 / (waiting_events.size() + 1);

  if (popup_wid_time > 0 && now > popup_wid_time) {
    popup_wid_time = 0;
    _popup_wid->send (SLOT_VISIBILITY, close_box<bool> (true));
  }

  // Delayed commands
  if (delayed_commands.must_wait (now))
    process_delayed_commands();

  // Pending events, until the limit is reached
  while (waiting_events.size() > 0 && count_events < max_proc_events) {
    process_queued_events (1);
    count_events++;
  }

  // Repaint invalid regions and redraw
  bool postpone_treatment= (keyboard_events > 0 && keyboard_special == 0);
  keyboard_events = 0;
  keyboard_special= 0;
  count_events    = 0;

  interrupted  = false;
  timeout_time = texmacs_time() + time_credit;

  if (!postpone_treatment) {
    if (the_interpose_handler) the_interpose_handler();
    // a change of the glyphs: of the renderer of Core Graphics, and of the
    // atlas of the GPU renderer (the canvases drawn by the GPU)
    bool glyphs= ns_follow_glyph_settings ();
    if (vue_gpu_follow_glyph_settings ()) glyphs= true;
    if (glyphs) ns_simple_widget_rep::invalidate_every ();
    ns_follow_theme ();
    if (ns_follow_canvas ()) ns_simple_widget_rep::invalidate_every ();
    ns_follow_icon_bars ();
    if (ns_follow_icon_set ()) {
      ns_simple_widget_rep::invalidate_every ();
      for (NSWindow* w in [NSApp windows]) ns_redisplay_views ([w contentView]);
    }
    ns_simple_widget_rep::repaint_all ();
  }

  if (waiting_events.size() > 0) needing_update = true;
  if (interrupted)               needing_update = true;
  if (nr_windows == 0) {
    [NSApp stop: nil];
    // NOTE: stop only takes effect after an event
    [NSApp postEvent: [NSEvent otherEventWithType: NSEventTypeApplicationDefined
                                         location: NSZeroPoint
                                    modifierFlags: 0
                                        timestamp: 0
                                     windowNumber: 0
                                          context: nil
                                          subtype: 0
                                            data1: 0
                                            data2: 0]
             atStart: YES];
  }

  time_t delay = delayed_commands.lapse - texmacs_time();
  if (needing_update) delay = 0;
  else                delay = max ((time_t) 0, min (std_delay, delay));
  if (postpone_treatment) delay= 9; // NOTE: force occasional display

  start_update_timer (delay);
  updating = false;
}

void
ns_gui_rep::update_failed () {
  // update threw an exception (reported, see TMUpdateHelper): the next one
  // comes a little later, so that an error at each update does not take the
  // whole processor
  updating= false;
  needing_update= false;
  start_update_timer (100);
}

void
ns_gui_rep::force_update () {
  // NOTE: from an entry point of AppKit (-[TMDocView scrolled:], the
  // appearance observer...), which reports an error of the update: the
  // updates must go on after it, as after an error in the timer (#666)
  if (updating) needing_update = true;
  else {
    try { update(); }
    catch (...) { update_failed (); throw; }
  }
}

void
ns_gui_rep::need_update () {
  if (updating) needing_update = true;
  else          start_update_timer (0);
}

void
ns_gui_rep::refresh_language () {
  // NOTE: TeXmacs translates the texts of its menus and widgets itself;
  // the Qt interface only installs the translations of Qt here
}

/******************************************************************************
* Snapshots of the windows (for testing)
******************************************************************************/

// NOTE: when the environment variable TEXMACS_NS_SNAPSHOT is a directory,
// the windows are saved as dir/window-<i>.png every few seconds, since other
// programs are not allowed to capture the windows of TeXmacs

void ns_draw_gpu_canvases (NSView* root, NSBitmapImageRep* rep);

static void
ns_snapshot (string dir) {
  int n= 0;
  for (NSWindow* win in [NSApp windows]) {
    if (![win isVisible]) continue;
    NSView* v= [[win contentView] superview];
    if (!v) v= [win contentView];
    NSRect r= [v bounds];
    NSBitmapImageRep* rep= [v bitmapImageRepForCachingDisplayInRect: r];
    if (!rep) continue;
    [v cacheDisplayInRect: r toBitmapImageRep: rep];
    ns_draw_gpu_canvases (v, rep);
    NSData* data= [rep representationUsingType: NSBitmapImageFileTypePNG
                                    properties: [NSDictionary dictionary]];
    string name= dir * "/window-" * as_string (n++) * ".png";
    [data writeToFile: to_nsstring (name) atomically: NO];
  }
}

@interface TMSnapshotHelper : NSObject
- (void) snapshot: (NSTimer*) timer;
@end

@implementation TMSnapshotHelper
- (void) snapshot: (NSTimer*) timer
{
  NS_ENTRY_BEGIN
  (void) timer;
  string dir= get_env ("TEXMACS_NS_SNAPSHOT");
  if (dir != "") ns_snapshot (dir);
  NS_ENTRY_END ("the snapshots (TEXMACS_NS_SNAPSHOT)")
}
@end

// NOTE: when the environment variable TEXMACS_NS_TYPE is set, its characters
// are sent as key events to the key window after two seconds (\r stands for
// return and \b for backspace), for testing the keyboard handling

@interface TMTypeHelper : NSObject
- (void) type: (NSTimer*) timer;
@end

@implementation TMTypeHelper
- (void) type: (NSTimer*) timer
{
  NS_ENTRY_BEGIN
  (void) timer;
  string click= get_env ("TEXMACS_NS_CLICK");
  string text= get_env ("TEXMACS_NS_TYPE");
  text= replace (replace (text, "\\r", "\r"), "\\b", "\x7f");
  NSWindow* win= [NSApp keyWindow];
  if (!win) win= [[NSApp windows] firstObject];
  NSView* v= (NSView*) [win firstResponder];
  // NOTE: the window does not become the key window when TeXmacs is not the
  // active application, so that the canvas does not get the focus
  if ([v respondsToSelector: @selector(focusIn)])
    [v performSelector: @selector(focusIn)];
  if (click != "" && [v isKindOfClass: [NSView class]]) {
    // a click at the point x,y of the view which has the focus
    // x,y or x,y,right
    array<string> xy= tokenize (click, ",");
    bool right= N(xy) > 2 && xy[2] == "right";
    bool move = N(xy) > 2 && xy[2] == "move";
    NSPoint p= NSMakePoint (as_double (xy[0]), as_double (xy[1]));
    p= [v convertPoint: p toView: nil];
    if (N(xy) > 4 && xy[2] == "drag") {
      // x,y,drag,x2,y2: press at x,y, drag to x2,y2 and release
      NSPoint q= NSMakePoint (as_double (xy[3]), as_double (xy[4]));
      q= [v convertPoint: q toView: nil];
      for (int k=0; k<=11; k++) {
        NSEventType tp= (k == 0? NSEventTypeLeftMouseDown:
                         k == 11? NSEventTypeLeftMouseUp: NSEventTypeLeftMouseDragged);
        double f= k <= 1? 0.0: (k - 1) / 9.0;
        if (f > 1.0) f= 1.0;
        NSPoint r= NSMakePoint (p.x + f * (q.x - p.x), p.y + f * (q.y - p.y));
        NSEvent* e= [NSEvent mouseEventWithType: tp location: r modifierFlags: 0
                                      timestamp: [[NSProcessInfo processInfo] systemUptime]
                                   windowNumber: [win windowNumber]
                                        context: nil eventNumber: 0
                                     clickCount: 1 pressure: tp == NSEventTypeLeftMouseUp? 0.0: 1.0];
        [NSApp postEvent: e atStart: NO];
      }
    }
    else if (move) {
      // x,y,move: the mouse moves there
      NSEvent* e= [NSEvent mouseEventWithType: NSEventTypeMouseMoved
                                     location: p modifierFlags: 0
                                    timestamp: [[NSProcessInfo processInfo] systemUptime]
                                 windowNumber: [win windowNumber]
                                      context: nil eventNumber: 0
                                   clickCount: 0 pressure: 0.0];
      [(NSView*) v mouseMoved: e];
    }
    else for (int up=0; up<2; up++) {
      NSEvent* e= [NSEvent mouseEventWithType:
                             right? (up? NSEventTypeRightMouseUp: NSEventTypeRightMouseDown)
                                  : (up? NSEventTypeLeftMouseUp: NSEventTypeLeftMouseDown)
                                     location: p
                                modifierFlags: 0
                                    timestamp: [[NSProcessInfo processInfo] systemUptime]
                                 windowNumber: [win windowNumber]
                                      context: nil
                                  eventNumber: 0
                                   clickCount: 1
                                     pressure: 1.0];
      [NSApp postEvent: e atStart: NO];
    }
  }
  NSString* all= to_nsstring (text);
  for (NSUInteger i=0; i<[all length]; i++) {
    NSString* c= [all substringWithRange: NSMakeRange (i, 1)];
    for (int up=0; up<2; up++) {
      NSEvent* e= [NSEvent keyEventWithType: up? NSEventTypeKeyUp: NSEventTypeKeyDown
                                   location: NSZeroPoint
                              modifierFlags: 0
                                  timestamp: [[NSProcessInfo processInfo] systemUptime]
                               windowNumber: [win windowNumber]
                                    context: nil
                                 characters: c
                charactersIgnoringModifiers: c
                                  isARepeat: NO
                                    keyCode: 0];
      [NSApp postEvent: e atStart: NO];
    }
  }
  NS_ENTRY_END ("the typing test (TEXMACS_NS_TYPE, TEXMACS_NS_CLICK)")
}
@end

// NOTE: when the environment variable TEXMACS_NS_MENUS is set, the menu bar
// is printed after three seconds, with the submenus up to that depth

static void
ns_print_menu (NSMenu* m, int depth, int max_depth) {
  if (!m || depth > max_depth) return;
  if ([m delegate] && [[m delegate] respondsToSelector: @selector(menuNeedsUpdate:)])
    [[m delegate] menuNeedsUpdate: m];
  for (NSMenuItem* mi in [m itemArray]) {
    string title= [mi isSeparatorItem]? string ("---")
                                      : from_nsstring ([mi title]);
    if ([mi image] && N(title) == 0) title= "[icon]";
    if (![mi isEnabled]) title= title * " (disabled)";
    if ([mi state] == NSControlStateValueOn) title= "[x] " * title;
    if ([[mi keyEquivalent] length] > 0) {
      NSEventModifierFlags m= [mi keyEquivalentModifierMask];
      title= title * "  <" * ((m & NSEventModifierFlagControl)? "C-": "")
           * ((m & NSEventModifierFlagOption)? "A-": "")
           * ((m & NSEventModifierFlagShift)? "S-": "")
           * ((m & NSEventModifierFlagCommand)? "M-": "")
           * from_nsstring ([mi keyEquivalent]) * ">";
    }
    fprintf (stderr, "NSMENU %s%s\n",
             as_charp (string (' ', 2 * depth)), as_charp (title));
    // with TEXMACS_NS_SNAPSHOT, the images of the items (and of the tiles)
    string dir= get_env ("TEXMACS_NS_SNAPSHOT");
    if (dir != "") {
      static int n= 0;
      NSMutableArray* imgs= [NSMutableArray array];
      if ([mi image]) [imgs addObject: [mi image]];
      if ([[mi view] isKindOfClass: [NSMatrix class]])
        for (NSCell* c in [(NSMatrix*) [mi view] cells])
          if ([c image]) [imgs addObject: [c image]];
      // the other views (a palette, a refreshable part): their image
      if ([mi view] && ![[mi view] isKindOfClass: [NSMatrix class]]) {
        NSView* v= [mi view];
        [v layoutSubtreeIfNeeded];
        NSBitmapImageRep* r= [v bitmapImageRepForCachingDisplayInRect: [v bounds]];
        if (r) {
          [v cacheDisplayInRect: [v bounds] toBitmapImageRep: r];
          NSImage* im= [[NSImage alloc] initWithSize: [v bounds].size];
          [im addRepresentation: r];
          [imgs addObject: im];
          [im release];
        }
      }
      for (NSImage* im in imgs) {
        if (n >= 400) break;
        NSData* d= [[NSBitmapImageRep imageRepWithData: [im TIFFRepresentation]]
                     representationUsingType: NSBitmapImageFileTypePNG
                                  properties: [NSDictionary dictionary]];
        fprintf (stderr, "NSMENU %s  (item-%d.png)\n",
                 as_charp (string (' ', 2 * depth)), n);
        [d writeToFile: to_nsstring (dir * "/item-" * as_string (n++) * ".png")
            atomically: NO];
      }
    }
    if ([mi hasSubmenu]) ns_print_menu ([mi submenu], depth + 1, max_depth);
  }
}

@interface TMMenuPrinter : NSObject
- (void) print: (NSTimer*) timer;
@end

@implementation TMMenuPrinter
- (void) print: (NSTimer*) timer
{
  NS_ENTRY_BEGIN
  (void) timer;
  ns_print_menu ([NSApp mainMenu], 0,
                 as_int (get_env ("TEXMACS_NS_MENUS")));
  NS_ENTRY_END ("the menu test (TEXMACS_NS_MENUS)")
}
@end

// NOTE: when the environment variable TEXMACS_NS_SCROLL is set, the document
// view of the key window is scrolled by this number of points (in steps of
// 40 points) after three seconds

static NSScrollView*
find_document_scroll_view (NSView* v) {
  if ([v isKindOfClass: [NSScrollView class]] &&
      [NSStringFromClass ([[(NSScrollView*) v documentView] class])
        isEqualToString: @"TMDocView"])
    return (NSScrollView*) v;
  for (NSView* w in [v subviews]) {
    NSScrollView* r= find_document_scroll_view (w);
    if (r) return r;
  }
  return nil;
}

@interface TMScrollHelper : NSObject
{
  double remaining;
}
- (void) step: (NSTimer*) timer;
@end

@implementation TMScrollHelper
- (void) step: (NSTimer*) timer
{
  NS_ENTRY_BEGIN
  if (remaining == 0) {
    remaining= as_int (get_env ("TEXMACS_NS_SCROLL"));
  }
  NSScrollView* sv= nil;
  for (NSWindow* win in [NSApp orderedWindows])
    if (!sv) sv= find_document_scroll_view ([win contentView]);
  if (!sv) {
    fprintf (stderr, "TEXMACS_NS_SCROLL no document\n");
    [timer invalidate];
    return;
  }
  static bool shown= false;
  if (!shown) {
    shown= true;
    NSRect f= [[sv window] frame];
    CGFloat H= [[[NSScreen screens] firstObject] frame].size.height;
    fprintf (stderr, "TEXMACS_NS_SCROLL window %.0f,%.0f,%.0f,%.0f\n",
             f.origin.x, H - NSMaxY (f), f.size.width, f.size.height);
  }
  // NOTE: TEXMACS_NS_SCROLL_STEP gives other steps (trackpads give
  // fractional ones)
  double st= get_env ("TEXMACS_NS_SCROLL_STEP") == ""? 40.0:
             as_double (get_env ("TEXMACS_NS_SCROLL_STEP"));
  double d= remaining > 0? min ((double) remaining, st): max ((double) remaining, -st);
  NSClipView* clip= [sv contentView];
  NSPoint p= [clip bounds].origin;
  p.y += d;
  [clip scrollToPoint: [clip constrainBoundsRect:
                         NSMakeRect (p.x, p.y, [clip bounds].size.width,
                                     [clip bounds].size.height)].origin];
  [sv reflectScrolledClipView: clip];
  remaining -= d;
  if (fabs (remaining) < 0.01) remaining= 0;
  static int step= 0;
  string dir= get_env ("TEXMACS_NS_SNAPSHOT");
  if (dir != "") {
    // NOTE: the window after each step, to check the synchronous repainting
    NSView* v= [[[sv window] contentView] superview];
    NSBitmapImageRep* rep= [v bitmapImageRepForCachingDisplayInRect: [v bounds]];
    [v cacheDisplayInRect: [v bounds] toBitmapImageRep: rep];
    ns_draw_gpu_canvases (v, rep);
    NSData* data= [rep representationUsingType: NSBitmapImageFileTypePNG
                                    properties: [NSDictionary dictionary]];
    string name= dir * "/scroll-" * as_string (step++) * ".png";
    [data writeToFile: to_nsstring (name) atomically: NO];
  }
  if (remaining == 0 && dir != "") {
    // the backing store of the canvas itself (what is shown on the screen)
    NSView* canvas= nil;
    for (NSView* w in [[sv documentView] subviews])
      if ([NSStringFromClass ([w class]) isEqualToString: @"TMView"]) canvas= w;
    widget_rep* wr= canvas? (widget_rep*) [(id) canvas widget]: NULL;
    if (wr) ((ns_simple_widget_rep*) wr)->unroll_backing_store ();
    NSBitmapImageRep* bp= wr? ((ns_simple_widget_rep*) wr)->backingPixmap: nil;
    if (bp) {
      NSData* data= [bp representationUsingType: NSBitmapImageFileTypePNG
                                     properties: [NSDictionary dictionary]];
      [data writeToFile: to_nsstring (dir * "/backing.png") atomically: NO];
    }
  }
  if (remaining == 0) {
    fprintf (stderr, "TEXMACS_NS_SCROLL done at %g\n", [clip bounds].origin.y);
    [timer invalidate];
  }
  NS_ENTRY_END ("the scroll test (TEXMACS_NS_SCROLL)")
}
@end

// NOTE: when the environment variable TEXMACS_NS_DROP is a file, it is dropped
// on the canvas of the key window after three seconds

void ns_test_drop (NSView* v, NSString* path);

static NSView*
find_canvas (NSView* v) {
  if ([NSStringFromClass ([v class]) isEqualToString: @"TMView"]) return v;
  for (NSView* w in [v subviews]) {
    NSView* r= find_canvas (w);
    if (r) return r;
  }
  return nil;
}

/******************************************************************************
* The benchmark (TEXMACS_NS_BENCH)
******************************************************************************/

// NOTE: TEXMACS_NS_BENCH=1 (or a list of phases separated by commas), after
// 4 seconds, times what the canvas of the front window draws, a step at a
// time, each step done at once (TeXmacs updates and the canvas repaints
// before the step returns), then prints a table and quits:
//   repaint:<n>  n repaints of the whole canvas (invalidate_all)
//   scroll:<n>   n scrolls of 40 points (TEXMACS_NS_SCROLL_STEP) down, then
//                n up (the strips uncovered are repainted)
//   hscroll:<n>  the same, to the right then back to the left
//   down:<n>, right:<n>  n steps down, or to the right, only (up, or to
//                the left, if n < 0)
//   zoom:<z>     the zoom becomes z (set-window-zoom-factor, which is not
//                saved as a preference): a step, until nothing is invalid
//   snap         the window is saved as bench-<i>.png in the directory
//                TEXMACS_NS_SNAPSHOT (not timed, not in the table)
// For each phase: the steps; the time of a step (mean, median, worst); what
// the canvas spent drawing into its backing store (TeXmacs typesetting and
// the renderer) and showing it, and the pixels drawn, a step on average.

extern double ns_bench_paint, ns_bench_display, ns_bench_pixels;
extern double ns_bench_move, ns_bench_repaint;
double ns_bench_now ();
static NSView* find_canvas (NSView* v);

static NSRect
canvas_frame () {
  NSWindow* win= [NSApp keyWindow];
  if (!win) win= [[NSApp orderedWindows] firstObject];
  NSView* canvas= find_canvas ([win contentView]);
  NSScrollView* sv= find_document_scroll_view ([win contentView]);
  return sv? [[sv contentView] bounds]: (canvas? [canvas frame]: NSZeroRect);
}

@interface TMBenchHelper : NSObject
{
  NSArray* phases;
  int phase, step, settle;
  NSRect frame0;  // the window, put back before quitting (its size is a
                  // preference, saved when it changes)
  array<double> walls;
  double paint0, display0, pixels0, move0, repaint0;
  string table;
}
- (void) step: (NSTimer*) timer;
- (void) quit;
@end

@implementation TMBenchHelper
- (void) finishPhase: (NSString*) name
{
  int n= N(walls);
  array<double> w= walls;
  for (int i= 0; i < n; i++)          // sort (the median)
    for (int j= i+1; j < n; j++)
      if (w[j] < w[i]) { double t= w[i]; w[i]= w[j]; w[j]= t; }
  double sum= 0.0;
  for (int i= 0; i < n; i++) sum += w[i];
  double k= n > 0? 1000.0 / n: 0.0;
  char buf[256];
  snprintf (buf, sizeof (buf),
            "%-14s %5d %8.2f %8.2f %8.2f %8.2f %8.2f %8.2f %8.2f %8.2f\n",
            [name UTF8String], n, sum * k, n? 1000.0 * w[n/2]: 0.0,
            n? 1000.0 * w[n-1]: 0.0, (ns_bench_paint - paint0) * k,
            (ns_bench_display - display0) * k,
            (ns_bench_move - move0) * k, (ns_bench_repaint - repaint0) * k,
            n? (ns_bench_pixels - pixels0) / n / 1.0e6: 0.0);
  table << string (buf);
  walls= array<double> ();
}
- (void) quit
{
  _exit (0);
}
- (void) step: (NSTimer*) timer
{
  NS_ENTRY_BEGIN
  if (!phases) {
    string spec= get_env ("TEXMACS_NS_BENCH");
    if (spec == "1" || spec == "")
      spec= "repaint:30,scroll:20,zoom:2,repaint:30,scroll:20,"
            "zoom:0.75,repaint:30,scroll:20,zoom:1";
    phases= [[to_nsstring (spec) componentsSeparatedByString: @","] retain];
    phase= step= 0;
    table= "phase          steps     mean   median    worst    paint  display     move  canvas   Mpixels\n";
    paint0= ns_bench_paint; display0= ns_bench_display; move0= ns_bench_move; repaint0= ns_bench_repaint; pixels0= ns_bench_pixels;
    // the window at the same size in every run (TEXMACS_NS_BENCH_SIZE,
    // in points), then some turns of the loop for it to settle
    NSWindow* w= [NSApp keyWindow];
    if (!w) w= [[NSApp orderedWindows] firstObject];
    string sz= get_env ("TEXMACS_NS_BENCH_SIZE");
    if (sz == "") sz= "1000x800";
    int x= search_forwards ("x", sz);
    if (w) frame0= [w frame];
    if (w && x > 0) {
      NSRect f= [w frame];
      double fw= as_double (sz (0, x)), fh= as_double (sz (x+1, N(sz)));
      f.origin.y += f.size.height - fh;
      f.size= NSMakeSize (fw, fh);
      [w setFrame: f display: YES];
    }
    settle= 200;
    fprintf (stderr, "TEXMACS_NS_BENCH started\n");
  }
  if (settle > 0) {
    settle--;
    the_gui->force_update ();
    if (settle == 0) {
      paint0= ns_bench_paint; display0= ns_bench_display; move0= ns_bench_move; repaint0= ns_bench_repaint;
      pixels0= ns_bench_pixels;
    }
    return;
  }
  if (phase >= (int) [phases count]) {
    [timer invalidate];
    NSWindow* w= [NSApp keyWindow];
    if (!w) w= [[NSApp orderedWindows] firstObject];
    NSRect cf= canvas_frame ();
    if (w && frame0.size.width > 0) {
      [w setFrame: frame0 display: YES];
      for (int i= 0; i < 5; i++) the_gui->force_update ();
    }
    fprintf (stderr, "TEXMACS_NS_BENCH (ms a step; default retina_factor %d, "
             "canvas %.0fx%.0f points, glyphs %s)\n%s", retina_factor,
             cf.size.width, cf.size.height,
             get_env ("TEXMACS_NS_GLYPHS") == "bitmap"? "bitmap": "outline",
             as_charp (table));
    fflush (stderr);
    // NOTE: after some turns of the loop, which saves the size put back
    [self performSelector: @selector(quit) withObject: nil afterDelay: 0.5];
  }
  NSArray* pv= [[phases objectAtIndex: phase] componentsSeparatedByString: @":"];
  NSString* kind= [pv objectAtIndex: 0];
  NSString* arg= [pv count] > 1? [pv objectAtIndex: 1]: @"1";
  NSWindow* win= [NSApp keyWindow];
  if (!win) win= [[NSApp orderedWindows] firstObject];
  NSView* canvas= find_canvas ([win contentView]);
  ns_simple_widget_rep* wid= canvas?
    (ns_simple_widget_rep*) (widget_rep*) [(id) canvas widget]: NULL;
  NSScrollView* sv= find_document_scroll_view ([win contentView]);
  if (!wid || !sv) {
    fprintf (stderr, "TEXMACS_NS_BENCH no document\n");
    [timer invalidate];
    _exit (1);
  }
  bool done= false;
  double t0= ns_bench_now ();
  if ([kind isEqualToString: @"repaint"]) {
    wid->invalidate_all ();
    the_gui->force_update ();
    done= ++step >= [arg intValue];
  }
  else if ([kind isEqualToString: @"scroll"] ||
           [kind isEqualToString: @"hscroll"] ||
           [kind isEqualToString: @"down"] ||
           [kind isEqualToString: @"right"]) {
    bool h= [kind isEqualToString: @"hscroll"] || [kind isEqualToString: @"right"];
    bool one= [kind isEqualToString: @"down"] || [kind isEqualToString: @"right"];
    int n= [arg intValue];
    double st= get_env ("TEXMACS_NS_SCROLL_STEP") == ""? 40.0:
               as_double (get_env ("TEXMACS_NS_SCROLL_STEP"));
    NSClipView* clip= [sv contentView];
    NSPoint p= [clip bounds].origin;
    double d= one? (n < 0? -st: st): (step < n? st: -st);
    if (h) p.x += d;
    else   p.y += d;
    [clip scrollToPoint: [clip constrainBoundsRect:
                           NSMakeRect (p.x, p.y, [clip bounds].size.width,
                                       [clip bounds].size.height)].origin];
    [sv reflectScrolledClipView: clip];
    done= ++step >= (one? abs (n): 2*n);
  }
  else if ([kind isEqualToString: @"zoom"]) {
    eval ("(set-window-zoom-factor " * as_string ([arg doubleValue]) * ")");
    // the change of size, the typesetting and the repaint: several updates
    for (int i= 0, clean= 0; i < 50 && clean < 2; i++) {
      the_gui->force_update ();
      clean= wid->is_invalid ()? 0: clean + 1;
    }
    done= true;
  }
  else if ([kind isEqualToString: @"snap"]) {
    // the window, as TEXMACS_NS_SCROLL saves it (not timed)
    static int nr= 0;
    NSView* v= [[win contentView] superview];
    NSBitmapImageRep* rep= [v bitmapImageRepForCachingDisplayInRect: [v bounds]];
    [v cacheDisplayInRect: [v bounds] toBitmapImageRep: rep];
    ns_draw_gpu_canvases (v, rep);
    NSData* data= [rep representationUsingType: NSBitmapImageFileTypePNG
                                    properties: [NSDictionary dictionary]];
    string dir= get_env ("TEXMACS_NS_SNAPSHOT");
    if (dir == "") dir= ".";
    [data writeToFile: to_nsstring (dir * "/bench-" * as_string (nr++) * ".png")
           atomically: NO];
    phase++; step= 0;
    paint0= ns_bench_paint; display0= ns_bench_display; move0= ns_bench_move; repaint0= ns_bench_repaint; pixels0= ns_bench_pixels;
    return;
  }
  else done= true;
  walls << (ns_bench_now () - t0);
  if (done) {
    [self finishPhase: [phases objectAtIndex: phase]];
    phase++; step= 0;
    paint0= ns_bench_paint; display0= ns_bench_display; move0= ns_bench_move; repaint0= ns_bench_repaint; pixels0= ns_bench_pixels;
  }
  NS_ENTRY_END ("the benchmark (TEXMACS_NS_BENCH)")
}
@end

@interface TMDropHelper : NSObject
- (void) drop: (NSTimer*) timer;
@end

@implementation TMDropHelper
- (void) drop: (NSTimer*) timer
{
  NS_ENTRY_BEGIN
  (void) timer;
  NSWindow* win= [NSApp keyWindow];
  if (!win) win= [[NSApp orderedWindows] firstObject];
  NSView* v= find_canvas ([win contentView]);
  ns_test_drop (v, to_nsstring (get_env ("TEXMACS_NS_DROP")));
  fprintf (stderr, "TEXMACS_NS_DROP %s\n", v? "done": "no canvas");
  NS_ENTRY_END ("the drop test (TEXMACS_NS_DROP)")
}
@end

// NOTE: when the environment variable TEXMACS_NS_OPEN is set, TeXmacs
// sends itself after two seconds the Apple event by which macOS gives it a
// document (the Finder, open): an open of the file TEXMACS_NS_OPEN, or the
// reopen of the application for "reopen" (an event to the own process
// needs no permission); for the tests of a headless TeXmacs (#891)

@interface TMOpenHelper : NSObject
- (void) open: (NSTimer*) timer;
@end

@implementation TMOpenHelper
- (void) open: (NSTimer*) timer
{
  NS_ENTRY_BEGIN
  (void) timer;
  const char* what= getenv ("TEXMACS_NS_OPEN");
  NSAppleEventDescriptor* me= [NSAppleEventDescriptor currentProcessDescriptor];
  bool reopen= strcmp (what, "reopen") == 0;
  NSAppleEventDescriptor* ev= [NSAppleEventDescriptor
    appleEventWithEventClass: kCoreEventClass
                     eventID: reopen? kAEReopenApplication: kAEOpenDocuments
            targetDescriptor: me returnID: kAutoGenerateReturnID
               transactionID: kAnyTransactionID];
  if (!reopen) {
    NSURL* u= [NSURL fileURLWithPath: [NSString stringWithUTF8String: what]];
    NSAppleEventDescriptor* list= [NSAppleEventDescriptor listDescriptor];
    [list insertDescriptor: [NSAppleEventDescriptor descriptorWithFileURL: u]
                   atIndex: 0];
    [ev setParamDescriptor: list forKeyword: keyDirectObject];
  }
  // (the handler runs at once, in this call; AppKit suspends the event
  // for its reply, which only times out: no reply is asked for)
  NSError* err= nil;
  [ev sendEventWithOptions: NSAppleEventSendNoReply timeout: 5 error: &err];
  fprintf (stderr, "TEXMACS_NS_OPEN sent\n");
  NS_ENTRY_END ("the open test (TEXMACS_NS_OPEN)")
}
@end

// NOTE: when the environment variable TEXMACS_NS_PRESS is set, its steps
// (separated by ";") are done after four seconds, one per second: a label
// presses the button, the tab or the segment with this label

static void
ns_editable_fields (NSView* v, NSMutableArray* a) {
  if ([v isKindOfClass: [NSTextField class]] && [(NSTextField*) v isEditable]
      && ![v isHiddenOrHasHiddenAncestor])
    [a addObject: v];
  for (NSView* sub in [v subviews]) ns_editable_fields (sub, a);
}

static bool
ns_fill_field (NSWindow* win, NSString* spec) {
  // "field:<n>=<text>": the text is typed in the n-th editable field of the
  // window, followed by return
  NSRange eq= [spec rangeOfString: @"="];
  if (eq.location == NSNotFound) return false;
  int n= [[spec substringWithRange: NSMakeRange (6, eq.location - 6)] intValue];
  NSString* text= [spec substringFromIndex: eq.location + 1];
  NSMutableArray* a= [NSMutableArray array];
  ns_editable_fields ([win contentView], a);
  if (n < 0 || n >= (int) [a count]) return false;
  NSTextField* f= [a objectAtIndex: n];
  [win makeFirstResponder: f];
  NSText* ed= (NSText*) [win firstResponder];
  if (![ed isKindOfClass: [NSText class]]) ed= [win fieldEditor: YES forObject: f];
  [ed selectAll: nil];
  [ed insertText: text];
  [ed doCommandBySelector: @selector(insertNewline:)];
  return true;
}

static bool
ns_press (NSView* v, NSString* label) {
  if ([v isKindOfClass: [NSTabView class]]) {
    for (NSTabViewItem* it in [(NSTabView*) v tabViewItems])
      if ([[it label] isEqualToString: label]) {
        [(NSTabView*) v selectTabViewItem: it];
        return true;
      }
  }
  if ([v isKindOfClass: [NSSegmentedControl class]]) {
    NSSegmentedControl* sc= (NSSegmentedControl*) v;
    for (NSInteger i=0; i<[sc segmentCount]; i++)
      if ([[sc labelForSegment: i] isEqualToString: label]) {
        [sc setSelectedSegment: i];
        [sc sendAction: [sc action] to: [sc target]];
        return true;
      }
  }
  if ([v isKindOfClass: [NSButton class]] &&
      [[(NSButton*) v title] isEqualToString: label]) {
    [(NSButton*) v performClick: nil];
    return true;
  }
  for (NSView* sub in [v subviews])
    if (ns_press (sub, label)) return true;
  return false;
}

static void
ns_dump_view (NSView* v, int depth) {
  NSRect f= [v frame];
  NSString* extra= @"";
  if ([v isKindOfClass: [NSTextField class]])
    extra= [(NSTextField*) v stringValue];
  if ([v isKindOfClass: [NSStackView class]])
    extra= [NSString stringWithFormat: @"%s dist %ld hug %.0f/%.0f",
             [(NSStackView*) v orientation] == NSUserInterfaceLayoutOrientationVertical? "V": "H",
             (long) [(NSStackView*) v distribution],
             [v contentHuggingPriorityForOrientation: NSLayoutConstraintOrientationHorizontal],
             [(NSStackView*) v huggingPriorityForOrientation: NSLayoutConstraintOrientationHorizontal]];
  fprintf (stderr, "VIEW %*s%s %.0f,%.0f %.0fx%.0f %s%s\n", 2*depth, "",
           [NSStringFromClass ([v class]) UTF8String],
           f.origin.x, f.origin.y, f.size.width, f.size.height,
           [v isHidden]? "hidden ": "", [extra UTF8String]);
  if (depth > 40) return;
  for (NSView* w in [v subviews]) ns_dump_view (w, depth + 1);
}

@interface TMPressHelper : NSObject
- (void) press: (NSTimer*) timer;
@end

@implementation TMPressHelper
- (void) press: (NSTimer*) timer
{
  NS_ENTRY_BEGIN
  // NOTE: several steps are separated by ";", one per second
  static int step= 0;
  NSArray* steps= [to_nsstring (get_env ("TEXMACS_NS_PRESS"))
                    componentsSeparatedByString: @";"];
  if (step >= (int) [steps count]) { [timer invalidate]; return; }
  NSString* label= [steps objectAtIndex: step++];
  if (step >= (int) [steps count]) [timer invalidate];
  bool done= false;
  if ([label isEqualToString: @"dump-views"]) {
    // the views of the windows, with their frames
    for (NSWindow* win in [NSApp orderedWindows]) {
      fprintf (stderr, "WINDOW %s\n", [[win title] UTF8String]);
      ns_dump_view ([win contentView], 1);
    }
    return;
  }
  if ([label isEqualToString: @"abort-modal"]) {
    // the modal window (for instance a file panel) is closed
    NSWindow* w= [NSApp modalWindow];
    fprintf (stderr, "TEXMACS_NS_PRESS modal %s\n",
             w? [NSStringFromClass ([w class]) UTF8String]: "none");
    if (w) {
      [NSApp abortModal];
      [w orderOut: nil];
    }
    return;
  }
  for (NSWindow* win in [[[NSApp orderedWindows] copy] autorelease])
    if (!done && [win isVisible]) {
      if ([label hasPrefix: @"field:"]) done= ns_fill_field (win, label);
      else done= ns_press ([win contentView], label);
    }
  fprintf (stderr, "TEXMACS_NS_PRESS %s\n", done? "done": "not found");
  NS_ENTRY_END ("the press test (TEXMACS_NS_PRESS)")
}
@end

void
ns_gui_rep::event_loop () {
  [NSApp finishLaunching];
  need_update ();
  // NOTE: the menus of TeXmacs show the keyboard shortcuts but leave the keys
  // to the editor; the text fields get the usual editing shortcuts here
  [NSEvent addLocalMonitorForEventsMatchingMask: NSEventMaskKeyDown
            handler: ^NSEvent* (NSEvent* e) {
      NSEventModifierFlags m= [e modifierFlags] &
        NSEventModifierFlagDeviceIndependentFlagsMask;
      id r= [[NSApp keyWindow] firstResponder];
      if (![r isKindOfClass: [NSText class]] ||
          (m & ~NSEventModifierFlagShift) != NSEventModifierFlagCommand)
        return e;
      NSString* c= [e charactersIgnoringModifiers];
      SEL sel= NULL;
      if ([c isEqualToString: @"c"]) sel= @selector(copy:);
      else if ([c isEqualToString: @"x"]) sel= @selector(cut:);
      else if ([c isEqualToString: @"v"]) sel= @selector(paste:);
      else if ([c isEqualToString: @"a"]) sel= @selector(selectAll:);
      else if ([c isEqualToString: @"z"])
        sel= (m & NSEventModifierFlagShift)? @selector(redo:): @selector(undo:);
      else if ([c isEqualToString: @"Z"]) sel= @selector(redo:);
      if (sel && [NSApp sendAction: sel to: nil from: nil]) return nil;
      return e;
    }];
  if (!is_headless () &&
      (get_env ("TEXMACS_NS_TYPE") != "" || get_env ("TEXMACS_NS_SNAPSHOT") != "" ||
       get_env ("TEXMACS_NS_BENCH") != "")) {
    // NOTE: when testing, TeXmacs is started in the background; the window
    // must be the key window, otherwise the editor loses its focus
    [NSApp activateIgnoringOtherApps: YES];
    [[[NSApp windows] firstObject] makeKeyAndOrderFront: nil];
  }
  if (get_env ("TEXMACS_NS_SCROLL") != "") {
    TMScrollHelper* h= [[TMScrollHelper alloc] init];
    NSTimer* t= [NSTimer timerWithTimeInterval: 0.05 target: h
                                      selector: @selector(step:)
                                      userInfo: nil repeats: YES];
    [t setFireDate: [NSDate dateWithTimeIntervalSinceNow: 3.0]];
    [[NSRunLoop currentRunLoop] addTimer: t forMode: NSRunLoopCommonModes];
  }
  if (get_env ("TEXMACS_NS_BENCH") != "") {
    // NOTE: a step at each turn of the loop (the events in between)
    TMBenchHelper* h= [[TMBenchHelper alloc] init];
    NSTimer* t= [NSTimer timerWithTimeInterval: 0.001 target: h
                                      selector: @selector(step:)
                                      userInfo: nil repeats: YES];
    [t setFireDate: [NSDate dateWithTimeIntervalSinceNow: 4.0]];
    [[NSRunLoop currentRunLoop] addTimer: t forMode: NSRunLoopCommonModes];
  }
  if (get_env ("TEXMACS_NS_DROP") != "") {
    TMDropHelper* h= [[TMDropHelper alloc] init];
    NSTimer* t= [NSTimer timerWithTimeInterval: 3.0 target: h
                                      selector: @selector(drop:)
                                      userInfo: nil repeats: NO];
    [[NSRunLoop currentRunLoop] addTimer: t forMode: NSRunLoopCommonModes];
  }
  if (get_env ("TEXMACS_NS_OPEN") != "") {
    TMOpenHelper* h= [[TMOpenHelper alloc] init];
    NSTimer* t= [NSTimer timerWithTimeInterval: 2.0 target: h
                                      selector: @selector(open:)
                                      userInfo: nil repeats: NO];
    [[NSRunLoop currentRunLoop] addTimer: t forMode: NSRunLoopCommonModes];
  }
  if (get_env ("TEXMACS_NS_PRESS") != "") {
    // NOTE: also in modal dialogs
    TMPressHelper* h= [[TMPressHelper alloc] init];
    NSTimer* t= [NSTimer timerWithTimeInterval: 1.0 target: h
                                      selector: @selector(press:)
                                      userInfo: nil repeats: YES];
    [t setFireDate: [NSDate dateWithTimeIntervalSinceNow: 4.0]];
    [[NSRunLoop currentRunLoop] addTimer: t forMode: NSRunLoopCommonModes];
  }
  if (get_env ("TEXMACS_NS_MENUS") != "") {
    TMMenuPrinter* h= [[TMMenuPrinter alloc] init];
    [NSTimer scheduledTimerWithTimeInterval: 3.0 target: h
                                   selector: @selector(print:)
                                   userInfo: nil repeats: NO];
  }
  if (get_env ("TEXMACS_NS_TYPE") != "" || get_env ("TEXMACS_NS_CLICK") != "") {
    TMTypeHelper* h= [[TMTypeHelper alloc] init];
    [NSTimer scheduledTimerWithTimeInterval: 2.0 target: h
                                   selector: @selector(type:)
                                   userInfo: nil repeats: NO];
  }
  if (get_env ("TEXMACS_NS_SNAPSHOT") != "") {
    // NOTE: also while menus are tracked or dialogs are modal
    TMSnapshotHelper* h= [[TMSnapshotHelper alloc] init];
    NSTimer* t= [NSTimer timerWithTimeInterval: 3.0 target: h
                                      selector: @selector(snapshot:)
                                      userInfo: nil repeats: YES];
    [[NSRunLoop currentRunLoop] addTimer: t forMode: NSRunLoopCommonModes];
  }
  gui_test_start (); // TEXMACS_TEST_SCRIPT=<file>: a scripted test
  [NSApp run];
}

/* interface ******************************************************************/
#pragma mark GUI interface

//static display cur_display= NULL;

static NSAutoreleasePool *pool = nil;
//static NSApplication *app = nil;


/******************************************************************************
* Main routines
******************************************************************************/

/*! Quitting from the application menu goes through TeXmacs, which asks
 about unsaved documents. */
/*! The application: the events (keys, mouse, menus, the actions of the
 controls, the delegates of the windows, drag and drop) go through sendEvent,
 where an exception which nothing caught is reported (see NS_ENTRY_BEGIN)
 instead of aborting TeXmacs or being only logged by AppKit (#621) */
@interface TMApplication : NSApplication
@end

@implementation TMApplication
- (void) sendEvent: (NSEvent*) event
{
  NS_ENTRY_BEGIN
    [super sendEvent: event];
  NS_ENTRY_END ("the processing of an event")
}
@end

@interface TMQuitHelper : NSObject
- (void) quit: (id) sender;
@end

@implementation TMQuitHelper
- (void) quit: (id) sender
{
  NS_ENTRY_BEGIN
  (void) sender;
  exec_delayed (scheme_cmd ("(safely-quit-TeXmacs)"));
  the_gui->need_update ();
  NS_ENTRY_END ("-[TMQuitHelper quit:]")
}
@end

/*! Follows the appearance of the application (light or dark), which
 changes with that of the system when the theme is the default one: the
 icons drawn by TeXmacs in its canvases are drawn again in the variant of
 the new appearance. Those of the native controls (menus, icon bars) follow
 by themselves, since they are drawn in the appearance of their view (see
 to_nsimage in ns_ui_element.mm). */
@interface TMAppearanceObserver : NSObject
{
  string theme;
}
@end

@implementation TMAppearanceObserver
- (id) init
{
  if ((self= [super init])) {
    theme= ns_icon_theme ();
    [NSApp addObserver: self forKeyPath: @"effectiveAppearance"
               options: 0 context: NULL];
  }
  return self;
}

- (void) observeValueForKeyPath: (NSString*) path ofObject: (id) object
                         change: (NSDictionary*) change context: (void*) context
{
  NS_ENTRY_BEGIN
  (void) path; (void) object; (void) change; (void) context;
  string now= ns_icon_theme ();
  if (now == theme) return;
  theme= now;
  ns_simple_widget_rep::invalidate_every ();
  if (the_gui) the_gui->force_update ();
  NS_ENTRY_END ("-[TMAppearanceObserver observeValueForKeyPath:...]")
}
@end

/* A headless TeXmacs (-headless, texmacs --mcp started by an agent such as
 the Claude app) made from the executable of the bundle is a running
 instance of the application for LaunchServices, although it has no icon
 in the Dock and no window (NSApplicationActivationPolicyProhibited, the
 type "BackgroundOnly" of lsappinfo). LaunchServices may then give it the
 documents opened in the Finder, the Dock or by open, and the reopen of the
 application (open -a), even while a TeXmacs with an interface runs: the
 documents were opened in the headless process, where nobody saw them
 (#891). Such a process does not open them: it hands them over to a new
 instance of the application, with an interface (a new instance, and not
 the instance which runs: LaunchServices would choose the headless process
 again, and an Apple event to another process needs the permission of the
 user to control it). Out of a bundle (texmacs.bin of a build), or when
 the launch fails, the documents are refused, with a line on the terminal
 (the log of the MCP server). The process cannot leave LaunchServices: the
 application (NSApp) checks in when it is made, and the spell service and
 the images make it before gui_open. TEXMACS_NS_HAND_OVER=log: for the
 tests, the line only, no launch. */

static string
ns_url_names (NSArray<NSURL*>* urls) {
  string r;
  for (NSURL* u in urls) {
    if (N(r) > 0) r << ", ";
    r << from_nsstring_utf8 ([u isFileURL]? [u path]: [u absoluteString]);
  }
  return N(r) == 0? string ("(none, a reopen)"): r;
}

static void
ns_hand_over (NSArray<NSURL*>* urls) {
  NSBundle* b= [NSBundle mainBundle];
  NSURL* app= [b bundleURL];
  string names= ns_url_names (urls);
  bool bundled= [b bundleIdentifier] != nil && app != nil &&
                [[[app pathExtension] lowercaseString] isEqualToString: @"app"];
  if (get_env ("TEXMACS_NS_HAND_OVER") == "log") {
    cout << "Cocoa: headless, given by macOS, handed over"
         << (bundled? " to a new instance": " to nobody (no bundle)")
         << " (TEXMACS_NS_HAND_OVER=log: not done): " << names << LF;
    return;
  }
  if (!bundled) {
    cout << "Cocoa: headless, the documents given by macOS are not opened "
         << "(no application bundle to hand them over to): " << names << LF;
    return;
  }
  if (@available (macOS 10.15, *)) {
    cout << "Cocoa: headless, the documents given by macOS are handed over "
         << "to a new instance of " << from_nsstring_utf8 ([app path])
         << ": " << names << LF;
    NSWorkspaceOpenConfiguration* c=
      [NSWorkspaceOpenConfiguration configuration];
    [c setCreatesNewApplicationInstance: YES];
    [c setActivates: YES];
    void (^done)(NSRunningApplication*, NSError*)=
      ^(NSRunningApplication* r, NSError* e) {
        (void) r;
        // (on a queue of NSWorkspace, not the main thread: stderr only)
        if (e) fprintf (stderr, "Cocoa: headless, the new instance of "
                        "TeXmacs could not be started: %s\n",
                        [[e localizedDescription] UTF8String]); };
    NSWorkspace* ws= [NSWorkspace sharedWorkspace];
    if ([urls count] == 0)
      [ws openApplicationAtURL: app configuration: c completionHandler: done];
    else
      [ws openURLs: urls withApplicationAtURL: app configuration: c
         completionHandler: done];
  }
  else
    cout << "Cocoa: headless, the documents given by macOS are not opened "
         << "(macOS 10.15 is needed to hand them over): " << names << LF;
}

/*! The delegate of the application: the files and URLs given by macOS
 (Finder, the Dock, open, the links tmfs://), and the requests to quit from
 outside of TeXmacs (the Dock, logout), which TeXmacs handles itself, with
 its questions about the unsaved documents (see QTMGuiHelper::eventFilter).
 A headless TeXmacs hands the files over (see ns_hand_over) */
@interface TMNSAppDelegate : NSObject <NSApplicationDelegate>
@end

@implementation TMNSAppDelegate
- (void) application: (NSApplication*) app openURLs: (NSArray<NSURL*>*) urls
{
  (void) app;
  NS_ENTRY_BEGIN
  if (is_headless ()) { ns_hand_over (urls); return; }
  // as in Qt: the untitled, unmodified buffer of the start is replaced by
  // the first file, the others (and any file opened later) get new windows;
  // load-buffer-from-system chooses when the command runs (#739)
  // the path of a file is taken as it is: a*b.tm or a:b.tm is not a
  // pattern nor a list of paths (#905)
  for (NSURL* u in urls) {
    url name= [u isFileURL]?
      url_system_literal (from_nsstring_utf8 ([u path])):
      url_system (from_nsstring_utf8 ([u absoluteString]));
    exec_delayed (scheme_cmd (list_object (symbol_object ("load-buffer-from-system"),
                                           object (name))));
  }
  if (the_gui) the_gui->need_update ();
  NS_ENTRY_END ("application:openURLs:")
}

- (BOOL) applicationShouldHandleReopen: (NSApplication*) app
                    hasVisibleWindows: (BOOL) visible
{
  // (open -a, a click in the Dock, while this instance runs; with an
  // interface: what AppKit does, which is nothing without a window)
  (void) app; (void) visible;
  NS_ENTRY_BEGIN
  if (is_headless ()) { ns_hand_over (@[]); return NO; }
  NS_ENTRY_END ("applicationShouldHandleReopen:hasVisibleWindows:")
  return YES;
}

- (NSApplicationTerminateReply) applicationShouldTerminate: (NSApplication*) app
{
  // NOTE: TeXmacs itself ends by stopping the loop (see update), so this
  // only comes from outside
  (void) app;
  NS_ENTRY_BEGIN
    exec_delayed (scheme_cmd ("(safely-quit-TeXmacs)"));
    if (the_gui) the_gui->need_update ();
  NS_ENTRY_END ("applicationShouldTerminate:")
  return NSTerminateCancel;
}

- (BOOL) applicationSupportsSecureRestorableState: (NSApplication*) app
{
  (void) app;
  return YES;
}
@end

@interface TMMainMenu : NSMenu
@end

@implementation TMMainMenu
- (BOOL)performKeyEquivalent:(NSEvent *)event
{
  // only the application menu (Quit, Hide) uses native key equivalents;
  // TeXmacs menus keep shortcut labels while all keys reach the editor
  if ([self numberOfItems] > 0) {
    NSMenu* app= [[self itemAtIndex: 0] submenu];
    if (app) return [app performKeyEquivalent: event];
  }
  return NO;
}
@end

static void
make_main_menu () {
  // The main menu (there is no nib); the menus of TeXmacs are added after
  // the application menu (see TMMenuHelper)
  static TMQuitHelper* quit_helper= [[TMQuitHelper alloc] init];
  NSMenu* main= [[[TMMainMenu alloc] initWithTitle: @"MainMenu"] autorelease];
  NSMenuItem* app_item= [[[NSMenuItem alloc] initWithTitle: @"TeXmacs"
                                                    action: NULL
                                             keyEquivalent: @""] autorelease];
  NSMenu* app= [[[NSMenu alloc] initWithTitle: @"TeXmacs"] autorelease];
  [app addItemWithTitle: @"About TeXmacs"
                 action: @selector(orderFrontStandardAboutPanel:)
          keyEquivalent: @""];
  [app addItem: [NSMenuItem separatorItem]];
  [app addItemWithTitle: @"Hide TeXmacs" action: @selector(hide:)
          keyEquivalent: @"h"];
  NSMenuItem* others= [app addItemWithTitle: @"Hide Others"
                                     action: @selector(hideOtherApplications:)
                              keyEquivalent: @"h"];
  [others setKeyEquivalentModifierMask:
            NSEventModifierFlagCommand | NSEventModifierFlagOption];
  [app addItemWithTitle: @"Show All"
                 action: @selector(unhideAllApplications:)
          keyEquivalent: @""];
  [app addItem: [NSMenuItem separatorItem]];
  NSMenuItem* quit= [app addItemWithTitle: @"Quit TeXmacs"
                                   action: @selector(quit:)
                            keyEquivalent: @"q"];
  [quit setTarget: quit_helper];
  [app_item setSubmenu: app];
  [main addItem: app_item];
  [NSApp setMainMenu: main];
}

void gui_open (int& argc, char** argv)
  // start the gui
{
  // black, white, red... are set here, as in the other ports without
  // QTTEXMACS: without this, they are all 0, a transparent black, which is
  // what the unknown color names give (#656)
  initialize_colors ();
  // headless: also when the application was made earlier (the spell service
  // or the images of the MacOS plugin may make it before the interface)
  if (NSApp && is_headless ())
    [NSApp setActivationPolicy: NSApplicationActivationPolicyProhibited];
  if (!NSApp) {
    // initialize app (an instance of TMApplication)
    [TMApplication sharedApplication];
    // NOTE: the menu bar is made by make_main_menu
    // NOTE: needed for a menu bar when TeXmacs is not in a bundle;
    // headless (-headless): no icon in the Dock and no menu bar
    [NSApp setActivationPolicy: is_headless ()
             ? NSApplicationActivationPolicyProhibited
             : NSApplicationActivationPolicyRegular];
    // NOTE: otherwise these items are added to the Edit menu each time the
    // menu bar is rebuilt
    NSUserDefaults* d= [NSUserDefaults standardUserDefaults];
    [d setBool: YES forKey: @"NSDisabledDictationMenuItem"];
    [d setBool: YES forKey: @"NSDisabledCharacterPaletteMenuItem"];
    // NOTE: the files on the command line are opened by TeXmacs, not a
    // second time by AppKit (as in Qt); the windows are not restored (as
    // registered defaults, not written in the preferences of the domain,
    // which other versions of TeXmacs share)
    [d registerDefaults: @{ @"NSTreatUnknownArgumentsAsOpen": @NO,
                            @"NSQuitAlwaysKeepsWindows": @NO,
                            @"ApplePersistenceIgnoreState": @YES }];
    // TEXMACS_NS_SCROLLERS=always: for the tests, the scroll bars which are
    // always shown (System Settings), for this process only
    if (get_env ("TEXMACS_NS_SCROLLERS") == "always")
      [d setVolatileDomain: @{ @"AppleShowScrollBars": @"Always" }
                   forName: NSArgumentDomain];
    if (![NSApp mainMenu]) make_main_menu ();
    static TMNSAppDelegate* delegate= [[TMNSAppDelegate alloc] init];
    [NSApp setDelegate: delegate];
  }
  if (![NSApp isKindOfClass: [TMApplication class]])
    debug_aqua << "the application was made before gui_open: the exceptions "
               << "of the events are not reported\n";
  ns_follow_theme ();
  ns_follow_canvas ();
  static TMAppearanceObserver* observer= [[TMAppearanceObserver alloc] init];
  (void) observer;
  if (!pool) {
    // create autorelease pool 
    pool = [[NSAutoreleasePool alloc] init];
  } else [pool retain];
  
  the_gui = tm_new <ns_gui_rep> (argc, argv);
}

void gui_start_loop ()
  // start the main loop
{
  the_gui->event_loop ();
}

void gui_close ()
  // cleanly close the gui
{
  ASSERT (the_gui != NULL, "gui not yet open");
  [pool release];
  // widgets let go while the gui is deleted must not queue commands in it
  // (#776)
  ns_gui_rep* gui= the_gui;
  set_file_watch_wakeup (NULL); // (no wakeup of a gui which is gone)
  the_gui = NULL;
  tm_delete (gui);
}

void
gui_root_extents (SI& width, SI& height) {   
	// get the screen size
  the_gui->get_extents (width, height);
}

void
gui_maximal_extents (SI& width, SI& height) {
  // get the maximal size of a window (can be larger than the screen size)
  the_gui->get_max_size (width, height);
}

void gui_refresh ()
{
  // update and redraw all windows (e.g. on change of output language)
  // FIXME: add suitable code
}



/******************************************************************************
* Font support
******************************************************************************/

void
set_default_font (string name) {
	(void) name;
  // set the name of the default font
  // this is ignored since Qt handles fonts for the widgets
}

font
get_default_font (bool tt, bool mini, bool bold) {
  (void) tt; (void) mini;
  // get the default font or monospaced font (if tt is true)
	
  // return a null font since this function is not called in the Qt port.
  if (DEBUG_EVENTS) cout << "get_default_font(): SHOULD NOT BE CALLED\n";
  return NULL;
  //return tex_font (this, "ecrm", 10, 300, 0);
}

// load the metric and glyphs of a system font
// you are not obliged to provide any system fonts

void
load_system_font (string family, int size, int dpi,
                  font_metric& fnm, font_glyphs& fng)
{
	(void) family; (void) size; (void) dpi; (void) fnm; (void) fng;
	if (DEBUG_EVENTS) cout << "load_system_font(): SHOULD NOT BE CALLED\n";
}

/******************************************************************************
* Clipboard support
******************************************************************************/

// Copy a selection 't' with string equivalent 's' to the clipboard 'cb'
// and possibly the variants 'sv' and 'sh' for verbatim and html
// Returns true on success
bool
set_selection (string key, tree t,
               string s, string sv, string sh, string format) {
  return the_gui->set_selection (key, t, s, sv, sh, format);
}

  // Retrieve the selection 't' with string equivalent 's' from clipboard 'cb'
  // Returns true on success; sets t to (extern s) for external selections
bool
get_selection (string key, tree& t, string& s, string format) { 
  return the_gui->get_selection (key, t, s, format);
}

  // Clear the selection on clipboard 'cb'
void
clear_selection (string key) {
  the_gui->clear_selection (key);
}


/******************************************************************************
* Miscellaneous
******************************************************************************/
int char_clip=0;

bool is_headless ();

void 
beep () {
  // Issue a beep (not in a headless process)
  if (!is_headless ()) NSBeep ();
}

void 
needs_update () {
  the_gui->need_update ();
}

bool check_event (int type)
  // Check whether an event of one of the above types has occurred;
  // we check for keyboard events while repainting windows
{ return the_gui->check_event(type); }

void image_gc (string name) {
  // Garbage collect images of a given name (may use wildcards)
  // NOTE: the kernel never calls it; SDL and Vue forward it to the image
  // cache of MuPDF, and the pictures of Cocoa have no such cache
  (void) name;
}

void
show_help_balloon (widget balloon, SI x, SI y) {
  // Display a help balloon at position (x, y); the help balloon should
  // disappear as soon as the user presses a key or moves the mouse
  the_gui->show_help_balloon (balloon, x, y);
}

/*! Display a popup help balloon at window coordinates x, y (as in the Qt
 interface, it is shown a little later by update ()). */
void
ns_gui_rep::show_help_balloon (widget wid, SI x, SI y) {
  if (!has_current_window ()) return;
  if (popup_wid_time > 0) return;
  _popup_wid = popup_window_widget (wid, "Balloon");
  SI winx, winy;
  get_position (get_window (concrete_window()->win), winx, winy);
  set_position (_popup_wid, x+winx, y+winy);
  popup_wid_time = texmacs_time() + 66;
}

void
show_wait_indicator (widget base, string message, string argument) {
  // Display a wait indicator with a message and an optional argument
  // The indicator might for instance be displayed at the center of
  // the base widget which triggered the lengthy operation;
  // the indicator should be removed if the message is empty
  the_gui->show_wait_indicator(base,message,argument); 
}

void
external_event (string type, time_t t) {
  // External events, such as pushing a button of a remote infrared commander
#if 0
  QTMWidget *tm_focus = qobject_cast<QTMWidget*>(qApp->focusWidget());
  if (tm_focus) {
    simple_widget_rep *wid = tm_focus->tm_widget();
    if (wid) the_gui -> process_keypress (wid, type, t);
  }
#endif
}


/******************************************************************************
 * Delayed commands
 ******************************************************************************/

command_queue::command_queue() : lapse (0), wait (true) { }
command_queue::~command_queue() { clear_pending(); /* implicit */ }

void
command_queue::exec (object cmd) {
  q << cmd;
  start_times << (((time_t) texmacs_time ()) - 1000000000);
  lapse = texmacs_time();
  the_gui->need_update();
  wait= true;
}

void
command_queue::exec_pause (object cmd) {
  q << cmd;
  start_times << ((time_t) texmacs_time ());
  lapse = texmacs_time();
  the_gui->need_update();
  wait= true;
}

void
command_queue::exec_pending () {
  array<object> a = q;
  array<time_t> b = start_times;
  q = array<object> (0);
  start_times = array<time_t> (0);
  int i, n = N(a);
  for (i = 0; i<n; i++) {
    time_t now =  texmacs_time ();
    if ((now - b[i]) >= 0) {
      // (an error in one of them is reported, and the others, taken out
      // of the queue already, still run: #621)
      object obj= object (false);
      try {
        obj= call (a[i]);
      }
      catch (string& msg) {
        ns_report_exception ("a delayed command", msg);
      }
      catch (std::exception& e) {
        ns_report_exception ("a delayed command", string (e.what ()));
      }
      if (is_int (obj) && (now - b[i] < 1000000000)) {
        time_t pause = as_int (obj);
        //cout << "pause = " << obj << "\n";
        q << a[i];
        start_times << (now + pause);
      }
    }
    else {
      q << a[i];
      start_times << b[i];
    }
  }
  if (N(q) > 0) {
    wait = true;  // wait_for_delayed_commands
    lapse = start_times[0];
    int n = N(start_times);
    for (i = 1; i<n; i++) {
      if (lapse > start_times[i]) lapse = start_times[i];
    }
  } else
    wait = false;
}

bool
command_queue::has_due (time_t now) {
  for (int i= 0; i < N(start_times); i++)
    if (now - start_times[i] >= 0) return true;
  return false;
}

bool
ns_gui_rep::test_busy () {
  return !waiting_events.is_empty () || needing_update ||
         delayed_commands.has_due (texmacs_time ());
}

void
command_queue::clear_pending () {
  q = array<object> (0);
  start_times = array<time_t> (0);
  wait = false;
}

bool
command_queue::must_wait (time_t now) const {
  return wait && (lapse <= now);
}


/******************************************************************************
 * Delayed commands interface
 ******************************************************************************/

void exec_delayed (object cmd) {
  the_gui->delayed_commands.exec (cmd);
}
void exec_delayed_pause (object cmd) {
  the_gui->delayed_commands.exec_pause (cmd);
}
void clear_pending_commands () {
  the_gui->delayed_commands.clear_pending ();
}


/******************************************************************************
 * Queued events
 ******************************************************************************/

event_queue::event_queue() : n(0) { }

void
event_queue::append (const queued_event& ev) {
  q << ev;
  ++n;
}

queued_event
event_queue::next () {
  if (is_nil(q))
    return queued_event();
  queued_event ev = q->item;
  q = q->next;
  --n;
  return ev;
}

bool
event_queue::is_empty() const {
  ASSERT (!(n!=0 && is_nil(q)), "WTF?");
  return n == 0;
}

int
event_queue::size() const {
  return n;
}




string
gui_version () {
  return "ns";
}
