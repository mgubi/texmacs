/******************************************************************************
* Map TeXmacs tree-view role declarations and callbacks to native tree rows.
* Distributed under the GNU General Public License, version 3 or later.
******************************************************************************/
#include <array>
#include <map>
#include "winui_accessory.hpp"
#include "winui_field_value.hpp"
#include "winui_widget.hpp"
#include "scheme.hpp"
#include "analyze.hpp"
#include "modification.hpp"

namespace {
  struct roles {
    int count= 0, display= -1, tooltip= -1, icon= -1, action= -1;
    std::array<int,10> user;
    roles () { user.fill (-1); }
  };
  struct tree_source: std::enable_shared_from_this<tree_source> {
    command cmd;
    std::map<int,roles> formats;

    tree_source (command cb, tree declarations): cmd (cb) {
      if (is_atomic (declarations)) return;
      for (int i= 0; i < N (declarations); ++i) {
        tree declaration= declarations[i];
        if (is_atomic (declaration)) continue;
        auto& r= formats[int (L (declaration))];
        r.count= N (declaration);
        for (int j= 0; j < r.count; ++j) {
          if (!is_atomic (declaration[j])) continue;
          string role= declaration[j]->label;
          if (role == "DisplayRole") r.display= j;
          else if (role == "ToolTipRole") r.tooltip= j;
          else if (role == "DecorationRole") r.icon= j;
          else if (role == "CommandRole") r.action= j;
          else if (starts (role,"UserRole:"))
            r.user[max (0,min (9,as_int (role (9,N(role)))-1))]= j;
        }
      }
    }
    static bool has_string (tree t,int i) {
      return is_compound (t) && i >= 0 && i < N(t) && is_atomic (t[i]);
    }
    winui_tree_item row (tree t) {
      auto found= formats.find (int (L(t)));
      roles r= found == formats.end () ? roles () : found->second;
      string tag= is_atomic (t) ? t->label : as_string (L(t));
      winui_tree_item item;
      item.label= winui_field_value (has_string (t,r.display) ? t[r.display]->label : tag);
      if (has_string (t,r.tooltip)) item.tooltip= winui_field_value (t[r.tooltip]->label);
      if (has_string (t,r.icon)) item.icon= winui_field_value (t[r.icon]->label);
      auto self= shared_from_this ();
      item.activate= [self,t,r] (int buttons) mutable {
        if (is_nil (self->cmd)) return;
        object args= list_object (object (buttons));
        args= cons (has_string (t,r.action) ? object (t[r.action]->label) : object (t),args);
        for (int i: r.user) {
          if (!has_string (t,i)) break;
          args= cons (object (t[i]->label),args);
        }
        self->cmd (args);
      };
      if (is_compound (t) && N(t) > r.count)
        item.children= [self,t,r] () mutable {
          std::vector<winui_tree_item> result;
          for (int i= r.count; i < N(t); ++i) result.push_back (self->row (t[i]));
          return result;
        };
      return item;
    }
  };

  class tree_watch: public observer_rep {
    std::function<void()> invalidate;
    tree& root;
  public:
    tree_watch (tree& r,std::function<void()> dirty): invalidate(std::move(dirty)),root(r) {}
    void announce (tree&,modification mod) override {
      if (mod->k != MOD_SET_CURSOR) invalidate ();
    }
    void notify_assign (tree& original,tree replacement) override {
      if (strong_equal(root,original)) root=replacement;
    }
  };

  class tree_view_rep: public winui_widget_rep {
    tree data;
    std::shared_ptr<tree_source> source;
    std::shared_ptr<winui_tree_item> root;
    std::map<void*,tree> observed;
    observer watch;

    void observe (tree t) {
      if (!observed.emplace(t.operator->(),t).second) return;
      attach_observer(t,watch);
      if (is_compound(t)) for (int i=0; i<N(t); ++i) observe(t[i]);
    }
    void disconnect () {
      for (auto& entry: observed) detach_observer(entry.second,watch);
      observed.clear();
    }
  public:
    tree_view_rep(command cb,tree t,tree declarations):
      winui_widget_rep(winui_kind::tree_view),data(t),source(std::make_shared<tree_source>(cb,declarations)) {
      watch=tm_new<tree_watch>(data,[this] { root.reset(); changed(); });
      stretch_x=stretch_y=true; pref_w=250*PIXEL; pref_h=150*PIXEL;
      describe_native=[this] (winui_accessory& m) {
        // A widget's input can be either a document subtree or a detached
        // Scheme tree. Observe descendants of both and refresh outside edits.
        if (!root) {
          disconnect();
          observe(data);
          root=std::make_shared<winui_tree_item>(source->row(data));
        }
        m.type=winui_accessory::kind::tree;
        m.name=L"Tree"; m.tree_root=root;
      };
    }
    ~tree_view_rep() { disconnect(); }
  };
}

widget
tree_view_widget (command cb, tree data, tree declarations) {
  return tm_new<tree_view_rep> (cb,data,declarations);
}
