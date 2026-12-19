// Glide browser configuration — Emacs keybindings
//
// Config docs:   https://glide-browser.app/config
// API reference: https://glide-browser.app/api

// -----------------------------------------------------------------------------
// Options
// -----------------------------------------------------------------------------

// Allow multi-key chords like C-x ... and C-c ... in insert mode without timing out quickly.
glide.o.mapping_timeout = 1000;
glide.o.which_key_delay = 300;
glide.o.yank_highlight = "#ffdd33";
glide.o.keymaps_use_physical_layout = "for_macos_option_modifier";
glide.o.native_tabs = "hide";

const native_mod = glide.ctx.os === "macosx" ? "D" : "C";

// -----------------------------------------------------------------------------
// Clear default Vim keymaps
// -----------------------------------------------------------------------------

const modes_to_clear: GlideMode[] = ["normal", "insert", "visual", "op-pending"];
for (const mode of modes_to_clear) {
  for (const map of glide.keymaps.list(mode)) {
    glide.keymaps.del(mode, map.lhs);
  }
}

// -----------------------------------------------------------------------------
// Helpers
// -----------------------------------------------------------------------------

async function keyboard_quit() {
  if (glide.findbar.is_open()) {
    await glide.findbar.close();
    return;
  }
  if (glide.commandline.is_active()) {
    await glide.commandline.close();
    return;
  }
  await glide.excmds.execute("blur");
  if (glide.ctx.mode !== "normal") {
    await glide.excmds.execute("mode_change normal");
  }
}

async function isearch_forward() {
  if (glide.findbar.is_open()) {
    await glide.findbar.next_match();
  } else {
    await glide.findbar.open();
  }
}

async function isearch_backward() {
  if (glide.findbar.is_open()) {
    await glide.findbar.previous_match();
  } else {
    await glide.findbar.open();
  }
}

async function other_window(tab_id: number) {
  const split = glide.unstable.split_views.get(tab_id);
  if (split && split.tabs.length > 1) {
    const idx = split.tabs.findIndex((t) => t.id === tab_id);
    const next = split.tabs[(idx + 1) % split.tabs.length];
    if (next?.id !== undefined) {
      await browser.tabs.update(next.id, { active: true });
      return;
    }
  }
  await glide.excmds.execute("tab_next");
}

async function split_window(tab_id: number) {
  const current = await browser.tabs.get(tab_id);
  if (current.pinned) {
    throw new Error("Cannot create a split view with a pinned tab");
  }

  const all_tabs = await glide.tabs.query({ currentWindow: true });
  const current_index = all_tabs.findIndex((t) => t.id === tab_id);
  const candidate =
    all_tabs.slice(current_index + 1).find((t) => !t.pinned && t.id !== undefined) ??
    all_tabs.slice(0, current_index).reverse().find((t) => !t.pinned && t.id !== undefined);

  let other_id = candidate?.id;
  if (other_id === undefined) {
    const created = await browser.tabs.create({ active: false });
    other_id = created.id;
  }
  if (other_id !== undefined) {
    glide.unstable.split_views.create([tab_id, other_id]);
  }
}

async function split_window_choose_tab(tab_id: number) {
  const tabs = await glide.tabs.query({ currentWindow: true });
  const candidates = tabs.filter((t) => !t.pinned && t.id !== undefined && t.id !== tab_id);
  await glide.commandline.show({
    title: "Split with tab",
    options: candidates.map((t) => ({
      label: t.title || t.url || "(untitled)",
      description: t.url,
      execute() {
        if (t.id !== undefined) {
          glide.unstable.split_views.create([tab_id, t.id]);
        }
      },
    })),
  });
}

// -----------------------------------------------------------------------------
// Quit / Ignore / Mode Controls
// -----------------------------------------------------------------------------

glide.keymaps.set(["normal", "insert", "visual", "op-pending"], "<C-g>", keyboard_quit, {
  description: "Quit findbar / commandline / blur input (keyboard-quit)",
});
glide.keymaps.set("hint", "<C-g>", "hints_remove", { description: "Cancel hints" });
glide.keymaps.set("hint", "<Esc>", "hints_remove", { description: "Cancel hints" });

glide.keymaps.set(["normal", "insert", "visual"], "<S-Esc>", "mode_change ignore", {
  description: "Pass all keys through to page (ignore mode)",
});
glide.keymaps.set("ignore", "<S-Esc>", "mode_change normal", {
  description: "Exit ignore mode",
});

// -----------------------------------------------------------------------------
// M-x Command Palette & Minibuffer (command mode)
// -----------------------------------------------------------------------------

glide.keymaps.set(["normal", "insert"], "<A-x>", "commandline_show", {
  description: "Execute command (M-x)",
});

glide.keymaps.set("command", "<C-g>", "commandline_toggle", { description: "Cancel command" });
glide.keymaps.set("command", "<Esc>", "commandline_toggle", { description: "Cancel command" });
glide.keymaps.set("command", "<C-n>", "commandline_focus_next", { description: "Next completion" });
glide.keymaps.set("command", "<C-p>", "commandline_focus_back", { description: "Previous completion" });
glide.keymaps.set("command", "<Tab>", "commandline_focus_next", { description: "Next completion" });
glide.keymaps.set("command", "<S-Tab>", "commandline_focus_back", { description: "Previous completion" });
glide.keymaps.set("command", "<Down>", "commandline_focus_next", { description: "Next completion" });
glide.keymaps.set("command", "<Up>", "commandline_focus_back", { description: "Previous completion" });
glide.keymaps.set("command", "<CR>", "commandline_accept", { description: "Accept completion" });
glide.keymaps.set("command", "<C-m>", "commandline_accept", { description: "Accept completion" });
glide.keymaps.set("command", "<C-j>", "commandline_accept", { description: "Accept completion" });
glide.keymaps.set("command", "<C-k>", "commandline_delete", { description: "Delete focused completion (e.g. close tab)" });
glide.keymaps.set("command", "<C-d>", "commandline_delete", { description: "Delete focused completion (e.g. close tab)" });

// -----------------------------------------------------------------------------
// Scrolling & Navigation (normal mode only; insert mode preserves Cocoa/Emacs editing)
// -----------------------------------------------------------------------------

glide.keymaps.set("normal", "<C-n>", "keys <Down>", { description: "Scroll down" });
glide.keymaps.set("normal", "<C-p>", "keys <Up>", { description: "Scroll up" });
glide.keymaps.set("normal", "<C-f>", "keys <Right>", { description: "Scroll right" });
glide.keymaps.set("normal", "<C-b>", "keys <Left>", { description: "Scroll left" });

glide.keymaps.set("normal", "<C-v>", "scroll_page_down", { description: "Page down" });
glide.keymaps.set("normal", "<A-v>", "scroll_page_up", { description: "Page up" });
glide.keymaps.set("normal", "<C-d>", "scroll_half_page_down", { description: "Half-page down" });
glide.keymaps.set("normal", "<C-u>", "scroll_half_page_up", { description: "Half-page up" });

// Note: Glide's key parser currently cannot represent `<A->>`, so M-. and C-x > provide bottom-of-page.
glide.keymaps.set("normal", "<A-lt>", "scroll_top", { description: "Scroll to top (M-<)" });
glide.keymaps.set("normal", "<A-,>", "scroll_top", { description: "Scroll to top" });
glide.keymaps.set("normal", "<A-.>", "scroll_bottom", { description: "Scroll to bottom" });
glide.keymaps.set("normal", "<C-x><", "scroll_top", { description: "Scroll to top" });
glide.keymaps.set("normal", "<C-x>>", "scroll_bottom", { description: "Scroll to bottom" });

// History (normal mode so M-b / M-f still move by word inside text inputs)
glide.keymaps.set("normal", "<A-b>", "back", { description: "History back" });
glide.keymaps.set("normal", "<A-f>", "forward", { description: "History forward" });
glide.keymaps.set("normal", "<A-[>", "back", { description: "History back" });
glide.keymaps.set("normal", "<A-]>", "forward", { description: "History forward" });

// Quick tab cycling in normal mode
glide.keymaps.set("normal", "<A-p>", "tab_prev", { description: "Previous tab" });
glide.keymaps.set("normal", "<A-n>", "tab_next", { description: "Next tab" });

// Copy selection if any, otherwise copy current page URL (M-w in normal mode)
glide.keymaps.set(
  "normal",
  "<A-w>",
  async ({ tab_id }) => {
    try {
      const selected = await glide.content.execute(
        () => window.getSelection()?.toString() ?? "",
        { tab_id },
      );
      if (selected.length > 0) {
        await navigator.clipboard.writeText(selected);
        return;
      }
    } catch {
      // Privileged pages (e.g. about:*) don't allow content execution; fall through to url_yank.
    }
    await glide.excmds.execute("url_yank");
  },
  { description: "Copy selection, or current URL if nothing selected" },
);

// -----------------------------------------------------------------------------
// Incremental Search (isearch)
// -----------------------------------------------------------------------------

glide.keymaps.set(["normal", "insert"], "<C-s>", isearch_forward, {
  description: "Incremental search forward (isearch-forward)",
});
glide.keymaps.set(["normal", "insert"], "<C-r>", isearch_backward, {
  description: "Incremental search backward (isearch-backward)",
});

// -----------------------------------------------------------------------------
// Buffers / Tabs & Windows (C-x prefix + M-o)
// -----------------------------------------------------------------------------

glide.keymaps.set(["normal", "insert"], "<C-x>b", "commandline_show tab ", {
  description: "Switch tab (switch-to-buffer)",
});
glide.keymaps.set(["normal", "insert"], "<C-x><C-b>", "commandline_show tab ", {
  description: "List/switch tabs (bs-show)",
});
glide.keymaps.set(["normal", "insert"], "<C-x>k", "tab_close", {
  description: "Close current tab (kill-buffer)",
});
glide.keymaps.set(["normal", "insert"], "<C-x>u", "tab_reopen", {
  description: "Reopen last closed tab",
});
glide.keymaps.set(["normal", "insert"], "<C-x>t", "tab_new", {
  description: "Open new tab",
});
glide.keymaps.set(["normal", "insert"], "<C-x>d", "tab_duplicate", {
  description: "Duplicate current tab",
});
glide.keymaps.set(["normal", "insert"], "<C-x>p", "tab_pin_toggle", {
  description: "Toggle pin on current tab",
});
glide.keymaps.set(["normal", "insert"], "<C-x><Left>", "tab_prev", {
  description: "Previous tab (previous-buffer)",
});
glide.keymaps.set(["normal", "insert"], "<C-x><Right>", "tab_next", {
  description: "Next tab (next-buffer)",
});
glide.keymaps.set(["normal", "insert"], "<C-x>[", "tab_prev", {
  description: "Previous tab",
});
glide.keymaps.set(["normal", "insert"], "<C-x>]", "tab_next", {
  description: "Next tab",
});

glide.keymaps.set(
  ["normal", "insert"],
  "<C-x><C-f>",
  async () => {
    await glide.keys.send({ glide_key: `<${native_mod}-l>` }, { skip_mappings: true });
  },
  { description: "Focus URL bar (find-file)" },
);
glide.keymaps.set(["normal", "insert"], "<C-x>f", "hint", {
  description: "Follow link hint (find-file-at-point)",
});
glide.keymaps.set(["normal", "insert"], "<C-x><C-r>", "reload", {
  description: "Reload page",
});
glide.keymaps.set(["normal", "insert"], "<C-x>r", "reload_hard", {
  description: "Hard reload page (bypass cache)",
});
glide.keymaps.set(
  ["normal", "insert"],
  "<C-x>h",
  async () => {
    await glide.keys.send({ glide_key: `<${native_mod}-a>` }, { skip_mappings: true });
  },
  { description: "Select all (mark-whole-buffer)" },
);

// Split views & window switching
glide.keymaps.set(["normal", "insert"], "<A-o>", ({ tab_id }) => other_window(tab_id), {
  description: "Switch split pane or next tab (other-window)",
});
glide.keymaps.set(["normal", "insert"], "<C-x>o", ({ tab_id }) => other_window(tab_id), {
  description: "Switch split pane or next tab (other-window)",
});
glide.keymaps.set(["normal", "insert"], "<C-x>0", "tab_close", {
  description: "Close current pane/tab (delete-window)",
});
glide.keymaps.set(
  ["normal", "insert"],
  "<C-x>1",
  ({ tab_id }) => {
    if (glide.unstable.split_views.has_split_view(tab_id)) {
      glide.unstable.split_views.separate(tab_id);
    }
  },
  { description: "Separate split view (delete-other-windows)" },
);
glide.keymaps.set(["normal", "insert"], "<C-x>2", ({ tab_id }) => split_window(tab_id), {
  description: "Split view with adjacent/new tab",
});
glide.keymaps.set(["normal", "insert"], "<C-x>3", ({ tab_id }) => split_window(tab_id), {
  description: "Split view with adjacent/new tab",
});
glide.keymaps.set(["normal", "insert"], "<C-x>4b", ({ tab_id }) => split_window_choose_tab(tab_id), {
  description: "Choose a tab to open in split view",
});

// -----------------------------------------------------------------------------
// Hints, Links, Navigation & Config (C-c prefix)
// -----------------------------------------------------------------------------

glide.keymaps.set(["normal", "insert"], "<C-c>f", "hint", {
  description: "Follow link hint",
});
glide.keymaps.set(["normal", "insert"], "<C-c>F", "hint --action=newtab-click", {
  description: "Follow link hint in new tab",
});
glide.keymaps.set(["normal", "insert"], "<C-c>u", "hint --location=browser-ui", {
  description: "Hint browser UI elements",
});
glide.keymaps.set(["normal", "insert"], "<C-c>e", "hint -e --auto", {
  description: "Focus editable input via hints",
});
glide.keymaps.set(
  ["normal", "insert"],
  "<C-c>y",
  () =>
    glide.hints.show({
      selector: "[href]",
      async action({ content }) {
        let href = await content.execute((target) => (target as HTMLAnchorElement).href);
        if (href.startsWith("mailto:")) {
          href = href.slice(7);
        } else if (href.startsWith("tel:") || href.startsWith("sms:")) {
          href = href.slice(4);
        }
        await navigator.clipboard.writeText(href);
      },
    }),
  { description: "Yank link URL via hints" },
);

glide.keymaps.set(["normal", "insert"], "<C-c>[", "go_previous", {
  description: "Follow previous page link",
});
glide.keymaps.set(["normal", "insert"], "<C-c>]", "go_next", {
  description: "Follow next page link",
});
glide.keymaps.set(["normal", "insert"], "<C-c>^", "go_up", {
  description: "Go up one URL path segment",
});
glide.keymaps.set(["normal", "insert"], "<C-c>/", "go_to_root", {
  description: "Go to site root",
});
glide.keymaps.set(["normal", "insert"], "<C-c>o", "jumplist_back", {
  description: "Jump back in tab jumplist",
});
glide.keymaps.set(["normal", "insert"], "<C-c>i", "jumplist_forward", {
  description: "Jump forward in tab jumplist",
});
glide.keymaps.set(["normal", "insert"], "<C-c>w", "url_yank", {
  description: "Copy current URL",
});
glide.keymaps.set(["normal", "insert"], "<C-c>r", "config_reload", {
  description: "Reload Glide config",
});
glide.keymaps.set(["normal", "insert"], "<C-c>c", "config_edit", {
  description: "Edit Glide config",
});

// -----------------------------------------------------------------------------
// Help (C-h prefix in normal mode only)
// -----------------------------------------------------------------------------

glide.keymaps.set("normal", "<C-h>k", "whichkey", {
  description: "Show keybindings for current mode",
});
glide.keymaps.set("normal", "<C-h>b", "map", {
  description: "List all key mappings (describe-bindings)",
});
glide.keymaps.set("normal", "<C-h>h", "help", {
  description: "Open Glide documentation",
});
