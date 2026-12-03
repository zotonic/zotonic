%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2009 Marc Worrell

%% Copyright 2009 Marc Worrell
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(action_wires_dialog).
-moduledoc(#{
    zotonic_keywords => ["reference", "frontend_developer", "wire_action", "user_interface_and_interaction", "javascript"]
}).
-moduledoc("
Opens a native HTML dialog with a predefined HTML content and title. Requires a browser with HTML `dialog.showModal()` support (Safari/iOS 15.4+, Firefox 98+, Chromium 37+).

The header can be dragged using a mouse, touch, or pen. Set `draggable=false` to disable dragging.

The native dialog keeps the `.modal`, `.modal-dialog`, `.modal-content` and other
Bootstrap classes and emits the `show.bs.modal`, `shown.bs.modal`, `hide.bs.modal`
and `hidden.bs.modal` events. Prevent `hide.bs.modal` to veto a Zotonic close request.
Use `dialog_close` or `z_dialog_close()` so this check runs; the native DOM `close()`
method cannot be vetoed. Include `css/z.modal.css` alongside the site's modal styles.

Site CSS should select `.modal` rather than `div.modal`. Popup widgets must render
inside their dialog: elements appended to the document body are outside the native
top layer and become inert while a modal is open. This also applies to legacy editor
menus and other third-party popup containers.

Example:


```django
{% button action={dialog title=\"Wisdom\" text=\"<p>The world is a pancake.</p>\"} %}
```

This opens a dialog with the title “Wisdom”. The dialog is empty except for the text “The world is a pancake”.

Normally, instead of this action, the action `action#dialog_open` is used. The
action `action#dialog_open` shows a dialog that is rendered on the server.

There can be many levels of dialogs open, they are designated by a *level*, the default dialog opens at level 0. Higher
levels are displayed above lower levels. There is a special level `\"top\"` which ensures that a dialog is always opened
above any other open dialog.

| Argument | Required | Description                                                                      |
| -------- | -------- | -------------------------------------------------------------------------------- |
| title    | required | Dialog header title                                                              |
| text     | required | Dialog body text                                                                 |
| width    | optional | Dialog width in pixels. Use `\"large\"` for a wide dialog and `\"small\"` for a small dialog. |
| addclass | optional | classname will be appended to default dialog class                               |
| backdrop | optional | boolean (0, 1), or the string `\"static\"` for a modal dialog (does not close on backdrop click); default 1 |
| center   | optional | boolean (0, 1) default 1; set to 0 to align the dialog at the top                |
| draggable | optional | boolean (true, false) default: true; drag the dialog by its header |
| keyboard | optional | boolean (true, false) default: true; if true, closes when escape keys is pressed |
| level    | optional | Nesting of the dialog. Non negative integer, higher numbered levels are displayed above lower levels. Special level `\"top\"` to force display on top. |
").
-author("Marc Worrell <marc@worrell.nl").

%% interface functions
-export([
    render_action/4
]).

-include_lib("zotonic_core/include/zotonic.hrl").

render_action(_TriggerId, _TargetId, Args, Context) ->
	Script = [<<"z_dialog_open(">>, z_utils:js_object(Args, Context), $), $; ],
	{Script, Context}.
