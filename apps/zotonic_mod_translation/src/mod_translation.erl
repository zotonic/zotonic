%% -*- coding: utf-8 -*-

%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2010-2026 Arthur Clemens, Marc Worrell
%% @doc Translation support. Handle the language list and manage translations.
%% @end

%% Copyright 2010-2026 Arthur Clemens, Marc Worrell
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


%% About variable types:
%% Language data (read from z_language) are binary strings.
%% When used in code (such as the language config), language codes are atoms;
%% the selected language in the global Context is an atom, as well as the
%% fallback language.


-module(mod_translation).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "content_editor", "module", "localization_and_translation",
        "translated_text", "language_code", "render"
    ]
}).
-moduledoc("
This module provides support for dealing with multiple languages.

How content and static strings are translated is explained in full in [Translation](/id/doc_developerguide_translation#guide-translation).


Language as part of the URL
---------------------------

By default, [mod_translation](#mod-translation) prefixes each URL (using [URL
rewriting](/id/doc_developerguide_dispatch_rules#guide-dispatch-rewriting)) in your website with the code of the current
language. The idea behind this is that each language version of a [resource](/id/doc_glossary#term-resource) gets its
own URL, and is as such indexable for Google.

This behaviour is enabled by default, but can be switched off in the admin, by going to Structure, Translation. There is
a checkbox labelled “Show the language in the URL”.

Alternatively you can set the config key `mod_translation.rewrite_url` to `false`.


Default language fallback
-------------------------

By default, the site default language is added as the first fallback after the selected languages. This makes
untranslated content use the site default language before other fallback languages are tried. Set
`i18n.default_language_is_fallback` to `false` to keep the fallback language order based only on the selected request
language and the previous context language fallbacks.

This can be changed in the admin by going to Structure, Translation. There is a checkbox labelled “Use the default
language for untranslated texts”.



Language recognition
---------------------

When a resource is saved without a language, Zotonic can infer one from its text.
It extracts plain text from `title`, `chapeau`, `subtitle`, `summary`, and `body`,
then compares its n-gram statistics with trained language profiles. Short input
(at most 10 bytes after stripping HTML and trimming) or an unsuccessful detection
falls back to the current context language. Detection is a heuristic; review the
selected language when importing short or multilingual content.

`translation_detect:detect(Text, Context)` restricts matches to the site's editable
languages; `translation_detect:detect(Text)` considers all installed profiles.
Both return `{ok, LanguageCode}` or `{error, nomatch}`. Recognition identifies the
language of existing text; it does not call an automatic translation service.

The bundled profiles in `priv/data/profiles` cover:

| Code | Language |
| ---- | -------- |
| `af` | Afrikaans|
| `ar` | Arabic   |
| `be` | Belarusian |
| `bg` | Bulgarian|
| `bs` | Bosnian  |
| `cs` | Czech    |
| `da` | Danish   |
| `de` | German   |
| `el` | Greek    |
| `en` | English  |
| `es` | Spanish  |
| `et` | Estonian |
| `fa` | Persian  |
| `fi` | Finnish  |
| `fr` | French   |
| `fy` | Frisian  |
| `ga` | Irish    |
| `he` | Hebrew   |
| `hi` | Hindi    |
| `hr` | Croatian |
| `hu` | Hungarian|
| `id` | Indonesian |
| `is` | Icelandic|
| `it` | Italian  |
| `ja` | Japanese |
| `ko` | Korean   |
| `lt` | Lithuanian |
| `ms` | Malay    |
| `nl` | Dutch    |
| `no` | Norwegian|
| `pl` | Polish   |
| `pt` | Portuguese |
| `ro` | Romanian |
| `ru` | Russian  |
| `si` | Sinhalese |
| `sk` | Slovak   |
| `sl` | Slovenian|
| `sv` | Swedish  |
| `sr` | Serbian  |
| `sq` | Albanian |
| `ta` | Tamil    |
| `th` | Thai     |
| `tl` | Tagalog  |
| `tr` | Turkish  |
| `uk` | Ukrainian |
| `vi` | Vietnamese |
| `xh` | Xhosa    |
| `zh-hant` | Traditional Chinese (Cantonese training text) |
| `zh` | Chinese |

Training texts come from Wikipedia, typically articles about a country or language.
Country articles also include names characteristic of the language.

### Adding a recognition profile

1. Add a UTF-8 training file named `<language-code>.txt` to `priv/data/texts`.
   The code must be recognized by `z_language`.
2. In the Erlang shell, run `translation_detect:generate_profile_data().` This
   generates profiles from the training files and loads the profile data.
3. Check the training text and generated `priv/data/profiles/<language-code>.dat`
   into version control. Review other generated files before committing them.
4. To load newly installed profiles without regenerating them, run
   `translation_detect:load_profile_data().` Use `translation_detect:profiles()`
   to list the installed profile codes.


Programmatically switching languages
------------------------------------

In a template, you can use [mod_translation](#mod-translation)’s postback hook to switch between languages:


```erlang
{% button text=\"Dutch\" postback={set_language code=\"nl\"} delegate=`mod_translation` %}
```

Creates a button which switches to Dutch. And another one for english:


```erlang
{% button text=\"English\" postback={set_language code=\"en\"} delegate=`mod_translation` %}
```



Supporting right-to-left languages
----------------------------------

For basic use you don’t need to do anything. Zotonic base site adds a `lang` attribute to the html tag, and when a
right-to-left language is selected (for instance Arabic), the browser will interpret `lang=\"ar\"` and automatically
adapt the content to right-to-left.



### Custom right-to-left content

If you write your own templates, you can add the `lang` tag in the html or body tag, for instance:


```erlang
<body {% include \"_language_attrs.tpl\" id=id %} >
```

This will generate the following, when Zotonic selected Arabic for the page with id id:


```erlang
<body xml:lang=\"ar\" lang=\"ar\" dir=\"rtl\" class=\"rtl\">
```

When you want to add an extra class added to the rtl or ltr class you can use:


```erlang
<body {% include \"_language_attrs.tpl\" id=id class=\"my-body-class\" %} >
```

To create individual right-to-left elements, you can use the same principle:


```erlang
<div {% include \"_language_attrs.tpl\" %}></div>
```

And when you want to force a specific language:


```erlang
<div {% include \"_language_attrs.tpl\" language=`en` %} >This is English content</div>
```


Translating a single resource
-----------------------------

Use the translation dialog in the admin or frontend editor to manage a page's languages. Select an existing source
language, a destination language, and one of these methods:

- **Automatic translation** sends the source texts to the configured translation service. This option is available
  when a module provides a translation service.
- **Copy texts** fills the destination fields with the source texts for manual translation.
- **Leave texts empty** enables the destination language so its texts can be entered manually.

Copying and automatic translation fill blank destination fields. Select **Overwrite existing texts with new
translations** to replace filled fields as well. These actions update the edit form: review the texts and save the
page to persist them. If automatic translation is incomplete, the editor uses the source text for missing
translations and asks the user to review the result.

The dialog also lists the page's current translations. Deleting a translation requires confirmation and disables
that language on the edit form; its translated texts are removed from the database when the page is saved.

### Translating a saved resource from Erlang

Use `m_translation:add_translation/5` to translate and save a resource directly. For example, to translate resource
`Id` from English to Dutch while preserving existing Dutch texts:

```erlang
ok = m_translation:add_translation(Id, en, nl, false, Context).
```

The resource must be editable in `Context`, both languages must be editable languages for the site, and the source
language must be present on the resource. The call returns `ok` or `{error, Reason}` and waits for the translation
service and resource update to finish. Successful translations add the destination language and mark it for review
in `translation_status`. Pass `true` as the fourth argument to overwrite existing destination texts.

The resource translator processes translation records and known binary text properties, including nested blocks,
using the property rules described below for tree translation. Binary text is assumed to be in the selected source
language. `translation_translate_rsc:copy_translation/5` copies source texts and saves the resource without calling
a translation service. `m_translation:remove_translation/3` removes a language from the saved resource.

For an in-memory property map, `m_translation:add_translation_map/5` returns `{ok, TranslatedMap}` or an error without
saving a resource. `m_translation:remove_translation_map/2` similarly removes languages from a map.



Editing texts in the admin
--------------------------

The resource translation overview opens a single-field dialog when an editable
text is clicked. Body properties and properties ending in `_html` use `z_editor`;
short plain texts use an input and other plain texts use a textarea. Sites can
override the blocks in `_translation_edit_field.tpl`. The rich-text dialog inherits
the page's editor profile (advanced in the admin) and works with any enabled editor module.

Saving changes only the selected property and language, preserving other languages
and block structure. Named block fields are supported; structured survey answer
lists, unnamed blocks and unsafe properties remain read-only. Missing translations
open empty, without falling back to a different language.
The page slug is editable only when the resource has Customize page slug enabled
(`custom_slug`). This condition is checked when opening and saving the dialog.

The translation overview, admin and frontend-admin edit forms warn when a newer
resource version is observed. A successful translation dialog save acknowledges
its new version in the overview only if the overview was current when the dialog
opened. Saves never clear warnings about intervening external updates.
Resource update notifications include `version`, including updates through
`m_rsc:touch/2`. Media notifications also trigger a version check. Reconnects,
window focus and periodic checks recover missed notifications. Notifications never
advance the version of an unsaved form, and stale saves are rejected under a database
row lock. Reloading asks for confirmation when the form has unsaved edits.

Media replacements initiated in the edit page send a private version acknowledgement
to that browser. The form advances only from the exact pre-update version and keeps
its unsaved edits; other tabs and already-stale forms still show the warning.

Video conversion marks resource updates with the update option
`{update_reason, media_processing}`. Resource update notifications include
`previous_version` and `reason`. The `media_processing` reason is emitted only when
the resource properties are unchanged except for version, modification date and
modifier. Otherwise the reason is `update`, including when upload observers change
text or category. Editors and translation overviews acknowledge only the next
consecutive processing version, preserving unsaved edits and existing conflicts.
Missed notifications conservatively require reloading; polling alone cannot prove
that a skipped version contained no text changes. Failed conversion and preview-only
medium updates do not themselves increment the resource version.

The single-field edit dialog offers **Translate from** when a translation service
and another nonempty source language are available. It translates the saved source
property (including named-block fields) using the configured services, with HTML
mode for rich text and text mode otherwise. The result replaces only the dialog's
draft, after confirmation; Save still performs the normal version-checked update.
Source languages use exact translations, not fallback. Failed requests and results
arriving after further edits or closing the dialog do not overwrite the draft.
Resource permissions, field eligibility and source/target languages are rechecked
on the server. Automatic translation may send the source text to a remote service.

Custom admin form templates must include `_admin_edit_version.tpl` inside the form
(pass `version_form` for a form id other than `rscform`). The `z_edit_version`
hidden input is required for version-checked saves.


Bulk translation management
----------------------------

The admin **Bulk update** dialog offers **Manage translations** for the selected pages. It opens the language-count
and translation dialog with automatic translation, copying, empty languages, and confirmed language removal.
Only the selected pages are processed, without following menu or collection descendants. Duplicate selections count
once, and removing a language preserves pages where it is the last language.

Opening the dialog requires edit access to every selected page. The server stores the selection for one day and
restricts access to the user who created it. A sidejob processes the selection, rechecking edit access before each
page, while the browser polls progress and displays a blocking modal. Starting a job only waits for startup, not
completion. Reopening the same selection under the same user reconnects to its running job. Reload after completion
to refresh the overview. These changes are saved immediately, independently of the bulk property update form.


Translating a tree
------------------

The **Translate all pages** button manages translations for an entire menu or collection. It is available in the
frontend editor and at the bottom of the admin **+ Translate** dialog for menus and pages with outgoing `haspart`
connections. Sites can use the same
feature for menu-based content such as timelines; the frontend editor's `translate-all` button acts on its `tree_id`.

A tree includes its root resource, nested menu entries, and resources connected through `haspart`. Each resource is
counted and processed once, even when it occurs more than once or the tree contains a cycle. The dialog shows the
union of the pages' languages, with the number of pages in each language. Resources without a language list count
as using the site's default language.

### Translation and language removal

The dialog offers the same translation options as the single-page editor:

- **Automatic translation** uses the configured translation service and marks translated content for review.
- **Copy texts** copies text from the selected source language to the destination language.
- **Leave texts empty** enables the destination language without copying or translating text.

Copying and automatic translation fill empty destination fields. Existing text is preserved unless the overwrite
option is selected. Pages without the selected source language in their language list are skipped for these two
methods. Empty source text is allowed when the source language is listed. Before starting,
the dialog refreshes the page count and asks the user to confirm applying the selected options to that many pages.
Changes are saved immediately; save or discard any pending editor changes before starting a tree operation.

Plain binary text is also translated, assuming it is in the resource's selected source language. The shared
resource translator recognizes `title`, `short_title`, `chapeau`, `summary`, `body`, `body_extra`, `date_remarks`,
`prompt`, `explanation`, `matching`, `narrative`, `feedback`, `seo_title`, `seo_desc`, `seo_keywords`, and properties
ending in `_html`. This also applies inside nested blocks. These fields become translation records retaining the
source text alongside the destination text. Other binary properties remain unchanged; existing translation records
continue to use their explicit language entries.

Deleting a language requires a separate warning and confirmation. It removes that language from every editable
page in the tree, except pages where it is the last language. Those pages are kept unchanged.

### Permissions, progress, and completion

Opening the dialog or starting a job requires edit access to the root. Traversal requires visibility of every page.
The worker checks edit permission again immediately before processing each resource and skips resources that are
no longer editable. Normal resource-update permission checks also apply when saving changes.

Translation and removal run in a sidejob that is unique per tree and site on the current Erlang node. Startup returns
a running status as soon as the worker registers, before traversing the tree or calling a translation service. The
request does not wait for completion, and the tree job has no overall translation deadline. A second job for the
same tree returns `busy` while the first is running.

The editor shows progress in a modal that cannot be dismissed, including when an editor is opened or reloaded during
a running job. This is a UI-only lock: it does not add ACL restrictions or block unrelated server-side updates.
Progress includes the total number of pages, pages processed, pages skipped, and pages that failed. The final
dialog lists skipped pages with links to open their edit pages in a new tab. If an automatic
translation service returns incomplete translations for a page, that page's texts are left unchanged and it is counted
as failed. Changes already saved on other pages are retained. After completion or failure, the dialog offers a reload
so the editor shows the saved content.

### Model and template integration

The `m_translation_tree` model exposes these paths through templates and the model API:

| Method | Path | Result |
| --- | --- | --- |
| `get` | `/<id>` | Page total and language counts for the tree. |
| `get` | `/status/<id>` | Current or most recently cached job progress for the root. |
| `post` | `/<id>` | Start a job and return its initial running status. |

A translation payload contains `method` (`translate`, `copy`, or `empty`), `src`, `dst`, optional `overwrite`, and
`confirmed: true`. A removal payload contains `method: remove`, `language`, and `confirmed: true`.

The worker publishes progress on `model/rsc/event/<root>/translation_tree`. Browser clients subscribe through
`bridge/origin/model/rsc/event/<root>/translation_tree` and can poll the status path to recover after reconnecting.
Running status is owned by the worker; completed results are cached for one hour. The initial total is zero until
tree traversal finishes.

Custom editors can include `_translation_tree_button.tpl` and `_translation_tree_init.tpl`, passing the root as
`tree_id`. The initialization template also wires an existing button with id `translate-all`. The standard admin
and frontend editors already include this initialization.



Accepted Events
---------------

This module handles the following notifier callbacks:

- `observe_admin_menu`: Add translation and language administration entries to the admin menu.
- `observe_dispatch_rewrite`: Removes the language from the path parts and sets it as the page language.
- `observe_language_detect`: Recognize the language of supplied text using n-gram profiles, optionally restricted to editable languages.
- `observe_request_context`: Check if the user has a preferred language (in the user's config) using `z_context:get_cookie`.
- `observe_scomp_script_render`: Add translation runtime variables to rendered client-side script blocks.
- `observe_set_user_language`: Persist a user language change to the authenticated user profile when allowed.
- `observe_url_rewrite`: Rewrite URLs to include/remove language prefixes according to translation settings.
- `observe_user_context`: Set user context language/timezone defaults based on the user profile resource.

Delegate callbacks:

- `event/2` with `postback` messages: `language_default`, `language_delete`, `language_status`, `set_language`, `toggle_url_rewrite`, `translation_generate`, `translation_reload`.
- `event/2` with `submit` messages: `language_add`, `language_list`.

").
-author("Marc Worrell <marc@worrell.nl>").

-mod_title("Translation").
-mod_description("Handle user’s language and generate .pot files with translatable texts.").
-mod_prio(501).
-mod_provides([translation]).
-mod_config([
        #{
            module => i18n,
            key => language,
            type => string,
            default => "en",
            description => "The default language to use for this site. Defaults to 'en'. Note that "
                           "this is set by reordering the languages in /admin/translation"
        },
        #{
            module => i18n,
            key => language_stemmer,
            type => string,
            default => "en",
            description => "The default language stemmer to use for this site. Defaults to 'en'. "
                           "This is used for search indexing and stemming."
        },
        #{
            module => i18n,
            key => default_language_is_fallback,
            type => boolean,
            default => true,
            description => "Add the default language as a fallback language for requests in another language. "
                           "This makes untranslated texts fall back to the site default language instead of "
                           "the previous request language fallback order."
        },
        #{
            key => rewrite_url,
            type => boolean,
            default => true,
            description => "Rewrite URLs to include the language code, e.g. /en/ instead of /"
        },
        #{
            key => force_default,
            type => boolean,
            default => false,
            description => "Force the default language if no language is set in the request. "
                           "If not set then language negotation using the request's Accept-Language header is used."
        }
    ]).

-export([
    observe_request_context/3,
    observe_user_context/3,
    observe_set_user_language/3,
    observe_url_rewrite/3,
    observe_dispatch_rewrite/3,
    observe_scomp_script_render/2,
    observe_admin_dashboard_attention/3,
    observe_admin_menu/3,
    observe_language_detect/2,

    set_language/2,
    set_user_language/2,
    set_default_language/2,
    language_add/3,
    language_delete/2,
    language_status/3,
    set_language_url_rewrite/2,
    url_strip_language/1,
    valid_config_language/2,
    get_q_language/1,

    match_accept_header/2,

    init/1,
    event/2,
    generate/1,
    generate_country_pot/0,
    generate_core/0
]).


-include_lib("zotonic_core/include/zotonic.hrl").
-include_lib("zotonic_mod_admin/include/admin_menu.hrl").


-define(LANGUAGE_COOKIE, <<"z.lang">>).
-define(LANGUAGE_COOKIE_MAX_AGE, 3600*24*365).

%% @doc Make sure that we have the i18n.language_list setting when the site starts up.
init(Context) ->
    z_language:initialize_config(Context).

%% @doc Set the language of the context. Sets to the given language if the language exists
%%      in the config language and is enabled; otherwise tries the language's fallback language;
%%      if this fails too, sets language to the site's default language.
-spec set_language(atom() | binary() | list( atom() ), z:context()) -> z:context().
set_language('x-default', Context) ->
    z_context:set_language('x-default', Context);
set_language(Code0, Context) when is_atom(Code0) ->
    case z_context:language(Context) of
        Code0 ->
            Context;
        _ ->
            case valid_config_language(Code0, Context) of
                undefined ->
                    Context;
                Code ->
                    Fallback = [ Code | z_language:fallback_language(Code) ],
                    z_context:set_language(Fallback, Context)
            end
    end;
set_language(Code, Context) when is_binary(Code) ->
    case z_language:is_valid(Code) of
        true ->
            set_language(z_convert:to_atom(Code), Context);
        false ->
            Context
    end;
set_language([Code|_] = Langs, Context) when is_atom(Code) ->
    ContextLangs = z_context:languages(Context),
    if
        Langs =:= ContextLangs ->
            Context;
        true ->
            Enabled = case z_auth:is_auth(Context) andalso z_acl:is_allowed(use, mod_admin, Context) of
                true -> z_language:editable_languages(Context);
                false -> z_language:enabled_languages(Context)
            end,
            Langs1 = lists:filter(
                fun(Lang) ->
                    lists:member(Lang, Enabled)
                end,
                Langs),
            z_context:set_language(Langs1, Context)
    end.

%% @doc Check if the user has a preferred language (in the user's config). If not
%%      then check the accept-language header (if any) against the available languages.
observe_request_context(#request_context{ phase = init }, Context, _Context) ->
    CookieLangs = unpack_lang_cookie(z_context:get_cookie(?LANGUAGE_COOKIE, Context)),
    maybe_set_cookie(
        CookieLangs,
        case get_q_language(Context) of
            undefined when CookieLangs =:= [] ->
                maybe_user(Context);
            undefined ->
                set_language(CookieLangs, Context);
            QsLang ->
                % Take cookie languages, move request language to front
                Context1 = z_context:set_language(CookieLangs, Context),
                set_language(QsLang, Context1)
        end);
observe_request_context(#request_context{ phase = auth_status, document = #{
    <<"language">> := #{ <<"document">> := Language }
} }, Context, _Context) when is_binary(Language), Language =/= <<>> ->
    %% Each document has its own MQTT session. Keep lazy renders and postbacks
    %% in that document's language, independently of the shared language cookie.
    set_language(Language, Context);
observe_request_context(#request_context{}, Context, _Context) ->
    Context.

maybe_set_cookie(CookieLangs, Context) ->
    ContextLangs = z_context:languages(Context),
    Persist = is_language_persistent(Context) andalso is_document_request(Context),
    if
        CookieLangs =:= ContextLangs; not Persist ->
            Context;
        true ->
            Langs1 = [ z_convert:to_binary(Lang) || Lang <- ContextLangs ],
            Langs2 = iolist_to_binary(lists:join($:, Langs1)),
            z_context:set_cookie(
                ?LANGUAGE_COOKIE,
                Langs2,
                [
                    {max_age, ?LANGUAGE_COOKIE_MAX_AGE},
                    {path, <<"/">>},
                    {secure, true},
                    {same_site, lax}
                ],
                Context)
    end.

%% Only top-level navigation automatically changes the browser's language.
%% Retain legacy behavior for clients that do not send Fetch Metadata headers.
is_document_request(Context) ->
    case {fetch_destination(Context), request_header(<<"upgrade">>, Context)} of
        {_, <<"websocket">>} -> false;
        {undefined, _} -> true;
        {<<"document">>, _} -> true;
        _ -> false
    end.

%% An embedded language switch changes the document, not the user's preference.
is_language_persistent(Context) ->
    PostbackData = z_context:get_q(<<"z_postback_data">>, Context),
    case {z_context:get_q(<<"z_language_persist">>, Context), PostbackData,
        fetch_destination(Context)}
    of
        {<<"false">>, _, _} -> false;
        {_, #{ <<"z_language_persist">> := false }, _} -> false;
        {_, _, <<"iframe">>} -> false;
        {_, _, <<"frame">>} -> false;
        _ -> true
    end.

fetch_destination(Context) -> request_header(<<"sec-fetch-dest">>, Context).

request_header(_Header, #context{cowreq = undefined}) -> undefined;
request_header(Header, Context) -> z_context:get_req_header(Header, Context).

maybe_user(Context) ->
    case z_acl:user(Context) of
        undefined ->
            maybe_configuration(Context);
        UserId ->
            case m_rsc:p_no_acl(UserId, pref_language, Context) of
                undefined -> maybe_configuration(Context);
                Lang -> set_language(Lang, Context)
            end
    end.

maybe_configuration(Context) ->
    case m_config:get_boolean(?MODULE, force_default, Context) of
        true ->
            case m_config:get_value(i18n, language, Context) of
                undefined -> maybe_accept_header(Context);
                <<>> -> maybe_accept_header(Context);
                _Lang -> Context  % Already set by context init
            end;
        false ->
            maybe_accept_header(Context)
    end.

maybe_accept_header(Context) ->
    Context1 = z_context:set_resp_header(<<"vary">>, <<"accept-language">>, Context),
    case z_context:get_req_header(<<"accept-language">>, Context1) of
        undefined ->
            Context;
        AcceptHeader ->
            Accepted = match_accept_header(AcceptHeader, Context),
            z_context:set_language(Accepted, Context)
    end.

%% @doc Reorder the acceptable languages according to the accept-language
%% header order.
-spec match_accept_header(AcceptHeader, Context) -> Accepted when
    AcceptHeader :: binary(),
    Context :: z:context(),
    Accepted :: [ binary() ].
match_accept_header(AcceptHeader, Context) ->
    % 1. Parse the accept header
    case cowmachine_accept_language:parse_header(AcceptHeader) of
        {ok, AcceptList} ->
            % 2. Have a lookup of <[alt-]lang> => <lang>
            Map = z_language:acceptable_languages_map(Context),
            % 3. Map parsed header to list of acceptable languages in accept-language order
            Accepted = lists:foldl(
                fun(Lang, Acc) ->
                    case maps:find(Lang, Map) of
                        {ok, Mapped} ->
                            case lists:member(Mapped, Acc) of
                                true ->
                                    Acc;
                                false ->
                                    [ Mapped | Acc ]
                            end;
                        error ->
                            Acc
                    end
                end,
                [],
                AcceptList),
            lists:reverse(Accepted);
        {error, _} ->
            []
    end.

unpack_lang_cookie(undefined) ->
    [];
unpack_lang_cookie(Value) ->
    Split = binary:split(Value, <<":">>, [global, trim_all]),
    lists:filtermap(
        fun(Lang) ->
            case z_language:to_language_atom(Lang) of
                {ok, Code} -> {true, Code};
                {error, _} -> false
            end
        end,
        Split).

-spec get_q_language(Context) -> Language | undefined when
    Context :: z:context(),
    Language :: atom().
get_q_language(Context) ->
    case z_context:get_q_all(<<"z_language">>, Context) of
        [] ->
            undefined;
        L ->
            Lang = lists:last(L),
            case z_language:to_language_atom(Lang) of
                {ok, Code} ->
                    case z_language:is_language_enabled(Code, Context) of
                        true -> Code;
                        false ->
                            case z_language:is_language_editable(Code, Context)
                                andalso z_acl:is_allowed(use, mod_admin, Context)
                            of
                                true -> Code;
                                false -> get_q_language_1(Lang, Context)
                            end
                    end;
                {error, _} ->
                    get_q_language_1(Lang, Context)
            end
    end.

get_q_language_1(<<A, B, $-, _/binary>> = Lang, Context) ->
    get_q_language_1_sub(<<A, B>>, Lang, Context);
get_q_language_1(<<A, B, C, $-, _/binary>> = Lang, Context) ->
    get_q_language_1_sub(<<A, B, C>>, Lang, Context);
get_q_language_1(Lang, Context) ->
    Acceptable = z_language:acceptable_languages_map(Context),
    case maps:get(Lang, Acceptable, undefined) of
        undefined ->
            undefined;
        Code ->
            binary_to_atom(Code, utf8)
    end.

get_q_language_1_sub(BaseLang, Lang, Context) ->
    Acceptable = z_language:acceptable_languages_map(Context),
    case maps:get(Lang, Acceptable, undefined) of
        undefined ->
            case maps:get(BaseLang, Acceptable, undefined) of
                undefined ->
                    undefined;
                Code ->
                    binary_to_atom(Code, utf8)
            end;
        Code ->
            binary_to_atom(Code, utf8)
    end.

observe_user_context(#user_context{ id = UserId }, Context, _Context) ->
    case m_rsc:p_no_acl(UserId, <<"pref_language">>, Context) of
        Code when Code /= undefined ->
            set_language(Code, Context);
        _ ->
            Context
    end.

observe_set_user_language(#set_user_language{ id = UserId }, Context, _Context) when is_integer(UserId) ->
    case m_rsc:p_no_acl(UserId, <<"pref_language">>, Context) of
        Code when Code /= undefined -> set_language(Code, Context);
        _ -> Context
    end;
observe_set_user_language(#set_user_language{}, Context, _Context) ->
    Context.


observe_url_rewrite(#url_rewrite{}, Url, #context{language=[_,'x-default']}) ->
    Url;
observe_url_rewrite(#url_rewrite{}, <<"?", _/binary>> = Url, _Context) ->
    Url;
observe_url_rewrite(#url_rewrite{}, <<"#", _/binary>> = Url, _Context) ->
    Url;
observe_url_rewrite(#url_rewrite{}, <<"/.well-known/", _/binary>> = Url, _Context) ->
    Url;
observe_url_rewrite(#url_rewrite{}, <<"/.zotonic/", _/binary>> = Url, _Context) ->
    Url;
observe_url_rewrite(#url_rewrite{args=Args}, Url, Context) ->
    case z_context:language(Context) of
        undefined ->
            Url;
        'x-default' ->
            Url;
        Language ->
            case lists:keyfind(z_language, 1, Args) of
                false ->
                    RewriteUrl = m_config:get_boolean(?MODULE, rewrite_url, true, Context),
                    case RewriteUrl andalso is_multiple_languages_config(Context) of
                        true ->
                            % Insert the current language in front of the url
                            <<"/", (z_convert:to_binary(Language))/binary, Url/binary>>;
                        false ->
                            Url
                    end;
                _ ->
                    Url
            end
    end.


%% @doc Remove the language from the path parts and sets it as the page language (if that
%%      language is enabled).
%%      Note that this works irrespectively of the rewrite_url setting: when rewrite_url
%%      is false and the URL includes the language, we will still read the language
%%      instead of returning a 404.
%%      For handling 'id' (which can either mean /id/PageId or the language Indonesian):
%%      if id is followed by a number, do not use it as language.
observe_dispatch_rewrite(#dispatch_rewrite{is_dir=IsDir}, {Parts, Args} = Dispatch, Context) ->
    case Parts of
        [<<"id">>, Other] ->
            case z_utils:only_digits(Other) of
                true ->
                    Dispatch;
                false ->
                    case is_editable_language(id, Context) of
                        true -> {[Other], [{z_language, <<"id">>}|Args]};
                        false -> Dispatch
                    end
            end;
        [First|Rest] when IsDir orelse Rest /= [] ->
            case is_editable_language(First, Context) of
                true -> {Rest, [{z_language, First}|Args]};
                false -> Dispatch
            end;
        _ ->
            Dispatch
    end.


observe_scomp_script_render(#scomp_script_render{}, Context) ->
    Language = z_convert:to_binary(z_context:language(Context)),
    Languages = [
        [ $", z_convert:to_binary(Lang), $" ] || Lang <- z_context:languages(Context)
    ],
    Languages1 = lists:join($,, Languages),
    [
        <<"z_language=\"", Language/binary, "\"">>, $;,
        <<"z_languages=[">>, Languages1, <<"];">>
    ].


%% @doc Set the current session (and user) language, reload the user agent's page. Called from
%% language switch. Reloads the page to reflect the new setting.
event(#postback{message={translation_edit, _}} = Event, Context) ->
    translation_edit:event(Event, Context);
event(#submit{message={translation_save, _}} = Event, Context) ->
    translation_edit:event(Event, Context);
event(#postback{message={set_language, Args}}, Context) ->
    LanguageCode = case proplists:get_value(code, Args) of
               undefined -> z_context:get_q(<<"triggervalue">>, Context);
        ArgCode -> ArgCode
    end,
    Context1 = set_user_language(LanguageCode, Context),
    case m_rsc:rid( proplists:get_value(id, Args), Context1 ) of
        undefined -> reload_page(Context1);
        RscId -> z_render:wire({redirect, [ {id, RscId} ]}, Context1)
    end;

%% @doc Save the language list, as edited in the admin.
event(#submit{ message={language_list, _Args} }, Context) ->
    case z_acl:is_allowed(use, ?MODULE, Context) of
        true ->
            LanguageList = lists:filtermap(
                fun
                    ({<<"status-", Code/binary>>, Status}) ->
                        case z_language:to_language_atom(Code) of
                            {ok, CodeAtom} ->
                                StatusAtom = case Status of
                                    <<"editable">> -> editable;
                                    <<"disabled">> -> false;
                                    <<"enabled">> -> true
                                end,
                                {true, {CodeAtom, StatusAtom}};
                            {error, _} ->
                                false
                        end;
                    (_) ->
                        false
                end,
                z_context:get_q_all_noz(Context)),
            z_language:set_language_config(LanguageList, Context),
            reload_table(Context);
        false ->
            z_render:growl_error(?__(<<"Sorry, you don't have permission to change the language list.">>, Context), Context)
    end;

%% @doc Set the default language. Reloads the page to reflect the new setting.
event(#postback{message={language_default, Args}}, Context) ->
    case z_acl:is_allowed(use, ?MODULE, Context) of
        true ->
            {code, LanguageCode} = proplists:lookup(code, Args),
            case language_status(LanguageCode, true, Context) of
                ok ->
                    Context1 = set_default_language(LanguageCode, Context),
                    reload_table(Context1);
                {error, _} ->
                    z_render:growl_error(?__(<<"Sorry, could not change the language.">>, Context), Context)
            end;
        false ->
            z_render:growl_error(?__(<<"Sorry, you don't have permission to set the default language.">>, Context), Context)
    end;

%% @doc Add a language to the config.
event(#submit{message={language_add, _Args}}, Context) ->
    case z_acl:is_allowed(use, ?MODULE, Context) of
        true ->
            language_add(
                    z_string:trim(z_context:get_q(<<"code">>, Context)),
                    z_convert:to_bool(z_context:get_q(<<"is_enabled">>, Context)),
                    Context),
            reload_table(Context);
        false ->
            z_render:growl_error(?__(<<"Sorry, you don't have permission to change the language list.">>, Context), Context)
    end;

%% @doc Removes the language from the config. Reloads the page to reflect the updated list.
event(#postback{message={language_delete, Args}}, Context) ->
    case z_acl:is_allowed(use, ?MODULE, Context) of
        true ->
            {code, LanguageCode} = proplists:lookup(code, Args),
            Context1 = language_delete(LanguageCode, Context),
            Context2 = reload_table(Context1),
            z_render:dialog_close(Context2);
        false ->
            z_render:growl_error(?__(<<"Sorry, you don't have permission to change the language list.">>, Context), Context)
    end;

%% @doc Toggles the enabled/editable/default state of a language.
event(#postback{message={language_status, Args}}, Context) ->
    case z_acl:is_allowed(use, ?MODULE, Context) of
        true ->
            {code, Code} = proplists:lookup(code, Args),
            Result = case z_convert:to_binary(z_context:get_q("triggervalue", Context)) of
                <<"enabled">> ->
                    language_status(Code, true, Context);
                <<"editable">> ->
                    language_status(Code, editable, Context);
                <<"disabled">> ->
                    language_status(Code, false, Context)
            end,
            case Result of
                ok ->
                    reload_table(Context);
                {error, _} ->
                    z_render:growl_error(?__(<<"Sorry, could not change the language.">>, Context), Context)
            end;
        false ->
            z_render:growl_error(?__("Sorry, you don't have permission to change the language list.", Context), Context)
    end;

%% @doc Toggles the state of the 'rewrite URL' setting. Reloads the page to reflect the new setting.
event(#postback{message={toggle_url_rewrite, _Args}}, Context) ->
    Value = z_convert:to_bool(z_context:get_q(<<"triggervalue">>, Context)),
    set_language_url_rewrite(Value, Context),
    reload_page(Context);

%% @doc Start rescanning all templates for translation tags.
event(#postback{message={translation_generate, _Args}}, Context) ->
    case z_acl:is_allowed(use, ?MODULE, Context)
        andalso (      z_acl:is_admin(Context)
                orelse z_acl:is_allowed(use, mod_development, Context))
    of
        true ->
            case gettext_installed() of
                true ->
                    Site = z_context:site(Context),
                    z_proc:spawn_md(
                        fun() ->
                            generate_core(),
                            generate(Site)
                        end),
                    z_render:growl(?__(<<"Started building the .pot files. This may take a while...">>, Context), Context);
                false ->
                    ?LOG_ERROR(#{
                        text => <<
                            "Cannot generate translation files because gettext is not installed. "
                            "See http://docs.zotonic.com/en/latest/developer-guide/translation.html."
                            >>,
                        in => zotonic_mod_translation,
                        result => error,
                        reason => gettext
                    }),
                    z_render:growl_error(?__(
                        <<
                            "Cannot generate translation files because "
                            "<a href=\"http://docs.zotonic.com/en/latest/developer-guide/translation.html\">gettext "
                            "is not installed</a>."
                        >>, Context),
                        Context)
            end;
        false ->
            z_render:growl_error(?__(<<"Sorry, you don't have permission to scan for translations.">>, Context), Context)
    end;

%% @doc Reload all translations from the modules and site. All templates will be recompiled.
event(#postback{message={translation_reload, _Args}}, Context) ->
    case z_acl:is_allowed(use, ?MODULE, Context) of
        true ->
            spawn(fun() -> z_trans_server:load_translations(Context) end),
            z_render:growl(?__(<<"Reloading all .po files in the background.">>, Context), Context);
        false ->
            z_render:growl_error(?__(<<"Sorry, you don't have permission to reload translations.">>, Context), Context)
    end.


%% @doc Strip the language code from the location (if the language code is recognized).
%%      For instance: `<<"/nl-nl/admin/translation">>' becomes `<<"/admin/translation">>'
%%      Any hostname is stripped, and only the path is returned.
-spec url_strip_language(binary()) -> binary().
url_strip_language(<<"/", Path/binary>> = Url) ->
    case binary:split(Path, <<"/">>) of
        [ MaybeLang, Rest ] ->
            case z_language:is_valid(MaybeLang) of
                true -> <<"/", Rest/binary>>;
                false -> Url
            end;
        _ ->
            Url
    end;
url_strip_language(<<"https://", _/binary>> = Path) ->
    url_strip_language(url_path(Path));
url_strip_language(<<"http://", _/binary>> = Path) ->
    url_strip_language(url_path(Path));
url_strip_language(<<"//", _/binary>> = Path) ->
    url_strip_language(url_path(Path));
url_strip_language(Path) when is_binary(Path) ->
    Path.

url_path(Url) ->
    case uri_string:parse(Url) of
        #{ path := Path } -> Path;
        _ -> <<"/">>
    end.


%% @doc Set the language, as selected by the user. Persist this choice.
-spec set_user_language(atom(), z:context()) -> z:context().
set_user_language(Code, Context) ->
    Context1 = set_language(Code, Context),
    UserId = case is_language_persistent(Context) of
        true -> z_acl:user(Context1);
        false -> undefined
    end,
    case UserId of
        undefined ->
            nop;
        _ ->
            NewCode = z_context:language(Context1),
            case m_rsc:p_no_acl(UserId, pref_language, Context1) of
                NewCode ->
                    nop;
                _ ->
                    try m_rsc:update(
                            UserId,
                            [ {pref_language, NewCode} ],
                            [ no_touch ],
                            Context1) catch _:_ -> ok end
            end
    end,
    Context1.

%% @doc Event handler to set the default language. Ignores non-enabled languages.
-spec set_default_language(LanguageCode, Context) -> NewContext when
    LanguageCode :: z_language:language_code(),
    Context :: z:context(),
    NewContext :: z:context().
set_default_language(Code, Context) ->
    case z_acl:is_allowed(use, ?MODULE, Context) of
        true ->
            case language_status(Code, true, Context) of
                ok ->
                    CodeB = z_convert:to_binary(Code),
                    case m_config:get_value(i18n, language, Context) of
                        CodeB -> ok;
                        _ -> m_config:set_value(i18n, language, Code, Context)
                    end,
                    Context;
                {error, _} ->
                    z_render:growl_error(?__(<<"Sorry, that language is unknown or not enabled.">>, Context), Context)
            end;
        false ->
            z_render:growl_error(?__(<<"Sorry, you don't have permission to set the default language.">>, Context), Context)
    end.


%% @doc Returns a valid language from the config language. If the language is not
%%      available or not enabled, tries the language's fallback language (retrieve from
%%      z_language); if this fails too, returns the data for the site's default language.
-spec valid_config_language(atom() | undefined, z:context()) -> z_language:language_code() | undefined.
valid_config_language(Code, Context) ->
    valid_config_language(Code, Context, [Code]).

valid_config_language(undefined, Context, Tries) ->
    Default = z_language:default_language(Context),
    valid_config_language(Default, Context, [ Default, undefined | Tries ]);
valid_config_language(Code, Context, Tries) ->
    EnabledLanguages = z_language:enabled_languages(Context),
    case proplists:get_value(Code, EnabledLanguages, false) of
        false ->
            case z_acl:is_allowed(use, mod_admin, Context) of
                true ->
                    EditableLanguages = z_language:editable_languages(Context),
                    case proplists:get_value(Code, EditableLanguages, false) of
                        false ->
                            valid_config_language_fallback(Code, Context, Tries);
                        true ->
                            Code
                    end;
                false ->
                    valid_config_language_fallback(Code, Context, Tries)
            end;
        true ->
            % Language is listed and enabled
            Code
    end.

valid_config_language_fallback(Code, Context, Tries) ->
    % Language code is not listed in config, let's try a fallback
    Fallback = z_language:fallback_language(Code, Context),
    % Bail out if we got into a loop
    case lists:member(Fallback, Tries) of
        true -> undefined;
        false -> valid_config_language(Fallback, Context, [ Fallback | Tries ])
    end.

%% @doc Set the enabled/editable status of a language. Returns an error if the
%% language is unknown or the default language is being disabled.
-spec language_status(Code, Status, Context) -> ok | {error, nolang|default} when
    Code :: z_language:language_code(),
    Status :: z_language:language_status(),
    Context :: z:context().
language_status(Code, Status, Context) when is_atom(Code), is_atom(Status) ->
    case z_language:default_language(Context) of
        Code when Status =/= true ->
            % Can't disable the default language
            {error, default};
        Code ->
            ok;
        _ ->
            case z_language:is_valid(Code) of
                true ->
                    CL = z_language:language_config(Context),
                    CL1 = proplists:delete(Code, CL),
                    CL2 = case Status of
                        true -> [ {Code, true} | CL1 ];
                        false -> [ {Code, false} | CL1 ];
                        editable -> [ {Code, editable} | CL1 ]
                    end,
                    z_language:set_language_config(CL2, Context);
                false ->
                    {error, nolang}
            end
    end.


%% @doc Add a language to the i18n configuration
-spec language_add(Language, Status, Context) -> ok | {error, not_a_language} when
    Language :: z_language:language(),
    Status :: z_language:language_status(),
    Context :: z:context().
language_add(Language, Status, Context) when is_boolean(Status); Status =:= editable ->
    case z_language:to_language_atom(Language) of
        {ok, NewCode} ->
            ConfigLanguages = z_language:language_config(Context),
            ConfigLanguages1 = lists:map(
                fun
                    ({Code, _}) when Code =:= NewCode -> {Code, Status};
                    (Other) -> Other
                end,
                ConfigLanguages),
            ConfigLanguages2 = case lists:keymember(NewCode, 1, ConfigLanguages1) of
                true ->
                    ConfigLanguages1;
                false ->
                    ConfigLanguages1 ++ [ {NewCode, Status} ]
            end,
            z_language:set_language_config(ConfigLanguages2, Context),
            ok;
        {error, _} ->
            ?LOG_WARNING(#{
                text => <<"mod_translation error. language_add: language does not exist">>,
                in => zotonic_mod_translation,
                result => error,
                reason => not_a_language,
                language => Language
            }),
            {error, not_a_language}
    end.


%% @doc Remove a language from the i18n configuration
-spec language_delete(z_language:language_code(), z:context()) -> z:context().
language_delete(LanguageCode, Context) when is_atom(LanguageCode) ->
    DeletesCurrentLanguage = z_context:language(Context) =:= LanguageCode,
    remove_from_config(LanguageCode, Context),
    case DeletesCurrentLanguage of
        true ->
            Fallback = z_language:fallback_language(LanguageCode, Context),
            set_language(Fallback, Context);
        false ->
            Context
    end.

%% @doc Remove a language from the i18n configuration
-spec remove_from_config(z_language:language_code(), z:context()) -> ok.
remove_from_config(LanguageCode, Context) ->
    ConfigLanguages = z_language:language_config(Context),
    ConfigLanguages1 = proplists:delete(LanguageCode, ConfigLanguages),
    z_language:set_language_config(ConfigLanguages1, Context).


%% @doc Set/reset the state of the 'rewrite URL' setting.
-spec set_language_url_rewrite(boolean(), z:context()) -> z:context().
set_language_url_rewrite(Value, Context) ->
    m_config:set_value(mod_translation, rewrite_url, Value, Context),
    reload_page(Context).

%% @doc Reloads the page via javascript (zotonic-wired.js).
-spec reload_page(z:context()) -> z:context().
reload_page(Context) ->
   RewriteUrl = z_convert:to_bool(m_config:get_value(?MODULE, rewrite_url, true, Context)),
   Language = z_context:language(Context),
   z_render:wire({reload, [{z_language, Language}, {z_rewrite_url, RewriteUrl}]}, Context).

%% @doc Reloads the table with translations.
reload_table(Context) ->
    z_render:update(
        "translation-language-status",
        #render{ template = "_translation_language_status.tpl" },
        Context).

%% @private
is_multiple_languages_config(Context) ->
    length(z_language:enabled_languages(Context)) > 1.


%% @private
-spec is_editable_language(binary() | atom(), z:context()) -> boolean().
is_editable_language(LanguageCode, Context) when is_binary(LanguageCode) ->
    case maybe_language_code(LanguageCode) of
        true ->
            try
                is_editable_language(binary_to_existing_atom(LanguageCode), Context)
            catch
                error:badarg -> false
            end;
        false ->
            false
    end;
is_editable_language(LangAtom, Context) when is_atom(LangAtom) ->
    Enabled = z_language:editable_languages(Context),
    lists:member(LangAtom, Enabled).

maybe_language_code(<<A,B>> = Code) when A >= $a, A =< $z, B >= $a, B =< $z ->
    z_language:is_valid(Code);
maybe_language_code(<<A,B,$-,_/binary>> = Code) when A >= $a, A =< $z, B >= $a, B =< $z ->
    z_language:is_valid(Code);
maybe_language_code(<<A,B,C>> = Code) when A >= $a, A =< $z, B >= $a, B =< $z, C >= $a, C =< $z ->
    z_language:is_valid(Code);
maybe_language_code(<<A,B,C,$-,_/binary>> = Code) when A >= $a, A =< $z, B >= $a, B =< $z, C >= $a, C =< $z ->
    z_language:is_valid(Code);
maybe_language_code(<<$x,$-,_/binary>> = Code) ->
    % x-default, x-klingon, etc.
    z_language:is_valid(Code);
maybe_language_code(_) ->
    false.


% @doc Generate all .po templates for the given site
-spec generate(Site) -> ok | {error, Reason} when
    Site :: atom() | z:context(),
    Reason :: needs_core_zotonic | gettext_notfound | bad_name
            | z_sites_manager:site_status().
generate(Host) when is_atom(Host) ->
    case maps:get(Host, z_sites_manager:get_sites(), undefined) of
        running ->
            generate(z_context:new(Host));
        undefined ->
            {error, bad_name};
        Status ->
            {error, Status}
    end;
generate(Context) ->
    case gettext_installed() of
        true ->
            ActiveModules = lists:foldl(
                fun({App, _}, Acc) ->
                    lists:keydelete(core_app_to_module_name(App), 1, Acc)
                end,
                z_module_manager:active_dir(Context),
                core_apps()),
            ?LOG_NOTICE(#{
                in => zotonic_mod_translation,
                text => <<"Generating site .pot files...">>,
                apps => ActiveModules
            }),
            translation_po:generate(translation_scan:scan(ActiveModules));
        false ->
            {error, gettext_notfound}
    end.

%% @doc Generate consolidated translation file zotonic.pot for all core modules.
%%      Both active and inactive modules are indexed, so the generated
%%      translation files are always complete.
-spec generate_core() -> ok | {error, needs_core_zotonic | gettext_notfound}.
generate_core() ->
    case zotonic_core:is_zotonic_project() of
        true ->
            case gettext_installed() of
                true ->
                    ?LOG_NOTICE(#{
                        in => zotonic_mod_translation,
                        text => <<"Generating Zotonic core .pot files...">>
                    }),
                    translation_po:generate(translation_scan:scan(core_apps())),
                    generate_country_pot(),
                    generate_languages_pot(),
                    consolidate_core();
                false ->
                    {error, gettext_notfound}
            end;
        false ->
            {error, needs_core_zotonic}
    end.

generate_country_pot() ->
    ZotonicPot = filename:join([ code:priv_dir(zotonic_core), "translations", "zotonic-country.pot" ]),
    Countries = [ {Country, <<>>, undefined} || {_Code, Country} <- l10n_iso2country:iso2country() ],
    z_gettext_compile:generate(ZotonicPot, lists:sort(Countries)).

generate_languages_pot() ->
    ZotonicPot = filename:join([ code:priv_dir(zotonic_core), "translations", "zotonic-language.pot" ]),
    Languages = [ {Language, <<>>, undefined} || Language <- z_language_data:language_names_en() ],
    z_gettext_compile:generate(ZotonicPot, Languages).

%% @doc Return a list of all core modules and sites - only for the zotonic git project.
core_apps() ->
    Apps = filelib:wildcard(filename:join([z_path:get_path(), "apps", "zotonic_*"])),
    [ {z_convert:to_atom(filename:basename(Dir)), Dir} || Dir <- Apps ].

core_app_to_module_name(App) when is_atom(App) ->
    case atom_to_list(App) of
        "zotonic_mod_"++Rest -> list_to_atom("mod_"++Rest);
        _ -> App
    end.

%% @doc Consolidate translation files for core modules
consolidate_core() ->
    ZotonicPot = filename:join([ code:priv_dir(zotonic_core), "translations", "zotonic.pot" ]),
    PotFiles = filename:join([
        z_path:get_path(), "apps",
        "zotonic_*", "priv", "translations", "template", "*.pot"
    ]),
    ?LOG_NOTICE(#{
        in => zotonic_mod_translation,
        text => <<"Merging Zotonic core .pot files">>,
        path => ZotonicPot
    }),
    Command = lists:flatten([
        "msgcat -o ",
        z_filelib:os_filename(ZotonicPot),
        lists:map(
            fun(F) ->
                [ " ", z_filelib:os_filename(F) ]
            end,
            filelib:wildcard(PotFiles))
    ]),
    [] = os:cmd(Command),
    ok.

observe_admin_menu(#admin_menu{}, Acc, Context) ->
    [
     #menu_item{id=admin_translation,
                parent=admin_structure,
                label=?__(<<"Translation">>, Context),
                url={admin_translation},
                visiblecheck={acl, use, ?MODULE}}

     |Acc].

observe_language_detect(#language_detect{ text = Text, is_editable_only = true }, Context) ->
    case translation_detect:detect(Text, Context) of
        {ok, Lang} ->
            Lang;
        {error, _} ->
            undefined
    end;
observe_language_detect(#language_detect{ text = Text, is_editable_only = false }, _Context) ->
    case translation_detect:detect(Text) of
        {ok, Lang} ->
            Lang;
        {error, _} ->
            undefined
    end.


%% @doc Are the gettext tools available?
-spec gettext_installed() -> boolean().
gettext_installed() ->
    os:find_executable("msgcat") =/= false andalso os:find_executable("msgmerge") =/= false.


-spec observe_admin_dashboard_attention(#admin_dashboard_attention{}, list(), z:context()) -> list().
observe_admin_dashboard_attention(#admin_dashboard_attention{}, Acc, Context) ->
    Language = z_context:language(Context),
    Languages = z_language:editable_languages(Context),
    case length(Languages) > 1 andalso lists:member(Language, Languages) of
        true ->
            Code = atom_to_binary(Language),
            Name = z_language:localized_name(Language, Context),
            [#{sort => 400,
               title => iolist_to_binary([?__("Texts without translation", Context), <<" (">>, Name, <<")">>]),
               filters => [{<<"qcat">>, <<"text">>}, {<<"qnotlanguage">>, Code}]} | Acc];
        false -> Acc
    end.
