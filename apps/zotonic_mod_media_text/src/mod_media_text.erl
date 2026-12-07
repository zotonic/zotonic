%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell
%% @doc Extract uploaded document, text and JSON content for search indexing.
%% @end

%% Copyright 2026 Marc Worrell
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

-module(mod_media_text).
-mod_title("Document text").
-mod_description("Extract document, text and JSON content for search indexing.").
-mod_depends([base]).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "operator", "module", "media_management", "file_uploads", "pivot_index"
    ]
}).
-moduledoc("
Extracts text from uploaded documents, text files and JSON so their contents can be
found through Zotonic's full-text search. Extraction runs in the background;
uploads do not wait for the document parser.

## Supported documents

Supported formats are PDF, Word (DOC/DOCX), Excel (XLS/XLSX), PowerPoint
(PPT/PPTX), and OpenDocument text, spreadsheets and presentations (ODT/ODS/ODP).
Text files (`text/*`), JSON (`application/json` and `application/*+json`) and
newline-delimited JSON (`application/x-ndjson`) are also supported.
Selection uses the medium's canonical MIME type. OCR is disabled: photographs and
image-only scanned pages do not become searchable. Password-protected or
malformed files can fail extraction.

## Getting started

1. For PDF and Office files, install the Xberg CLI on the Zotonic host or every
   eligible media runner. The executable must be on the service process's PATH.
   Text and JSON need no external tool.
2. Enable **Document text** (`mod_media_text`) on the content site. Its application
   is `zotonic_mod_media_text`; it depends on `mod_base`.
3. Upload a supported document. Once extraction and pivoting finish, its text
   participates in full-text search.

See the [installation and operations guide](../guides/media-text.md) for macOS,
Linux and BSD deployment, media runners, sandbox requirements and troubleshooting.
The module does not declare per-site configuration settings. Executable paths
and sandbox overrides are administrator-controlled system configuration.

## Admin status

The admin Status page lists local and remote Xberg availability and versions.
When this module is enabled, the dashboard checks availability asynchronously
on page load, like the virus-scanner check. Local execution checks the local
executable; remote execution checks for at least one reachable runner advertising
compatible Xberg text support. A warning identifies missing remote support even
when local fallback is enabled, and reports whether local Xberg is available as
fallback. Invalid runner configuration also produces a warning. Text and JSON
extraction remain independent of Xberg.

This is an executable/capability check, not a document extraction or sandbox
self-test. Consult the media processing status for sandbox availability.

## Existing documents

Existing uploads are not processed automatically when the module is enabled.
Open **System → Maintenance → Media → Document text** and click
**Extract document text** to queue a pass over existing supported media. This
also refreshes previously extracted text, for example after upgrading Xberg.
The action requires `use` permission on `mod_admin_config` and a session that is
not read-only. Follow queued work on the **Status** page.

To queue one resource from Erlang, use `m_media_text:reindex(ResourceId, Context)`;
this checks resource edit permission. See `m_media_text` for the calling contract.

## Stored text and search priority

Runs of ASCII or Unicode whitespace become a single space before the 30 KiB
limit is applied. This normalization applies to every extraction format.

The medium's `media_text` property holds at most 30 KiB (30,720 bytes) of plain
UTF-8 text, ending on a complete Unicode character. Upload-supplied values of
this derived property are discarded. Treat extracted text as untrusted content
and escape it when displaying it in HTML.

`pivot/_block_text.tpl` escapes the extracted text and appends it after existing
page-block text in weighted search block C. Page blocks therefore retain priority
within the pivoter's shared 30,000-character limit; not all stored document text
necessarily reaches the index. Successful extraction schedules repivoting.

## Direct text and JSON extraction

Text and JSON are read directly in Erlang, without Xberg or a media runner.
The reader consumes at most the first 128 KiB of the local file and stores at
most 30 KiB of converted UTF-8. UTF-8 is assumed unless a UTF-8, UTF-16 or UTF-32
BOM identifies the encoding. Invalid code units become spaces;
an incomplete final code unit is discarded. Other legacy encodings are not
auto-detected; MIME charset parameters and HTML/XML encoding declarations are
not used for decoding.

HTML and XML (`text/html`, `text/xml`) use Zotonic's markup parser to retain text
and remove tags, comments, scripts and styles. External entities and document
resources are not fetched. Other text subtypes, including Markdown, CSV and
RTF, remain raw text. JSON retains its source keys, values and punctuation;
it is not parsed or validated, and escaped JSON strings are not decoded.
Markup-heavy files can produce little or no text within the input budget.
Remote storage may still need to materialize the complete file before the
bounded local read.

## Background processing and limits

Media inserts and file replacements queue persistent extraction tasks. Files are
retrieved through Zotonic's storage abstraction, including remote filestore.
Before saving, the task checks the medium's file identity under a database lock,
so a replaced or deleted document cannot receive an earlier job's result.

Failures are logged and retried twice, after five and ten minutes. Exhausted
retries leave the upload usable; an operator can queue another extraction later.
The maintenance pass scans in batches of 100 and fixes an upper resource ID at
its start so new uploads cannot extend the pass indefinitely.

PDF and Office extraction uses the `xberg` media sandbox profile, with a default 60-second wall
time limit. It retains up to 128 KiB of stdout before whitespace normalization
and the 30 KiB stored-text limit. These limits do not bound the number of pages
parsed: Xberg may still read the entire document. A command that fails after
producing text is not accepted as a successful extraction. OCR, image extraction,
layout models, configuration discovery and persistent extraction caching are
disabled. Consult the installation guide for platform-specific sandbox limits.
").
-include_lib("zotonic_core/include/zotonic.hrl").
-export([observe_media_upload_props/3, observe_media_update_done/2, event/2]).

event(#postback{message = {extract_all, _Args}}, Context) ->
    case m_media_text:reindex_all(Context) of
        ok ->
            z_render:growl(?__("Document text extraction has been queued. Follow progress on the Status page.", Context), Context);
        {error, eacces} ->
            z_render:growl_error(?__("You do not have permission to perform this action.", Context), Context);
        {error, Reason} ->
            ?LOG_ERROR(#{text => <<"Could not queue document text extraction">>,
                in => zotonic_mod_media_text, result => error, reason => Reason}),
            z_render:growl_error(?__("Could not queue document text extraction. Check the logs.", Context), Context)
    end.

%% Never trust derived text supplied by an upload/import or copied from an old file.
observe_media_upload_props(#media_upload_props{}, Medium, _Context) ->
    maps:remove(<<"media_text">>, Medium).

observe_media_update_done(#media_update_done{action = delete, id = Id}, Context) ->
    z_pivot_rsc:insert_queue(Id, Context);
observe_media_update_done(#media_update_done{id = Id, pre_props = Before, post_props = After}, Context) ->
    case m_media_text:identity(Before) =:= m_media_text:identity(After) of
        true -> ok;
        false ->
            z_pivot_rsc:insert_queue(Id, Context),
            m_media_text:enqueue(Id, After, Context)
    end.
