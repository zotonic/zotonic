%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2016-2026 Marc Worrell <marc@worrell.nl>
%% @doc Extract EXIF and other metadata from the medium record to resource properties
%% @end

%% Copyright 2016-2026 Marc Worrell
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

-module(mod_media_exif).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "content_editor", "module", "image_management", "media_management", "metadata", "parse"
    ]
}).
-moduledoc("
When uploading a file, this module extracts properties from the uploaded media and sets them in the resource.

PDF extraction uses optional ExifTool through the media sandbox or a capable remote
runner. Without ExifTool, PDF uploads continue without metadata extraction. Native
PDF fields are stored in `medium.pdf`, with XMP in `medium.xmp`; descriptive fields
also map to the existing EXIF/import fields. Retained PDF text and XMP are limited
to 64 KiB before mapping. Files and color profiles are not modified.

Properties extracted from the uploaded file are:

*   Title, summary and (for longer descriptions) body text on new image and PDF imports
*   GPS location
*   Crop center (derived from the focusing area)
*   Orientation
*   Date (start, end and original publication date)

On new image imports, empty editorial fields are filled from metadata. A supplied
title, summary or body (including translated content) is preserved. Image
replacement does not import these text defaults.

Titles prefer EXIF document name (also populated from PNG/XMP titles), IPTC
object name, then IPTC headline. If none is present, the first description line
is used. Descriptions prefer EXIF image description (including PNG/XMP), IPTC
caption, then the first useful comment. Whitespace-only and markup-only values
are ignored. Titles are limited to 120 characters and summaries to the first
paragraph, at most 300 characters. Longer descriptions are retained in body as
escaped text with line breaks. The existing filename fallback applies when no
useful title can be derived. These defaults also apply when
`is_force_medium_props` is false, but never overwrite supplied editorial text.

Image identification stores metadata from JPEG, PNG and GIF in the medium
record. Core extracts the following fields alongside `exif`:

* `iptc`: a map from IIM dataset numbers (for example `2:25` for keywords and
  `2:80` for by-line) to lists of binary values, in file order. Values retain
  their original encoding; `1:90` contains the coded character set declaration.
* `xmp`: a list of XML trees, including complete extended XMP packets. Each
  element is a map with binary keys `name`, `attributes` and `children`.
  Children are element maps or text binaries. Namespace declarations, attribute
  values, RDF arrays and language alternatives are preserved.
* `comments`: a list of JPEG/GIF comment blocks and PNG Comment text in file
  order. JPEG and GIF comment bytes are retained; PNG text is decoded to UTF-8.
* `png_text`: PNG keywords mapped to lists of entries with `text`, `language`
  and `translated_keyword`. Repeated values and international text are retained.
  XMP packets are stored in `xmp` instead of duplicated here.

PNG supports `tEXt`, `zTXt`, `iTXt`, `eXIf` and `tIME`; GIF supports comment
extensions and XMP application extensions, including metadata after frames.
Known PNG text fields are also mapped into `exif`:

| PNG field | EXIF field |
| --- | --- |
| Author | artist |
| Description | image_description |
| Title | document_name |
| Copyright | copyright |
| Software | software |
| tIME modification timestamp | date_time |

XMP creator, description, title, rights and creator tool map to the equivalent
EXIF fields, as do TIFF-schema artist, description, make and model. The first
value (preferably the default language) supplies the scalar EXIF field; the full
XMP remains available. Embedded EXIF overrides derived values, and PNG text
has priority over XMP equivalents. PNG Keywords and Source text map to canonical
keywords and source fields. Free-form Creation Time is retained without guessing a date. PNG EXIF orientation and
subject area are historical metadata and do not change rendering or cropping.

Absent metadata fields are omitted. Photoshop and IPTC previews and XMP
thumbnails are excluded. Extraction reads at most 8 MiB of JPEG headers and
stops before compressed image data. PNG and GIF readers seek past pixel data
and palettes. Their metadata and traversal budgets are 8 MiB; decoded PNG text
has an aggregate 64 KiB storage budget, including keywords and language
labels. JPEG/GIF comments, IPTC and XMP share a separate 64 KiB text budget;
EXIF retains its existing 64 KiB decoder limit. Text is truncated at UTF-8 character boundaries before storage or mapping
to EXIF/comments; decompression stops at the remaining budget. Oversized XMP
packets are omitted instead of storing incomplete XML. PNG metadata CRCs are
checked. Malformed and incomplete metadata is ignored.
Extraction does not modify the file. Optional stripping is described below; it preserves color profiles and colorspace.
Metadata values are untrusted input and must be escaped when rendered.

Keywords are collected from IPTC 2:25 and XMP dc:subject arrays; PNG Keywords and
PDF Keywords strings are split on commas/semicolons. Canonical keyword lists are
stored in `medium.exif.keywords` without creating keyword resources. Credit and
source come from IPTC 2:110/2:115, Photoshop XMP Credit/Source, Dublin Core source,
and Creative Commons attributionName/attributionURL. XMP cc:license and
xmpRights:UsageTerms/WebStatement supply license metadata. These fields can be
retained independently through Keywords, Credit / source and License.

Canonical fields are published by `media_upload_props` before resource-property
observers run. When `mod_copyright` is enabled it imports retained credit into
`rights_attribution`, source text/URL into `provenance_html`/`provenance_url`, and
recognized license values into `rights` for new media resources. Editorial values
are preserved. Unknown usage terms remain in the medium; copyright years are not
inferred from photo dates or free text.

All four metadata formats share one JPEG header traversal. EXIF APP1 segments
are decoded in memory by `erlang_exif`, preserving the existing typed values
and filtering of maker notes, EXIF user comments and zero-filled fields.
EXIF can appear after other header segments, including beyond the first 64 KiB
of the file. The EXIF decoder itself still has a 64 KiB input limit.

Privacy and stripping
---------------------

With this module enabled, Configuration > Privacy > Uploaded media controls
future uploads and replacements. Existing archives and resource properties are
not rewritten. The JSON setting `mod_media_exif.metadata_privacy` is saved as one
value so requests never see a partially updated policy. Missing settings preserve
legacy behavior: stripping off, all extracted metadata retained, exact coordinates,
and title/summary/body import enabled. Invalid settings reject file uploads.

The settings are `strip` (boolean), `retain` (`all`, `selected`, `none`), `fields`
(a list of `title`, `description`, `creator`, `copyright`, `capture_date`, `camera`,
`location`, `focus_point`, `keywords`, `credit_source`, `license`), `location` (`remove`, `rounded`, `exact`), `precision` (0–6 decimal
places), and `import_title`, `import_summary`, `import_body` (booleans).

Selected retention rebuilds a recognized EXIF-shaped map and discards the raw
IPTC/XMP/PNG/comment/PDF containers. Location removal or rounding also uses this
rebuilding approach when retention is `all`, avoiding copies of precise locations
in another format. Camera selection keeps make/model, lens information, focal
length, aperture, shutter speed, ISO, metering, flash and related exposure settings,
not serial numbers or unique image identifiers. Location selection keeps a signed
coordinate pair, not altitude, direction or place names. Retained coordinates set
the created media resource's GPS location unless editorial coordinates are supplied.
Focus point selection keeps the EXIF subject area and the derived crop point;
it is included in the default field selection and recommended preset.
Retained free text can still contain identifying information. Rounding reduces
precision, not anonymity. Explicit editorial text, dates and locations win over
metadata-derived defaults.

The recommended preset strips JPEG/PNG/GIF files, retains title, description and
copyright and focus point, and discards location, capture dates and camera information. Retained
fields remain in Zotonic and are not written back to the file. The original file
is read-only: ExifTool writes a new temporary image through the `exiftool_strip`
sandbox/runner profile. Before archival a streaming verifier checks compressed
image data, color information, palettes, animation and JPEG orientation, and rejects
remaining non-rendering metadata. ICC profiles are preserved verbatim, including
any descriptive fields inside the profile. Unknown output chunks/extensions,
malformed images, unavailable tools and failed validation stop the upload.
JPEG orientation remains as a minimal rendering tag; pixels are not autorotated.

Stripping requires a runner advertising stripping capability or an installed local
ExifTool when local execution/fallback is configured. Extraction-only runners are
not eligible. Output and intermediate files are cleaned on success, failure and
worker termination. No unstripped archive backup is created. PDFs and other formats
are explicitly outside file-stripping coverage; their extracted metadata is still
filtered. ExifTool PDF edits are reversible and therefore unsuitable for stripping.
Filenames, page/image content and previously stored media are not anonymized.

The `media_upload_prepare` fold runs after existing preprocessing/sanitization and
before archive copying. `media_upload_props` also filters metadata-only imports and
updates. Pure record updates/copies that reuse an existing archived file do not
rewrite that file; use a replacement upload or a separate migration for old files.

Accepted Events
---------------

This module handles the following notifier callbacks:

- `observe_media_upload_prepare`: Filter metadata and optionally strip a new image before archival.
- `observe_media_upload_props`: Apply retention to medium properties, including metadata-only imports.
- `observe_media_upload_rsc_props`: Import permitted metadata into empty resource fields.

Replacement uploads preserve resource properties unless the upload option
`{media_metadata_update, true}` is set. This imports available retained metadata,
without clearing properties for missing values. `{media_metadata_keep_text, true}`
(the default) preserves title, summary and body. Setting it to `false` allows
these texts to be updated, subject to the site's text-import settings.

The `media_privacy_save` submit and `media_privacy_preset` postback require an
editable administrator context. Their payloads are validated by `m_media_privacy`.

").
-author("Marc Worrell <marc@worrell.nl>").

-mod_title("Media metadata").
-mod_description("Extract media metadata and configure upload privacy and image metadata stripping").

-include_lib("zotonic_core/include/zotonic.hrl").

-export([
    observe_media_upload_prepare/3,
    observe_media_upload_props/3,
    event/2,
    observe_media_upload_rsc_props/3,
    medium_props/1
]).

observe_media_upload_prepare(Event, Acc, Context) ->
    z_media_privacy_upload:prepare(Event, Acc, Context).

observe_media_upload_props(#media_upload_props{}, Medium0, Context) ->
    % Publish canonical fields before resource-property observers run. Optional
    % consumers such as mod_copyright can use these without a module dependency.
    Fields = maps:with([<<"keywords">>, <<"credit">>, <<"source">>],
        z_media_metadata_import:fields(Medium0)),
    Medium = case map_size(Fields) of
        0 -> Medium0;
        _ ->
            Exif = case maps:get(<<"exif">>, Medium0, #{}) of
                M when is_map(M) -> M;
                L when is_list(L) ->
                    {ok, M} = z_props:from_list(L),
                    M;
                _ -> #{}
            end,
            Medium0#{<<"exif">> => maps:merge(Exif, Fields)}
    end,
    case m_media_privacy:policy(Context) of
        {ok, Policy} -> z_media_metadata_privacy:filter(Medium, Policy);
        {error, _} -> z_media_metadata_privacy:filter(Medium,
            (z_media_metadata_privacy:defaults())#{<<"retain">> => <<"none">>})
    end.

event(#submit{message = media_privacy_save}, Context) ->
    Result = case m_media_privacy:from_form(z_context:get_q_all_noz(Context)) of
        {ok, P} -> m_media_privacy:save(P, Context);
        Error -> Error
    end,
    privacy_result(Result, Context);
event(#postback{message = media_privacy_preset}, Context) ->
    privacy_result(m_media_privacy:save(z_media_metadata_privacy:preset(), Context), Context).

privacy_result(ok, Context) ->
    z_render:wire({reload, []}, z_render:growl(?__("Media privacy settings saved.", Context), Context));
privacy_result({error, eacces}, Context) ->
    z_render:growl_error(?__("You do not have permission to change these settings.", Context), Context);
privacy_result({error, _}, Context) ->
    z_render:growl_error(?__("Could not save media privacy settings. Check the selected values.", Context), Context).

observe_media_upload_rsc_props(#media_upload_rsc_props{id = insert_rsc} = Upload, Props, Context) ->
    import_rsc_props(Upload, Props, Context);
observe_media_upload_rsc_props(#media_upload_rsc_props{options = Options} = Upload, Props, Context) ->
    case proplists:get_value(media_metadata_update, Options, false) of
        true -> replacement_props(Upload, Props, Context);
        _ -> Props
    end.

%% Only present, retained metadata may replace editorial properties. Never use
%% the filename fallback or clear a property because the new file lacks metadata.
replacement_props(#media_upload_rsc_props{id = Id, options = Options} = Upload, Props, Context) ->
    Imported = import_rsc_props(Upload#media_upload_rsc_props{id = insert_rsc}, #{}, Context),
    Changes0 = maps:filter(fun(_, V) -> V =/= #{} andalso not empty_text(V) end, Imported),
    Changes1 = case proplists:get_value(media_metadata_keep_text, Options, true) of
        false -> Changes0;
        _ -> maps:without([<<"title">>, <<"summary">>, <<"body">>], Changes0)
    end,
    Changes = case maps:find(<<"medium_edit_settings">>, Changes1) of
        {ok, Settings} ->
            Existing = case maps:find(<<"medium_edit_settings">>, Props) of
                {ok, Value} -> Value;
                error -> m_rsc:p(Id, medium_edit_settings, Context)
            end,
            Base = case Existing of M when is_map(M) -> M; _ -> #{} end,
            Changes1#{<<"medium_edit_settings">> => maps:merge(Base, Settings)};
        error -> Changes1
    end,
    maps:merge(Props, Changes).

import_rsc_props(#media_upload_rsc_props{medium=Medium0} = Upload0, Props, Context) ->
    {ok, Policy} = m_media_privacy:policy(Context),
    Medium = z_media_metadata_privacy:filter(Medium0, Policy),
    Upload = Upload0#media_upload_rsc_props{medium = Medium},
    Exif = maps:get(<<"exif">>, Medium, #{}),
    PropsForced = forced_props(Props, Medium),
    PropsOverlay0 = overlay_props(Exif),
    PropsOverlay = case z_media_metadata_privacy:location(Medium) of
        {Lat, Lng} -> PropsOverlay0#{<<"location_lat">> => Lat, <<"location_lng">> => Lng};
        undefined -> PropsOverlay0
    end,
    Props1 = maps:merge(Props, PropsForced),
    % Explicit editorial dates and locations take precedence over metadata defaults.
    Props2 = maps:merge(PropsOverlay, Props1),
    import_text_props(Upload, Props2, Policy).

%% New resources receive text defaults. Explicit replacement imports reuse this
%% mapping and then apply their overwrite/keep-text choices.
import_text_props(#media_upload_rsc_props{id = insert_rsc, mime = Mime, medium = Medium}, Props, Policy)
        when Mime =:= <<"application/pdf">>; binary_part(Mime, 0, 6) =:= <<"image/">> ->
    Keys = [K || K <- [<<"title">>, <<"summary">>, <<"body">>],
        maps:get(<<"import_", K/binary>>, Policy)],
    Defaults = maps:with(Keys, z_media_metadata_import:props(Medium)),
    lists:foldl(fun(Key, Acc) ->
        case empty_text(maps:get(Key, Acc, undefined)) of
            true ->
                case maps:find(Key, Defaults) of
                    {ok, Value} -> Acc#{Key => Value};
                    error when Key =:= <<"title">> -> Acc#{Key => <<>>};
                    error -> Acc
                end;
            false -> Acc
        end
    end, Props, [<<"title">>, <<"summary">>, <<"body">>]);
import_text_props(_, Props, _) -> Props.

empty_text(#trans{tr = Translations}) ->
    lists:all(fun({_, V}) -> empty_text(V) end, Translations);
empty_text(Value) when is_binary(Value); is_list(Value) ->
    z_utils:is_empty(z_string:trim(Value));
empty_text(Value) -> z_utils:is_empty(Value).

medium_props(undefined) ->
    #{};
medium_props(Medium) ->
    Exif = maps:get(<<"exif">>, Medium, #{}),
    maps:merge(Exif, overlay_props(Exif)).

forced_props(Props, Medium) ->
    ImageSettings = maps:get(<<"medium_edit_settings">>, Props, #{}),
    SubjectPoint = maps:get(<<"subject_point">>, Medium, undefined),
    #{
        <<"medium_edit_settings">> => crop_center(Medium, ImageSettings, SubjectPoint)
    }.

overlay_props(Exif) when is_list(Exif) ->
    {ok, ExifMap} = z_props:from_list(Exif),
    overlay_props(ExifMap);
overlay_props(Exif) when is_map(Exif) ->
    DateStart = first_datetime([maps:get(Key, Exif, undefined)
        || Key <- [<<"date_time_original">>, <<"date_time_digitized">>, <<"date_time">>]]),
    PropsOverlay = #{
        <<"date_start">> => DateStart,
        <<"date_end">> => DateStart,
        <<"org_pubdate">> => DateStart,
        <<"location_lat">> => element(1, coordinates(Exif)),
        <<"location_lng">> => element(2, coordinates(Exif))
    },
    maps:filter(fun(_K, V) -> V =/= undefined end, PropsOverlay).

crop_center(Medium, undefined, Crop) ->
    crop_center(Medium, #{}, Crop);
crop_center(#{ <<"width">> := W, <<"height">> := H }, Settings, {X,Y}) when W > 0, H > 0 ->
    CX = z_convert:to_float(X) / z_convert:to_float(W),
    CY = z_convert:to_float(Y) / z_convert:to_float(H),
    case CX >= 0.0 andalso CX =< 1.0 andalso CY >= 0.0 andalso CY =< 1.0 of
        true ->
            Settings#{
                <<"crop_center_x">> => CX,
                <<"crop_center_y">> => CY
            };
        false ->
            Settings
    end;
crop_center(_Medium, Settings, _Crop) ->
    Settings.

coordinates(Exif) ->
    case z_media_metadata_privacy:location(#{<<"exif">> => Exif}) of
        undefined -> {undefined, undefined};
        Pair -> Pair
    end.

%% Prefer capture time over digitization and modification time; skip invalid dates.
first_datetime([Value | Rest]) ->
    case to_dt(Value) of
        undefined -> first_datetime(Rest);
        DateTime -> DateTime
    end;
first_datetime([]) -> undefined.

to_dt(undefined) ->
    undefined;
to_dt(<<Y:4/binary, $:, M:2/binary, $:, D:2/binary, " ", H:2/binary, $:, I:2/binary, $:, S:2/binary>>) ->
    % <<"2015:12:04 18:05:05">>
    try
        valid_datetime({{z_convert:to_integer(Y), z_convert:to_integer(M), z_convert:to_integer(D)},
            {z_convert:to_integer(H), z_convert:to_integer(I), z_convert:to_integer(S)}})
    catch
        _:_ ->
            % Issue #1557: empty dates with <<"    :  :     :  :  ">>
            undefined
    end;
to_dt(DT) ->
    try
        valid_datetime(qdate:to_date(DT))
    catch
        _:_ -> undefined
    end.

valid_datetime({Date, {H, I, S}} = DT)
        when is_integer(H), H >= 0, H < 24,
             is_integer(I), I >= 0, I < 60, is_integer(S), S >= 0, S < 60 ->
    case calendar:valid_date(Date) of
        true -> DT;
        false -> undefined
    end;
valid_datetime(_) -> undefined.
