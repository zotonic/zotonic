%% @author Marc Worrell <marc@worrell.nl>
%% @copyright 2026 Marc Worrell <marc@worrell.nl>
%% @doc Flatten XMP metadata into rows for display.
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

-module(filter_media_xmp_rows).
-moduledoc(#{
    zotonic_keywords => [
        "reference", "frontend_developer", "template_filter", "metadata", "media_management", "format"
    ]
}).
-moduledoc("
Flatten extracted XMP trees from `medium.xmp` into an ordered list of
`{Path, Value}` tuples containing binaries. Paths retain element names, child
positions and attributes, including language tags. Namespace declarations are
omitted. Unsupported input returns an empty list; malformed nodes are skipped.

Use the filter to display the XMP metadata stored with a medium:

```django
{% for name, value in medium.xmp|media_xmp_rows %}
    <dt>{{ name|escape }}</dt>
    <dd>{{ value|escape|linebreaksbr }}</dd>
{% endfor %}
```

Both paths and values come from the uploaded file and must be escaped. The
filter does not perform access checks; the calling page controls access to the
medium and its metadata.
").

-export([media_xmp_rows/2]).

-spec media_xmp_rows(Trees, Context) -> Rows
    when Trees :: term(), Context :: z:context(), Rows :: [{binary(), binary()}].
media_xmp_rows(Trees, _Context) when is_list(Trees) ->
    lists:append([rows(Tree, <<>>, 0) || Tree <- Trees]);
media_xmp_rows(_, _) -> [].

rows(_, _, Depth) when Depth > 64 -> [];
rows(#{<<"name">> := Name, <<"attributes">> := Attrs, <<"children">> := Children}, Parent, Depth)
    when is_binary(Name), is_map(Attrs), is_list(Children) ->
    Path = path(Parent, Name),
    Attributes = [
        {path(Path, <<"@", K/binary>>), V}
        || {K, V} <- lists:sort(maps:to_list(Attrs)),
           is_binary(K), is_binary(V), not is_namespace(K)
    ],
    HasSiblings = length(Children) > 1,
    {ChildRows, _} = lists:mapfoldl(fun(Child, N) ->
        ChildPath = case Child of
            #{<<"name">> := _} when HasSiblings ->
                <<Path/binary, "[", (integer_to_binary(N))/binary, "]">>;
            _ -> Path
        end,
        {rows(Child, ChildPath, Depth + 1), N + 1}
    end, 1, Children),
    Attributes ++ lists:append(ChildRows);
rows(Text, Path, _) when is_binary(Text) -> [{Path, Text}];
rows(_, _, _) -> [].

path(<<>>, Name) -> Name;
path(Parent, Name) -> <<Parent/binary, " / ", Name/binary>>.

is_namespace(<<"xmlns">>) -> true;
is_namespace(<<"xmlns:", _/binary>>) -> true;
is_namespace(_) -> false.
