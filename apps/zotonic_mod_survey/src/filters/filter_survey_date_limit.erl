%% @doc Resolve survey date limits in the respondent's timezone.
%% @end

-module(filter_survey_date_limit).
-moduledoc("
Format a fixed or relative survey date limit for an HTML date input.
For example, `{{ blk.maxval|survey_date_limit }}` resolves `-18 years`
relative to the respondent's local calendar date.
").

-export([survey_date_limit/2]).

-spec survey_date_limit(Value, Context) -> binary() | undefined when
    Value :: binary() | undefined,
    Context :: z:context().
survey_date_limit(Value, Context) when is_binary(Value), Value =/= <<>> ->
    case z_datetime:to_local_date(Value, Context) of
        undefined -> undefined;
        Date -> z_convert:to_binary(z_datetime:format_utc({Date, {0,0,0}}, "Y-m-d", Context))
    end;
survey_date_limit(_, _Context) ->
    undefined.
