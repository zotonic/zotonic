-module(backup_restore_content_group_tests).
-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-include_lib("zotonic_core/include/zotonic.hrl").

optional_content_group_test() ->
    Context = #context{},
    meck:new(z_module_manager, [no_link]),
    meck:new(m_rsc, [no_link]),
    try
        meck:expect(z_module_manager, active, fun(mod_content_groups, _) -> false end),
        ?assert(m_backup_revision:is_valid_content_group(undefined, #{}, Context)),
        ?assert(m_backup_revision:is_valid_content_group(undefined,
            #{ <<"content_group_id">> => undefined }, Context)),
        % An existing historical assignment cannot silently be discarded.
        ?assertNot(m_backup_revision:is_valid_content_group(undefined,
            #{ <<"content_group_id">> => 123 }, Context)),
        meck:expect(m_rsc, is_a, fun
            (456, content_group, _) -> true;
            (_, _, _) -> false
        end),
        ?assert(m_backup_revision:is_valid_content_group(456,
            #{ <<"content_group_id">> => 123 }, Context)),
        ?assertNot(m_backup_revision:is_valid_content_group(789, #{}, Context)),
        meck:expect(z_module_manager, active, fun(mod_content_groups, _) -> true end),
        ?assertNot(m_backup_revision:is_valid_content_group(undefined, #{}, Context))
    after
        meck:unload([z_module_manager, m_rsc])
    end.
-endif.
