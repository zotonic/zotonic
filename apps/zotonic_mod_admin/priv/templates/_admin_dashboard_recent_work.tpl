{% if m.acl.user and m.acl.use.mod_admin %}
    {% if panel.view == `counter` %}
        {% if m.modules.active.mod_backup %}
            {% with m.search.count.query::%{edited_by_me: true, query_id: "admin_overview_query", is_published: "all"} as matches %}
                {% include "_admin_dashboard_counter.tpl" headline=panel.title count=matches.result[1] edited_by_me %}
            {% endwith %}
        {% else %}
            {% with m.search.count.query::%{modifier_id: m.acl.user, is_published: "all"} as matches %}
                {% include "_admin_dashboard_counter.tpl" headline=panel.title count=matches.result[1] modifier_id=m.acl.user %}
            {% endwith %}
        {% endif %}
    {% elseif m.modules.active.mod_backup %}
        {% with m.backup_revision.recent_edits[panel.pagelen|default:5] as edits %}
            {% include "admin_widget_dashboard_latest.tpl"
                headline=_"Recently edited by me"
                edited_by_me
                show_date
                edit_dates=edits.dates
                items=edits.ids|default:[]
            %}
        {% endwith %}
    {% else %}
        {% include "admin_widget_dashboard_latest.tpl"
            headline=_"Last modified by me"
            modifier_id=m.acl.user
            show_date
            items=m.search[{query modifier_id=m.acl.user is_published=`all` zsort="-modified" pagelen=panel.pagelen|default:5}]
        %}
    {% endif %}
{% endif %}
