{% with (panel.view == `counter`)|if:"counter":panel.pagelen as limit %}
    {% if panel.query_id %}
        {% include "_admin_dashboard_search_results.tpl" preview=m.admin_dashboard_query.preview[panel.query_id][limit] %}
    {% else %}
        {% include "_admin_dashboard_search_results.tpl" preview=m.admin_saved_search.preview[panel.search_id][limit] %}
    {% endif %}
{% endwith %}
