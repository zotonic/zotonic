{% with m.edge.o_count[id].haspart as count %}
    {% if count == 1 %}
        {_ 1 item _}
    {% else %}
        {% trans "{count} items" count=count %}
    {% endif %}
{% endwith %}
