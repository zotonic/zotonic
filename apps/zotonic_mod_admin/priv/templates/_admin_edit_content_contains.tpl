{% extends "admin_edit_widget_std.tpl" %}
{% block widget_title %}
    {{ m.rsc.haspart.title }}
    <span class="edit-widget-hint">{_ These are the pages in this collection. _}</span>
{% endblock %}
{% block widget_show_minimized %}false{% endblock %}
{% block widget_id %}edit-contains{% endblock %}
{% block widget_content %}
    <div id="{{ #contains_undo }}"></div>
    {% include "_admin_edit_connection_list.tpl" predicate=`haspart` detailed undo_message_id=#contains_undo %}
{% endblock %}
