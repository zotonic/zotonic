{# Select a predicate before finding a subject or object for the connection. #}
<div class="form-group">
    <label for="{{ #predicate }}">{_ Predicate _}</label>
    <select id="{{ #predicate }}" class="form-control">
        <option value="">{_ Select a predicate _}</option>
        {% with subject_id|if:"outgoing":"incoming" as direction %}
            {% for pred in m.admin.connect_predicates[direction][subject_id|default:object_id]|sort:`title` %}
                <option value="{{ pred.name|escape }}">{{ pred.title }}</option>
            {% endfor %}
        {% endwith %}
    </select>
    {% wire id=#predicate type="change"
        action={update target=#find_connection
            template="_action_dialog_connect_select_predicate_find.tpl"
            subject_id=subject_id
            object_id=object_id
        }
    %}
</div>

<div id="{{ #find_connection }}">
    {% include "_action_dialog_connect_select_predicate_find.tpl" %}
</div>
