{# Refreshed on save. Keep the live draft title outside this replacement. #}
<a class="edit-back" data-onclick-topic="model/location/post/redirect/back"
   href="{% url admin %}" aria-label="{_ Back _}" title="{_ Back _}">
    <span class="fa fa-arrow-left" aria-hidden="true"></span>
</a>
{% with id.category_id as cat_id %}
    <button type="button" class="btn btn-link dropdown-toggle edit-category" id="changecategory"
            aria-haspopup="dialog"
            title="{_ Change category _} · {% for cid in m.category[cat_id].path|reversed %}{{ cid.title }} › {% endfor %}{{ cat_id.title }}">
        <span class="sr-only">{_ Change category _}</span>
        {{ cat_id.title|default:_"untitled" }}
    </button>
    {% wire id="changecategory"
        action={dialog_open
            title=[ _"Category:", " ", cat_id.title|default:_"untitled" ]
            template="_action_dialog_change_category.tpl"
            id=id
            cat_id=cat_id
        }
    %}
{% endwith %}
<span class="text-muted" aria-hidden="true">/</span>
<div class="dropdown">
    <button class="btn btn-link dropdown-toggle" type="button" data-toggle="dropdown"
            aria-expanded="false" title="{_ Created and modified _}">
        #{{ id }} <span class="fa fa-history" aria-hidden="true"></span>
    </button>
    <div class="dropdown-menu edit-history">
        {% block header_meta %}
            <dl class="edit-history-dates">
                <dt>{_ Created _}</dt>
                <dd>
                    <time>{{ id.created|date:_"j M Y, H:i" }}</time>
                    {% if id.creator_id %}
                        <a href="{% url admin_edit_rsc id=id.creator_id %}">{% include "_name.tpl" id=id.creator_id %}</a>
                    {% endif %}
                </dd>
                <dt>{_ Modified _}</dt>
                <dd>
                    <time>{{ id.modified|date:_"j M Y, H:i" }}</time>
                    {% if id.modifier_id %}
                        <a href="{% url admin_edit_rsc id=id.modifier_id %}">{% include "_name.tpl" id=id.modifier_id %}</a>
                    {% endif %}
                </dd>
            </dl>
        {% endblock %}
        {% optional include "_admin_edit_recent_revisions.tpl" id=id %}
    </div>
</div>
{% optional include "_admin_edit_user_indicator.tpl" id=id %}
{% if id.is_protected %}
    <span class="fa fa-lock text-muted" title="{_ Protected, not deletable _}"></span>
{% endif %}
{% include "_admin_pin_menu.tpl" id=id %}
