{# Shown on top of the resource edit page #}
<div class="admin-header">
    <div class="admin-header-meta">
        <a class="edit-back"
           data-onclick-topic="model/location/post/redirect/back"
           href="{% url admin %}"
        >
            <span class="fa fa-arrow-left" aria-hidden="true"></span> {_ Back _}
        </a>
        {% block header_meta %}
            <span class="edit-resource-id">#{{ id }}</span>
            <span class="admin-edit-dates">
                {_ Created: _} {{ id.created|date:"Y-m-d H:i" }}
                {% if id.creator_id %}
                    {_ by _} <a href="{% url admin_edit_rsc id=id.creator_id %}">{% include "_name.tpl" id=id.creator_id %}</a>
                {% endif %}
                &middot;
                {_ Modified: _} {{ id.modified|date:"Y-m-d H:i" }}
                {% if id.modifier_id %}
                    {_ by _} <a href="{% url admin_edit_rsc id=id.modifier_id %}">{% include "_name.tpl" id=id.modifier_id %}</a>
                {% endif %}
            </span>
        {% endblock %}
    </div>

    {% with id.depiction as depict %}
        {% if depict %}
            {% image depict mediaclass="admin-leader-image" class="admin-leader" title=depict.id.title %}
        {% endif %}

        {% with id.category_id as cat_id %}
            <div class="{% if depict %}admin-header-has-image{% endif %}">
                <div class="edit-title">
                    <h2 {% include "_language_attrs.tpl" %}>
                        {{ id.title|default:id.short_title|default:("<em>" ++ _"untitled" ++ "</em>")}}

                    {% if id.is_protected %}
                        &nbsp; <small class="fa fa-lock text-muted small" title="{_ Protected, not deletable _}"></small>
                    {% endif %}

                    </h2>
                    {% include "_admin_pin_menu.tpl" id=id %}
                </div>
                <a class="admin-btn-category" href="javascript:;" id="changecategory" title="{_ Change category _}">
                    <span class="fa fa-tag" aria-hidden="true"></span>
                    {% for cid in m.category[cat_id].path|reversed %}
                        {{ cid.title }} ›
                    {% endfor %}
                    {{ cat_id.title }}

                    {% if m.modules.active.mod_content_groups %}
                        {% with id.content_group_id|default:m.rsc.default_content_group.id as cg_id %}
                            <span class="text-muted" title="{_ Content group _}">
                                ({{ cg_id.short_title|default:cg_id.title|truncatechars:20 }})
                            </span>
                        {% endwith %}
                    {% endif %}
                </a>
                {% wire id="changecategory"
                    action={dialog_open
                        title=[ _"Category:", " ", cat_id.title|default:_"untitled" ]
                        template="_action_dialog_change_category.tpl"
                        id=id
                        cat_id=cat_id
                    }
                %}

                <a class="edit-category-list" href="{% url admin_overview_rsc qcat=cat_id %}">
                    {% trans "Show all {title} pages" title=cat_id.title %}
                </a>

                {% include "_admin_authoritative_info.tpl" %}
                {% live template="_admin_edit_parent_collections.tpl" topic={subject id=id predicate="haspart"} id=id %}
            </div>
        {% endwith %}
    {% endwith %}
</div>
