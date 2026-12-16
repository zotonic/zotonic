<li class="list-group-item" data-position="{{ panel.inherited.position }}">
    <span class="dashboard-grip" aria-hidden="true" title="{_ Drag to reorder _}"></span>
    <label>
        <input type="checkbox" name="panel_id" value="{{ panel.id|escape }}"
            data-inherited="{% if panel.inherited.enabled %}1{% else %}0{% endif %}"
            {% if panel.enabled %}checked{% endif %}>
        {{ panel.title|escape }}
        {% if panel.query_id %}
            <small class="text-muted">{_ Query _} #{{ panel.query_id }}</small>
        {% endif %}
        <small class="text-muted" data-visibility hidden>{% if panel.inherited.enabled %}{_ Hidden _}{% else %}{_ Added _}{% endif %}</small>
    </label>
    <button class="btn btn-link btn-xs dashboard-reset" type="button" data-reset-panel hidden
            title="{_ Reset visibility and settings _}" aria-label="{_ Reset visibility and settings _} · {{ panel.title|escape }}">
        <span class="fa fa-undo" aria-hidden="true"></span> <span class="hidden-xs">{_ Reset panel _}</span>
    </button>
    <button class="btn btn-link btn-xs" type="button" data-settings aria-expanded="{% if panel.id == focus_panel %}true{% else %}false{% endif %}"
            title="{_ Panel settings _}" aria-label="{_ Panel settings _} · {{ panel.title|escape }}">
        <span class="fa fa-cog" aria-hidden="true"></span>
    </button>
    <div class="btn-group">
        <button class="btn btn-default btn-xs" type="button" data-move="up"
                aria-label="{_ Move up _} · {{ panel.title|escape }}">
            <span class="glyphicon glyphicon-arrow-up" aria-hidden="true"></span>
        </button>
        <button class="btn btn-default btn-xs" type="button" data-move="down"
                aria-label="{_ Move down _} · {{ panel.title|escape }}">
            <span class="glyphicon glyphicon-arrow-down" aria-hidden="true"></span>
        </button>
    </div>
    <div class="dashboard-options"{% if panel.id != focus_panel %} hidden{% endif %}>
        {% if panel.query_id and not panel.inherited.enabled %}
            <input type="hidden" name="keep-{{ panel.id|escape }}" value="1">
            <button type="button" class="btn btn-link btn-xs" data-remove-query
                    title="{_ The query resource will be kept. _}">{_ Remove panel _}</button>
        {% endif %}
        {% if panel.search_id %}
            <label>
                {% trans "Search name" msgctxt="saved search" %}
                <input class="form-control input-sm" name="title-{{ panel.id|escape }}"
                       maxlength="80" value="{{ panel.title|escape }}">
            </label>
        {% endif %}
        {% if panel.views %}
            <span class="dashboard-field">
                <label>
                    <span>{% trans "Display" msgctxt="panel display mode" %}</span>
                    <select class="form-control input-sm" name="view-{{ panel.id|escape }}" data-view data-inherited="{{ panel.inherited.view }}">
                        <option value="standard">{% if panel.collector_id %}{_ Chart _}{% else %}{_ Standard _}{% endif %}</option>
                        {% for view in panel.views %}
                            <option value="{{ view }}" {% if panel.view == view %}selected{% endif %}>
                                {% if view == `compact` %}{_ Compact list _}{% elseif view == `thumbnails` %}{_ Thumbnails _}{% elseif view == `counter` %}{% trans "Counter" msgctxt="panel display mode" %}{% endif %}
                            </option>
                        {% endfor %}
                    </select>
                </label>
            </span>
        {% endif %}
        {% if panel.is_list %}
            <span class="dashboard-field" data-limit {% if panel.view == `counter` %}hidden{% endif %}>
                <label>
                    <span>{_ Results _}</span>
                    <select class="form-control input-sm" name="limit-{{ panel.id|escape }}" data-inherited="{{ panel.inherited.pagelen }}">
                        {% for size in [3,5,10,20] %}
                            <option value="{{ size }}" {% if panel.pagelen == size %}selected{% endif %}>{{ size }}</option>
                        {% endfor %}
                    </select>
                </label>
            </span>
        {% endif %}
        {% if panel.is_list or panel.can_hide_empty %}
            <span class="dashboard-field">
                <label>
                    <input type="checkbox" name="empty-{{ panel.id|escape }}" value="1"
                           data-inherited="{% if panel.inherited.hide_empty %}1{% else %}0{% endif %}" {% if panel.hide_empty %}checked{% endif %}>
                    <span>{_ Hide when empty _}</span>
                </label>
            </span>
        {% endif %}
        <span class="dashboard-field">
            <label>
                <input type="checkbox" name="wide-{{ panel.id|escape }}" value="1"
                       data-inherited="{% if panel.inherited.full_width %}1{% else %}0{% endif %}" {% if panel.full_width %}checked{% endif %}>
                <span>{_ Full width _}</span>
            </label>
        </span>
    </div>
</li>
