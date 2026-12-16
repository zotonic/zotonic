<div id="dashboard-editor">
{% with m.admin_dashboard.editor[dashboard_scope|default:"user:me"] as editor %}
{% if editor %}
{% if editor.scopes|length > 1 %}
    <div class="form-group">
        <label for="dashboard-scope">{_ Dashboard _}</label>
        <select id="dashboard-scope" class="form-control"
                data-discard="{_ Discard your unsaved changes and switch dashboards? _}">
            {% for scope in editor.scopes %}
                <option value="{{ scope.key|escape }}" {% if scope.key == editor.scope %}selected{% endif %}>
                    {{ scope.title|escape }}
                </option>
            {% endfor %}
        </select>
        {% wire id="dashboard-scope" type="change" postback={dashboard_scope} delegate=`mod_admin` %}
    </div>
{% endif %}
{% wire id="dashboard-form" type="submit" postback={dashboard_save scope=editor.scope} delegate=`mod_admin` %}
<form id="dashboard-form" method="post" action="postback">
    {% if editor.shared %}
        <p class="alert alert-info">
            {% if editor.scope == "site" %}
                {_ These defaults apply across the site. Group and personal settings take precedence. _}
            {% else %}
                {_ Changing the defaults for _} <strong>{{ editor.title|escape }}</strong>.
                {_ Members keep their personal settings. _}
            {% endif %}
        </p>
    {% endif %}
    <p class="text-muted">{_ Inherited from _} <strong>{{ editor.source|escape }}</strong>.
        {_ Use the undo buttons to restore inherited settings, then save. _}</p>
    <p>{_ Select panels to show. Drag the handles or use the arrows to reorder them. _}
        <button type="button" class="btn btn-link btn-xs" id="dashboard-reset-order" hidden>
            <span class="fa fa-undo" aria-hidden="true"></span> {% trans "Reset order" msgctxt="panel ordering" %}
        </button>
    </p>
    <div class="dashboard-query-toolbar">
        <strong>{_ Panels _}</strong>
        <button type="button" id="dashboard-query-toggle" class="btn btn-link btn-sm"
                aria-expanded="false" aria-controls="dashboard-query-picker">
            <span class="fa fa-plus" aria-hidden="true"></span> {_ Add query panel _}
        </button>
    </div>
    {% wire name="dashboard-find-query" postback={dashboard_find_query prefix=#queryresults} delegate=`mod_admin` %}
    <div id="dashboard-query-picker" hidden>
        <button class="btn btn-link btn-xs pull-right" type="button" data-close aria-label="{_ Close _}">
            <span class="fa fa-times" aria-hidden="true"></span>
        </button>
        <label for="dashboard-query-search">{_ Find a query _}</label>
        <input id="dashboard-query-search" class="form-control" type="search" maxlength="120"
               placeholder="{_ Search by title or resource ID _}" autocomplete="off">
        <div data-results data-prefix="{{ #queryresults }}" data-loading="{_ Searching… _}" aria-live="polite"></div>
        <small class="text-muted">{_ Panels follow changes to the query. Each person sees only the results they can access. _}</small>
    </div>
    <template id="dashboard-field-reset">
        <button type="button" class="btn btn-link btn-xs dashboard-reset">
            <span class="fa fa-undo" aria-hidden="true"></span>
        </button>
    </template>
    <ul class="list-group" id="dashboard-panels" data-reset="{_ Reset to _}"
        data-on="{% trans "On" msgctxt="checkbox state" %}"
        data-off="{% trans "Off" msgctxt="checkbox state" %}">
        {% for panel in editor.catalogue %}
            {% include "_admin_dashboard_panel_row.tpl" panel=panel %}
        {% endfor %}
    </ul>
    <div class="modal-footer modal-footer-sticky">
        {% if editor.shared %}
            {% button class="btn btn-default pull-left" text=_"Reset shared defaults"
                action={confirm text=_"Remove these shared settings and restore the inherited layout?"
                    ok=_"Reset shared defaults" postback={dashboard_reset scope=editor.scope} delegate=`mod_admin`} %}
        {% else %}
            {% button class="btn btn-default pull-left" text=_"Restore defaults"
                postback={dashboard_reset scope=editor.scope} delegate=`mod_admin` %}
        {% endif %}
        {% button class="btn btn-default" text=_"Cancel" action={dialog_close} %}
        <button type="submit" class="btn btn-primary">{% if editor.shared %}{_ Save shared defaults _}{% else %}{_ Save _}{% endif %}</button>
    </div>
</form>

{% lib "js/z.admin-dashboard.js" %}
{% javascript %}
    window.z_admin_dashboard(document.getElementById("dashboard-editor"));
{% endjavascript %}
{% else %}
    <p class="alert alert-warning">{_ You cannot customize this dashboard. _}</p>
    <div class="modal-footer">{% button class="btn btn-default" text=_"Close" action={dialog_close} %}</div>
{% endif %}
{% endwith %}
</div>
