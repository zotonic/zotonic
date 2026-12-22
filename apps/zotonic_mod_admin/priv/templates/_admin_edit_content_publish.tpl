<div class="edit-masthead" role="group" aria-label="{_ Page editor _}">
    <div id="edit_admin_header">
        {% include "_admin_edit_header.tpl" %}
    </div>
    <button type="button" class="edit-compact-title" dir="auto" hidden
            data-untitled="{_ Untitled _}" data-saved-title="{{ id.title|default:id.short_title|escape }}"></button>
    <div class="edit-actions">
        {% include "_admin_edit_content_note.tpl" %}
        {% include "_admin_edit_save_buttons.tpl" save_id="save_stay" view_id="save_view" %}
        <div class="btn-group">
            <button type="button" class="btn btn-default dropdown-toggle" data-toggle="dropdown" aria-haspopup="true" aria-expanded="false" aria-label="{_ More actions _}">
                {_ More _} <span class="caret"></span>
            </button>
            <ul class="dropdown-menu dropdown-menu-right">
                {% if id.page_url as page_url %}
                    <li>
                        <a href="{{ page_url }}" target="_blank" rel="noopener" role="menuitem">
                            <span class="glyphicon glyphicon-new-window" aria-hidden="true"></span> {_ View page in new tab _}
                        </a>
                    </li>
                    <li role="separator" class="divider"></li>
                {% endif %}
                {% block more_actions %}
                    {% if m.acl.insert[id.category.name] %}
                        {% if id.is_editable %}
                            <li class="edit-duplicate-dirty">
                                {% button type="submit" id="save_duplicate" class="dropdown-item" text=_"Save and duplicate…" %}
                            </li>
                        {% endif %}
                        <li {% if id.is_editable %}class="edit-duplicate-clean"{% endif %}>
                            <a href="#duplicate" id="duplicate-rsc-action" role="menuitem" aria-label="{_ Make a duplicate of this page. _}">
                                <span class="glyphicon glyphicon-duplicate"></span> {_ Duplicate this page... _}
                            </a>
                            {% wire id="duplicate-rsc-action" action={dialog_duplicate_rsc id=id} %}
                        </li>
                    {% endif %}
                    {% if id.is_deletable and not id.is_protected and id /= 1 %}
                        <li role="separator" class="divider"></li>
                        <li>
                            <a href="#delete" id="delete-rsc-action" role="menuitem" aria-label="{_ Delete this page. _}">
                                <span class="glyphicon glyphicon-trash"></span> {_ Delete this page... _}
                            </a>
                        </li>
                        {% wire id="delete-rsc-action" action={dialog_delete_rsc id=id on_success={redirect back}} %}
                    {% endif %}
                {% endblock %}
                <li role="separator" class="divider"></li>
                <li class="dropdown-header">{_ View format (opens in a new tab) _}</li>
                {% with id.page_url as page_url %}
                    {% catinclude "_admin_view_types.tpl" id %}
                {% endwith %}
            </ul>
        </div>
        {% include "_admin_edit_preview_button.tpl" compact %}
    </div>
</div>

<div class="edit-toolbar">
    <div class="edit-views">
        <button type="button" data-edit-target="content" aria-controls="poststuff" aria-pressed="true">
            {_ Content _}
        </button>
        <button type="button" data-edit-target="connections" aria-controls="referrers connections" aria-pressed="false">
            {_ Connections _}
            {% if m.modules.active.mod_admin_predicate %}
                {% live element="span" template="_admin_edit_edge_counts.tpl" topic={object id=id} topic={subject id=id} id=id %}
            {% endif %}
        </button>
        <button type="button" data-edit-target="tools" aria-controls="tools" aria-pressed="false">
            <span class="fa fa-list" aria-hidden="true"></span> {_ Details _}
        </button>
        {% if m.modules.active.mod_admin_predicate %}
            <a class="edit-graph" href="{% url admin_edges_graph id=id %}" title="{_ View connection graph _}">
                <span class="fa fa-share-alt" aria-hidden="true"></span> {_ Graph _}
            </a>
        {% endif %}
    </div>
    <div class="edit-publishing">
        <button type="button" class="btn btn-link edit-date-jump" hidden></button>
        <button type="button" class="btn btn-link edit-publishing-control" data-edit-panel
                aria-expanded="false" aria-controls="edit-period" aria-labelledby="edit-period-label"
                {% if not id.is_a.meta %}aria-describedby="edit-period-summary" title="{_ Publication period _}"{% endif %}>
            <span id="edit-period-label" class="edit-status"
                  data-published="{_ Published _}" data-draft="{_ Unpublished _}" data-featured="{_ Featured _}"></span>
            {% if not id.is_a.meta %}
                <span id="edit-period-summary" data-period-summary
                      data-from="{_ From _}" data-until="{_ Until _}" data-empty="{_ No dates set _}"></span>
            {% endif %}
        </button>
        <button type="button" class="btn btn-link edit-publishing-control" data-edit-panel
                aria-expanded="false" aria-controls="edit-access"
                aria-labelledby="edit-access-label" aria-describedby="edit-access-summary">
            <span id="edit-access-label">
                {% live target="edit-access-label" template="_admin_edit_access_label.tpl" topic=id id=id %}
            </span>
            <span id="edit-access-summary" data-access-summary></span>
        </button>
        <div id="edit-period" class="edit-popover" hidden>
            <div class="edit-flags">
                <label>
                    <input type="checkbox" id="is_published" name="is_published" value="1" {% if id.is_published %}checked{% endif %} {% if not id.is_editable %}disabled{% endif %}>
                    {_ Published _}
                </label>
                <label>
                    <input type="checkbox" id="is_featured" name="is_featured" value="1" {% if id.is_featured %}checked{% endif %} {% if not id.is_editable %}disabled{% endif %}>
                    {_ Featured _}
                </label>
                <div class="edit-protection">
                    {% include "_admin_edit_protection.tpl" %}
                </div>
            </div>
            {% if not id.is_a.meta %}
                {% include "_admin_edit_content_pub_period.tpl" show_opened %}
                {# Opened with the pen after the time zone. #}
                <div id="edit-timezone" hidden>
                    {% optional include "_admin_edit_content_timezone.tpl" noheader %}
                </div>
            {% endif %}
        </div>
        <div id="edit-access" class="edit-popover" hidden>
            {% include "_admin_edit_content_acl.tpl" noheader toolbar %}
        </div>
    </div>
</div>
