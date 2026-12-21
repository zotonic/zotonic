{% with m.backup_revision.restore_options[rev_id] as restore %}
{% if restore %}
{% wire id="revertconfirm"
        type="submit"
        postback={revert rsc_id=rsc_id rev_id=rev_id}
        delegate=`controller_admin_backup_revision`
%}
<form class="form" id="revertconfirm" action="postback">
    <p><strong>{{ m.backup_revision.title[rsc_id]|escape_check|default:_"Untitled" }}</strong> · #{{ rsc_id }}</p>
    <p>{_ Revision _} {{ restore.version }} · {{ restore.created|date:_"j M Y, H:i" }}</p>
    {% if rsc_id.exists %}
        <p>{_ This replaces the current page with the selected revision. Earlier revisions remain in the history. _}</p>
        {% with restore.changes as changes %}
            {% if changes.content or changes.blocks or changes.details %}
                <p><strong>{_ Changes to the current page _}</strong><br>
                    {% if changes.content %}{{ changes.content|join:", "|escape }}<br>{% endif %}
                    {% if changes.blocks %}{_ Blocks _} ({{ changes.blocks }})<br>{% endif %}
                    {% if changes.details %}{_ Details _} ({{ changes.details }}){% endif %}
                </p>
            {% endif %}
        {% endwith %}
    {% else %}
        <p class="help-block">
            {% if restore.is_content_group_required %}
                {_ Recovering a deleted page requires permission to create pages in the selected category and content group. _}
            {% else %}
                {_ Recovering a deleted page requires permission to create pages in the selected category. _}
            {% endif %}
        </p>
    {% endif %}

    {% include "_backup_restore_media_check.tpl" media=restore.media page_exists=rsc_id.exists %}

    {% if restore.category_id.is_missing or (restore.is_content_group_required and restore.content_group_id.is_missing) %}
        <div class="alert alert-warning">
            {% if restore.is_content_group_required %}
                {_ The original category or content group no longer exists. Confirm the suggested replacement or select another one. _}
            {% else %}
                {_ The original category no longer exists. Confirm the suggested replacement or select another one. _}
            {% endif %}
        </div>
    {% endif %}
    <div class="form-group">
        <label for="restore-category">{_ Category _}</label>
        <p class="help-block">{_ Original _}: {{ restore.category_id.title|default:restore.category_id.name|escape }} ({{ restore.category_id.id|escape }})</p>
        <select id="restore-category" name="category_id" class="form-control" required>
            <option value="">{_ Select a category _}</option>
            {% for cat in m.category.tree_flat %}
                <option value="{{ cat.id }}" {% if cat.id == restore.category_id.suggested_id %}selected{% endif %}>{{ cat.indent }}{{ cat.id.title }}</option>
            {% endfor %}
        </select>
    </div>
    {% if restore.is_content_group_required %}
    <div class="form-group">
        <label for="restore-content-group">{_ Content group _}</label>
        <p class="help-block">{_ Original _}: {{ restore.content_group_id.title|default:restore.content_group_id.name|escape }} ({{ restore.content_group_id.id|escape }})</p>
        <select id="restore-content-group" name="content_group_id" class="form-control" required>
            <option value="">{_ Select a content group _}</option>
            {% for cg in m.search.query::%{ cat: ["content_group", "acl_collaboration_group"], pagelen: 1000, sort: "pivot_title" } %}
                <option value="{{ cg }}" {% if cg == restore.content_group_id.suggested_id %}selected{% endif %}>{{ cg.title }}</option>
            {% endfor %}
        </select>
    </div>
    {% endif %}

    <p>
        <strong>{_ Connections to restore _}</strong><br>
        {% if rsc_id.exists %}{_ Leave a direction unchecked to keep its current connections. _}{% endif %}
    </p>

    <div class="form-group">
        <label class="checkbox">
            <input type="checkbox" checked name="outgoing_edges">
            {_ Recover outgoing connections to other pages _}
        </label>
        <label class="checkbox">
            <input type="checkbox" checked name="incoming_edges">
            {_ Recover incoming connections from other pages _}
        </label>
        <label class="checkbox">
            <input type="checkbox" checked name="dependent">
            {_ Restore deleted <em>dependent</em> pages that were referred by this page _}
        </label>
    </div>

    <p class="help-block">
        <span class="glyphicon glyphicon-info-sign"></span> {_ Media files can only be recovered if they are not yet deleted from the file storage. Zotonic will keep media for at least 5 weeks. _}
        {_ After the page has been restored, you will be redirected to the edit page. _}
    </p>

    <div class="modal-footer">
        {% button class="btn btn-default" action={dialog_close} text=_"Cancel" type="button" %}
        <button class="btn btn-primary" type="submit">{% if rsc_id.exists %}{_ Restore revision _} {{ restore.version }}{% else %}{_ Restore page _}{% endif %}</button>
    </div>
</form>

{% endif %}
{% endwith %}
