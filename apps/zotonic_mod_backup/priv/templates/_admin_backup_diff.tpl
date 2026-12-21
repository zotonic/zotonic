{# The restore target always follows the timeline selection, independent of comparison order. #}
<div class="revision-heading">
    <div>
        <h2>{{ a.created|date:_"j M Y, H:i" }}</h2>
        <div class="text-muted">
            {_ Revision _} {{ a.version }} · {{ a.user_id.title|default:a.user_name|default:_"Unknown"|escape_check }}
            {% if a.current %} · {_ Current _}{% endif %}
        </div>
    </div>
    {% if a.id %}
        {% if id.exists %}
            {% button text=[_"Restore revision", " ", a.version|to_binary, "…"] class="btn btn-default revision-restore"
                action={dialog_open title=_"Restore an earlier revision"
                    template="_dialog_backup_revert_confirm.tpl" rsc_id=id rev_id=a.id}
            %}
        {% else %}
            {% button text=_"Restore page…" class="btn btn-primary"
                action={dialog_open title=_"Restore deleted page"
                    template="_dialog_backup_revert_confirm.tpl" rsc_id=id rev_id=a.id}
            %}
        {% endif %}
    {% endif %}
</div>
{% if history.others %}
    <div class="revision-modes">
        <a href="{% url admin_backup_revision id=id revision=a.key compare=history.compare.key view="changes" %}" {% if not history.snapshot %}aria-current="page"{% endif %}>{_ Changes _}</a>
        <a href="{% url admin_backup_revision id=id revision=a.key compare=history.compare.key view="saved" %}" {% if history.snapshot %}aria-current="page"{% endif %}>{_ Saved page _}</a>
        {% if not history.snapshot %}
            <label>{_ Compare with _}
                <select class="form-control" data-revision-url>
                    {% for rev in history.others %}
                        <option value="{% url admin_backup_revision id=id revision=a.key compare=rev.key view="changes" %}" {% if rev.key == history.compare.key %}selected{% endif %}>
                            {% include "_admin_revision_option.tpl" %}
                        </option>
                    {% endfor %}
                </select>
            </label>
        {% endif %}
    </div>
{% else %}
    <p class="text-muted">{_ This is the only available revision. _}</p>
{% endif %}
{% if not history.snapshot %}
    <div class="revision-pair revision-columns">
        <div><strong>{_ Before _}</strong> · {{ history.older.created|date:_"j M Y, H:i" }} · v{{ history.older.version }}</div>
        <div><strong>{_ After _}</strong> · {{ history.newer.created|date:_"j M Y, H:i" }} · v{{ history.newer.version }}{% if history.newer.current %} · {_ Current _}{% endif %}</div>
    </div>
{% endif %}
{% for group in history.groups %}
    <details class="revision-group" {% if group.kind != `details` or forloop.first %}open{% endif %}>
        <summary>
            {% if group.kind == `block` %}
                {_ Block _} {{ group.new_index|default:group.old_index }} · {{ group.type|escape }}
                {% if group.name %}<span class="revision-block-name">{{ group.name|escape_check }}</span>{% endif %}
                {% if not history.snapshot %}
                    {% if group.moved %}<small>{% trans "Moved from {from} to {to}" from=group.old_index to=group.new_index %}</small>
                    {% elseif not group.old_index %}<small>{_ Added _}</small>
                    {% elseif not group.new_index %}<small>{_ Removed _}</small>{% endif %}
                {% endif %}
            {% elseif group.kind == `content` %}{_ Page content _}
            {% else %}{_ Details _} ({{ group.rows|length }}){% endif %}
        </summary>
        {% for row in group.rows %}
            <div class="revision-field">
                <strong>{{ row.label|escape }}</strong>
                {% if row.language %} · {{ m.translation.english_name[row.language]|default:row.language|escape }}{% endif %}
                {% if row.markup %} · {_ Markup _}{% endif %}
            </div>
            {% if history.snapshot %}
                <div class="revision-text" dir="auto">{{ row.new|escape }}</div>
            {% else %}
                <div class="revision-pair" data-word-diff>
                    <div><small>{_ Before _} · v{{ history.older.version }}</small><div class="revision-text" dir="auto">{{ row.old|escape }}</div></div>
                    <div><small>{_ After _} · v{{ history.newer.version }}</small><div class="revision-text" dir="auto">{{ row.new|escape }}</div></div>
                </div>
            {% endif %}
        {% endfor %}
    </details>
{% endfor %}
{% if history.edges %}
    <details open class="revision-group">
        <summary>{_ Connections _} ({{ history.edges|length }})</summary>
        {% for edge in history.edges %}
            <div class="revision-edge">
                {% if edge.outgoing %}→ {_ Outgoing _}{% else %}← {_ Incoming _}{% endif %}
                · {{ edge.predicate.title|default:edge.predicate|escape_check }} ·
                {% if edge.added %}<ins>{_ Added _} · {{ edge.resource.title|default:edge.resource|escape_check }}</ins>
                {% else %}<del>{_ Removed _} · {{ edge.resource.title|default:edge.resource|escape_check }}</del>{% endif %}
            </div>
        {% endfor %}
    </details>
{% elseif not history.groups %}
    <p class="revision-empty">{_ No differences found. _}</p>
{% endif %}
