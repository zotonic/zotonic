{% extends "admin_base.tpl" %}

{% block title %}{_ Revisions for _} {{ m.backup_revision.title[id]|escape_check }}{% endblock %}

{% block bodyclass %}admin-revisions-page{% endblock %}

{% block head_extra %}
    {% lib "css/admin-revisions.css" %}
{% endblock %}

{% block content %}
{% if not m.backup_revision.can_view[id] %}
    <div class="alert alert-warning" role="alert">{_ You are not allowed to see the revisions. _}</div>
{% else %}
    <div class="admin-revisions">
        <header class="revision-header">
            {% if id.exists %}
                <a href="{% url admin_edit_rsc id=id %}" title="{_ Back to the edit page _}" aria-label="{_ Back to the edit page _}"><span class="fa fa-arrow-left" aria-hidden="true"></span></a>
                <span>{{ id.category_id.title }}</span>
            {% else %}
                <a href="{% url admin_backup_deleted %}" title="{_ Deleted pages _}" aria-label="{_ Deleted pages _}"><span class="fa fa-arrow-left" aria-hidden="true"></span></a>
                <strong class="text-danger">{_ Deleted _}</strong>
            {% endif %}
            <span>#{{ id }}</span>
            {% with m.backup_revision.title[id]|default:_"Untitled" as title %}
                <h2 title="{{ title|escape_check }}">{{ title|escape_check }}</h2>
            {% endwith %}
        </header>
        {% if history.selected %}
            <div class="revision-layout">
                <aside>
                    <h3><span class="fa fa-history" aria-hidden="true"></span> {_ Revisions _}</h3>
                    <select class="form-control revision-picker" aria-label="{_ Select a revision _}" data-revision-url>
                        {% for rev in history.list %}
                            <option value="{% url admin_backup_revision id=id revision=rev.key view=q.view %}" {% if rev.key == history.selected.key %}selected{% endif %}>
                                {% include "_admin_revision_option.tpl" %}
                            </option>
                        {% endfor %}
                    </select>
                    <nav aria-label="{_ Revisions _}">
                        {% for rev in history.list %}
                            {% if rev.day %}<div class="revision-day">{{ rev.created|date:_"j M Y" }}</div>{% endif %}
                            <a href="{% url admin_backup_revision id=id revision=rev.key view=q.view %}" {% if rev.key == history.selected.key %}aria-current="page"{% endif %}>
                                <time>{{ rev.created|date:"H:i" }}</time>
                                <span>{{ rev.user_id.title|default:rev.user_name|default:_"Unknown"|escape_check }}</span>
                                <small>{% if rev.current %}{_ Current _}{% else %}v{{ rev.version }}{% endif %}</small>
                            </a>
                        {% endfor %}
                    </nav>
                    <details class="revision-retention">
                        <summary>{_ Retention _}</summary>
                        <p>{% trans "Revisions are kept for {n} months." n=m.backup_revision.retention_months %}</p>
                        <p>{% trans "Revisions of active users are kept for {n} days." n=m.backup_revision.user_retention_days %}</p>
                        <p>{% trans "Revisions of deleted users are kept for {n} days." n=m.backup_revision.deleted_user_retention_days %}</p>
                    </details>
                </aside>
                <section id="page-diff">
                    {% if history.unavailable %}
                        <p class="alert alert-warning" role="alert">{_ The requested revision is unavailable. Select another revision. _}</p>
                    {% else %}
                        {% include "_admin_backup_diff.tpl" a=history.selected %}
                    {% endif %}
                </section>
            </div>
        {% else %}
            <p class="alert alert-info">{_ No saved revisions are available. _}</p>
        {% endif %}
    </div>
{% endif %}
{% endblock %}

{% block footer %}{% endblock %}

{% block js_extra %}
    {% lib "js/admin-revisions.js" %}
{% endblock %}
