{% with m.backup_revision.recent[id] as revisions %}
    {% if revisions %}
        <section class="edit-revisions">
            <h4>{_ Recent revisions _}</h4>
            {% for rev in revisions %}
                <a href="{% url admin_backup_revision id=id revision=rev.id %}" target="_blank" rel="noopener"
                   title="{_ Compare with the current version _}">
                    <time>{{ rev.created|date:_"j M Y, H:i" }}</time>
                    <span>{{ rev.user_id.title|default:rev.user_name|escape }}</span>
                </a>
            {% endfor %}
            <a class="edit-revisions-all" href="{% url admin_backup_revision id=id %}" target="_blank" rel="noopener">
                {_ All revisions _} <i class="fa fa-external-link" aria-hidden="true"></i>
            </a>
        </section>
    {% endif %}
{% endwith %}
