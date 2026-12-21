{% if not history.selected or history.unavailable %}
    <p class="alert alert-warning" role="alert">{_ The requested revision is unavailable. Select another revision. _}</p>
{% else %}
    {% include "_admin_backup_diff.tpl" a=history.selected %}
{% endif %}
