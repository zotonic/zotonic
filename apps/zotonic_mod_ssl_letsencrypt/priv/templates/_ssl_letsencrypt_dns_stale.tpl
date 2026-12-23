<div class="alert alert-warning" role="alert">
    {% include "_admin_status_warning_icon.tpl" %}
    <strong>{_ Daily Let’s Encrypt DNS check overdue _}</strong>
    {{ route.zone|escape }} &mdash;
    {% if route.health.checked_at %}
        {_ Last completed check _} {{ route.health.checked_at|timesince }}.
    {% else %}
        {_ The first scheduled check has not completed. _}
    {% endif %}
    {_ Check the site log for interrupted or skipped checks. _}
</div>
