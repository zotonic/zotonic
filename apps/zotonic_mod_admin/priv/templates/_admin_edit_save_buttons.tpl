{% if id.is_editable %}
    {% button type="submit" id=save_id class="btn btn-primary" text=_"Save" title=_"Save this page." %}
    {% if id.page_url %}
        {% button type="submit" id=view_id class="btn btn-default" text=_"View" title=_"View the page." %}
    {% endif %}
{% elseif id.page_url %}
    {% button type="button" id=view_id class="btn btn-default" text=_"View" title=_"View the page." action={trigger_event name="admin-edit-view"} %}
{% endif %}
