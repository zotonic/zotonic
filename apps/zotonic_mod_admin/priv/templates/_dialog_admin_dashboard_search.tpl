{% wire id=#form type="submit" postback={dashboard_search_save filters=filters as_query=as_query} delegate=`mod_admin` %}
<form id="{{ #form }}" method="post" action="postback">
    <div class="form-group">
        <label for="{{ #title }}">{% trans "Search name" msgctxt="saved search" %}</label>
        <input id="{{ #title }}" class="form-control" name="search_title" maxlength="80" required autofocus>
        <p class="help-block">
            {% if as_query %}
                {_ Create an unpublished admin query with the current filters and sort order. You can review it in the editor before publishing. _}
            {% else %}
                {_ Only you can see this panel. It shows the first five pages matching your current filters and sort order. _}
            {% endif %}
        </p>
    </div>
    <div class="modal-footer">
        {% button class="btn btn-default" text=_"Cancel" action={dialog_close} %}
        <button type="submit" class="btn btn-primary">
            {% if as_query %}{_ Save as admin query _}{% else %}{_ Add to dashboard _}{% endif %}
        </button>
    </div>
</form>
