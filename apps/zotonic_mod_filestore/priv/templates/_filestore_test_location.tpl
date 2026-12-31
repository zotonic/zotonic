{% if m.filestore.is_read_only %}
    <button type="button"
            class="btn btn-default"
            disabled
            title="{_ Testing is disabled while the file store is read-only. _}">{_ Test location _}</button>
{% else %}
    {% button text=_"Test location"
              class="btn btn-default"
              title=_"Upload, read and delete a temporary file using the saved settings."
              postback={filestore_test_location name=name}
              delegate=`filestore_admin` %}
{% endif %}
