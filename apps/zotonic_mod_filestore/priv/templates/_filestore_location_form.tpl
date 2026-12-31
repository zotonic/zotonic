{% wire id=#locationform
        type="submit"
        postback={filestore_location name=location.name}
        delegate=`filestore_admin`
%}
<form id="{{ #locationform }}" method="post" action="postback" autocomplete="off">
    <div class="form-group">
        <label for="{{ #locationname }}" class="control-label">{_ Name _}</label>
        <input id="{{ #locationname }}" class="form-control" name="name" required maxlength="48"
               autocomplete="off" data-1p-ignore="true" data-lpignore="true" data-bwignore="true" data-form-type="other"
               pattern="^[a-z][a-z0-9_\-]*$" value="{{ location.name|escape }}" {% if location %}readonly{% endif %}>
        {% if not location %}
            <p class="help-block">{_ Start with a lowercase letter. Use lowercase letters, digits, hyphens and underscores. The names legacy and local are reserved. _}</p>
        {% endif %}
    </div>
    <div class="form-group">
        <label for="{{ #baseurl }}" class="control-label">{_ Base URL _}</label>
        <input id="{{ #baseurl }}" type="url" name="url" class="form-control" value="{{ location.url|escape }}"
               placeholder="https://bucket.example.com/media" required {% if location %}readonly{% endif %}>
        <p class="help-block">{_ Use https for S3, webdavs for WebDAV or ftps for FTP. To change the URL, add another location. _}</p>
    </div>
    <div class="form-group">
        <label for="{{ #region }}" class="control-label">{_ S3 region (optional) _}</label>
        <input class="form-control" id="{{ #region }}" name="region" value="{{ location.region|escape }}">
    </div>
    <div class="form-group">
        <label for="{{ #accesskey }}" class="control-label">{_ Access key or username _}</label>
        <input class="form-control" id="{{ #accesskey }}" name="key"
               autocomplete="off" data-1p-ignore="true" data-lpignore="true" data-bwignore="true" data-form-type="other"
               value="{{ credentials.key|escape }}"
               required>
    </div>
    <div class="form-group">
        <label for="{{ #password }}" class="control-label">{_ Secret or password _}</label>
        <div class="input-group">
            <input type="password" class="form-control" id="{{ #password }}" name="secret"
                   autocomplete="off" data-1p-ignore="true" data-lpignore="true" data-bwignore="true" data-form-type="other"
                   value="{{ credentials.secret|escape }}"
                   required>
            {% include "_password_visibility.tpl" target_id=#password %}
        </div>
    </div>

    <div class="form-group">
        <label class="checkbox-inline"><input type="checkbox" name="read" value="1" {% if not location or location.read %}checked{% endif %}> {_ Read _}</label>
        <label class="checkbox-inline"><input type="checkbox" name="upload" value="1" {% if location.upload %}checked{% endif %}> {_ Upload _}</label>
        <label class="checkbox-inline"><input type="checkbox" name="delete" value="1" {% if location.delete %}checked{% endif %}> {_ Delete _}</label>
    </div>

    <div class="{% if location %}form-group form-actions{% else %}modal-footer{% endif %}">
        {% if not location %}
            {% button text=_"Test connection"
                      class="btn btn-default pull-left"
                      disabled=m.filestore.is_read_only
                      action={confirm
                          level="top"
                          title=_"Test connection"
                          text=_"Use the entered credentials to upload, read and delete a temporary file, regardless of the selected permissions? Nothing will be saved. If the provider refuses deletion, the file may remain."
                          ok=_"Run test"
                          action={postback
                              postback=`filestore_test_connection`
                              delegate=`filestore_admin`
                              qarg=#baseurl qarg=#region qarg=#accesskey qarg=#password
                          }
                      }
            %}
            {% button text=_"Cancel" class="btn btn-default" action={dialog_close} %}
        {% endif %}
        <button type="submit" class="btn btn-primary">{_ Save location _}</button>
        {% if location %}
            {% include "_filestore_test_location.tpl" name=location.name %}
            {% button text=_"Remove location"
                      class="btn btn-danger pull-right"
                      action={confirm
                          text=_"Remove these credentials? Remote files will stay in place."
                          is_danger
                          postback={filestore_remove name=location.name}
                          delegate=`filestore_admin`
                      }
            %}
        {% endif %}
    </div>
</form>
