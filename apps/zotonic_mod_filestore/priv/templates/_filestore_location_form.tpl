{% wire id=#locationform type="submit" postback=`filestore_location` delegate=`filestore_admin` %}
<form id="{{ #locationform }}" method="post" action="postback" autocomplete="off">
    {% if location %}<input type="hidden" name="edit" value="1">{% endif %}
    <div class="form-group">
        <label for="{{ #locationname }}">{_ Name _}</label>
        <input id="{{ #locationname }}" class="form-control" name="name" required maxlength="48"
               autocomplete="off" data-1p-ignore="true" data-lpignore="true" data-bwignore="true" data-form-type="other"
               pattern="[a-z][a-z0-9_\-]*" value="{{ location.name|escape }}" {% if location %}readonly{% endif %}>
        {% if not location %}<p class="help-block">{_ Start with a lowercase letter. Use lowercase letters, digits, hyphens and underscores. The names legacy and local are reserved. _}</p>{% endif %}
    </div>
    <div class="form-group">
        <label for="{{ #baseurl }}">{_ Base URL _}</label>
        <input id="{{ #baseurl }}" type="url" name="url" class="form-control" value="{{ location.url|escape }}"
               placeholder="https://bucket.s3.amazonaws.com/media" required {% if location %}readonly{% endif %}>
        <p class="help-block">{_ Use https for S3, webdavs for WebDAV or ftps for FTP. To change the URL, add another location. _}</p>
    </div>
    <div class="form-group">
        <label for="{{ #region }}">{_ S3 region (optional) _}</label>
        <input class="form-control" id="{{ #region }}" name="region" value="{{ location.region|escape }}">
    </div>
    <div class="form-group">
        <label for="{{ #accesskey }}">{_ Access key or username _}</label>
        <input class="form-control" id="{{ #accesskey }}" name="key"
               autocomplete="off" data-1p-ignore="true" data-lpignore="true" data-bwignore="true" data-form-type="other"
               {% if not location %}required{% endif %}>
    </div>
    <div class="form-group">
        <label for="{{ #password }}">{_ Secret or password _}</label>
        <input type="password" class="form-control" id="{{ #password }}" name="secret"
               autocomplete="off" data-1p-ignore="true" data-lpignore="true" data-bwignore="true" data-form-type="other"
               {% if not location %}required{% endif %}>
        {% if location %}<p class="help-block">{_ Leave either credential blank to keep its current value. _}</p>{% endif %}
    </div>
    <div class="form-group">
        <label class="checkbox-inline"><input type="checkbox" name="read" value="1" {% if not location or location.read %}checked{% endif %}> {_ Read _}</label>
        <label class="checkbox-inline"><input type="checkbox" name="upload" value="1" {% if location.upload %}checked{% endif %}> {_ Upload _}</label>
        <label class="checkbox-inline"><input type="checkbox" name="delete" value="1" {% if location.delete %}checked{% endif %}> {_ Delete _}</label>
    </div>
    <div class="form-group">
        <button type="submit" class="btn btn-primary">{_ Save location _}</button>
    </div>
</form>
