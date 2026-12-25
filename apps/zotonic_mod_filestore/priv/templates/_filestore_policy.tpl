<div class="form-group">
    <div class="form-inline">
        <label class="checkbox">
            <input type="checkbox" value="1" class="checkbox" id="is_upload_enabled" name="is_upload_enabled"
                {% if stores.upload_enabled %}checked{% endif %} />
            {_ Upload new media files to the cloud file store _}
        </label>
    </div>
</div>
<div class="form-group">
    <div class="form-inline">
        <label class="checkbox">
            <input type="checkbox" value="1" class="checkbox" id="is_local_keep" name="is_local_keep"
                {% if m.filestore.is_local_keep %}checked{% endif %} />
            {_ Keep local files after upload to the cloud file store _}
        </label>
        <p class="help-block">{_ Enable this to let the filestore act as a backup of  your local media files. _}</p>
    </div>
</div>
<div class="form-group">
    <div class="form-inline">
        <label for="delete_interval" class="control-label">{_ Delete files from the cloud file store _}&nbsp;</label>
        {% with stores.delete_interval as value %}
             <select class="form-control input-sm" id="delete_interval" name="delete_interval">
                 <option value="0"{% if value == "0" %} selected{% endif %}>{_ No extra delay _}</option>
                 <option value="1 week"{% if value == "1 week" %} selected{% endif %}>{_ After 1 week _}</option>
                 <option value="1 month"{% if value == "1 month" %} selected{% endif %}>{_ After 1 month _}</option>
                 <option value="3 months"{% if value == "3 months" %} selected{% endif %}>{_ After 3 months _}</option>
                 <option value="false"{% if value == "false" %} selected{% endif %}>{_ Never _}</option>
             </select>
         {% endwith %}
         <p class="help-block">
            {_ To allow recovery of deleted pages, Zotonic keeps files for 5 weeks. _} {_ This extra deletion delay extends the period files can be recovered. _}
         </p>
    </div>
</div>
