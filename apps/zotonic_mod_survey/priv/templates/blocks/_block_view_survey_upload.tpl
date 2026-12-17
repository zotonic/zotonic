{% include "_survey_block_name_check.tpl" %}
{% if is_survey_answer_view %}
    <div class="form-group survey-upload">
        <label class="control-label">{{ blk.prompt }}</label>
        {% if blk.explanation %}
            <p class="help-block">{{ blk.explanation|linebreaksbr }}</p>
        {% endif %}
    </div>
{% else %}
    <div class="form-group survey-upload question-{{ nr }} {% if not blk.prompt %}noprompt{% endif %}">
        <label class="control-label">{{ blk.prompt }}</label>
        {% if blk.explanation %}
            <p class="help-block">{{ blk.explanation|linebreaksbr }}</p>
        {% endif %}
        <div>
        {% if blk.is_image %}
            <img id="{{ #preview }}" class="picture-preview" width="256" src="/lib/images/noun/photo-camera.png" />
            <input type="file"
                   class="picture-file do_filepreview form-control" name="{{ blk.name }}" id="{{ #upload }}"
                   data-filepreview='{ "preview": "{{ #preview }}" }'
                   accept=".jpg,.jpeg,.jfif,.png,.gif,.webp" />
        {% else %}
            <input class="form-control" type="file" name="{{ blk.name }}" id="{{ #upload }}"
                   accept=".jpg,.jpeg,.jfif,.png,.gif,.webp,.pdf,.txt,.csv" />
        {% endif %}
            <p class="help-block">
                {% if blk.is_image %}{_ JPEG, PNG, GIF or WebP _}
                {% else %}{_ JPEG, PNG, GIF, WebP, PDF, plain text or CSV _}{% endif %}
            </p>
        </div>
    </div>

    {% if blk.is_required %}
        {% validate id=#upload name=blk.name type={presence} %}
    {% endif %}
{% endif %}
