{# For editors: a small pen to the right of a question. In the editor's side panel it shows the
   question in the editor; elsewhere it opens the editor at the question. #}
{% if id.is_editable and blk.name and blk.type /= "survey_hidden" %}
    <a class="survey-edit-block" href="{% url admin_edit_rsc id=id %}?edit_block={{ blk.name|urlencode }}#questions"
       data-block-name="{{ blk.name|escape }}" title="{_ Edit question _}" aria-label="{% trans "Edit question: {name}" name=blk.name|escape %}">
        <svg viewBox="0 0 24 24" width="14" height="14" aria-hidden="true" focusable="false">
            <path d="M4 20h4L18.5 9.5a2.1 2.1 0 0 0-4-4L4 16v4z M13.5 6.5l4 4" fill="none" stroke="currentColor"
                  stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/>
        </svg>
    </a>
{% endif %}
