{% with is_new|if:element_id:#s as element_id %}

{% if not is_new %}
	<li class="block survey-type-{{ blk.type|default:block_type }}" id="{{ #s }}">
{% endif %}


    <!-- New block entry -->
	<input type="hidden" name="blocks[]." value="">
	<input type="hidden" class="block-type" name="blocks[].type" value="{{ blk.type|default:block_type }}" />

    <header class="survey-question-heading">
        {# The name sits in the top-left corner; its label is for screen readers only. #}
        <div class="survey-question-name">
            <label for="block-{{ #s }}-name" class="sr-only">{_ Question name _}</label>
            <input name="blocks[].name" id="block-{{ #s }}-name" type="text"
                   class="form-control block-name" placeholder="{_ name _}"
                   value="{{ blk.name|escape }}" autocomplete="off" data-1p-ignore="true" noautocomplete required>
        </div>
        <span class="survey-disabled-marker">{_ Disabled _}</span>
    </header>
    <div class="block-options">
        {% if blk.type == "header" or blk.type == "text" or blk.type == "page" %}
            {# The general header, text and page blocks, plus a survey options column with Hide from results. #}
            {% include ["blocks/_admin_survey_block_li_",blk.type,".tpl"]|join name=element_id blk=blk id=id is_new=is_new is_copy=is_copy %}
        {% else %}
            {% optional include ["blocks/_admin_edit_block_li_",blk.type,".tpl"]|join name=element_id blk=blk id=id is_new=is_new is_copy=is_copy %}
        {% endif %}
    </div>

	<div class="actions btn-group pull-right">
		{# The question type as a small tag, then round icon buttons: up, down and more. #}
		<span class="btn btn-default btn-sm survey-question-type">{{ blk.type|default:block_type|replace:"survey_":""|replace:"_":" "|escape }}</span>
		<a class="btn btn-default btn-sm question-up" href="#question-up" title="{_ Move question up _}">&uarr;</a>
		<a class="btn btn-default btn-sm question-down" href="#question-down" title="{_ Move question down _}">&darr;</a>
		<a class="btn btn-default btn-sm dropdown-toggle" data-toggle="dropdown" href="#" aria-label="{_ Question actions _}">
			<span class="survey-more-icon" aria-hidden="true">&#8942;</span>
		</a>
		<ul class="dropdown-menu" role="menu" >
			<li><a tabindex="-1" href="#question-below">{_ Add question after _}</a></li>
			<li><a tabindex="-1" href="#question-delete">{_ Delete question _}</a></li>
			<li><a tabindex="-1" href="#question-copy">{_ Copy question _}</a></li>
			{# Only while the side panel is open: show this question in the panel. #}
			<li class="survey-panel-goto-item"><a tabindex="-1" href="#question-panel">{_ Go to question in panel _}</a></li>
		</ul>
	</div>

	{% if is_new %}
	    {% javascript %}
	        $("#{{ element_id }}").effect('highlight');
	        setTimeout(function() {
	            z_editor_init();
	            z_admin_ensure_block_names();
	        }, 100);
	    {% endjavascript %}
	{% endif %}

{% if not is_new %}
	</li>
{% endif %}

{% endwith %}
