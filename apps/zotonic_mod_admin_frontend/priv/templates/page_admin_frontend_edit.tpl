{% extends "base_frontend_edit.tpl" %}

{% block title %}{_ Edit _}{% if id %}: {{ id.title|default:"-" }}{% elseif tree_id %}: {{ tree_id.title|default:"-" }}{% endif %}{% endblock%}

{% block html_head_extra %}
    {# Load Bootstrap and its compatibility layer before the admin overrides. #}
    {% lib "css/admin-bootstrap5.min.css" %}
	{% lib
			"css/zp-menuedit.css"
			"css/z.icons.css"
			"css/zotonic-admin.css"
			"css/z.modal.css"
			"css/z.bridge.css"
			"css/admin-frontend.css"
            "font-awesome/css/font-awesome.css"
            "css/image-edit.css"
	%}
{% endblock %}

{% block content_area %}
    {% include "_admin_edit_preview.tpl" %}
	{% with tree_id|default:(id|menu_rsc) as tree_id %}
	{% with `none` as admin_menu_edit_action %}
	<div class="row">
		{% with m.rsc[tree_id].id as tree_id %}
			{% if tree_id and tree_id.is_visible %}
				<div class="col-lg-4 col-md-4" id="menu-editor" data-rsc-id="{{ tree_id }}">
					{% block above_menu %}{% endblock%}
			        {% catinclude "_admin_menu_menu_view.tpl" tree_id connect_tab="new" cat_id=m.rsc.text.id admin_menu_edit_action=admin_menu_edit_action %}
					{% block below_menu %}{% endblock%}
				</div>
				<div class="col-lg-8 col-md-8" id="editcol-wrapper">
                    <div id="editcol">
				{% block editcol %}
					{% if id %}
						<p><img src="/lib/images/spinner.gif" width="16" /> {_ Loading ... _}</p>
					{% else %}
						{% include "_admin_frontend_nopage.tpl" tree_id=tree_id %}
					{% endif %}
				{% endblock %}
                    </div>
				</div>
			{% elseif id %}
				<div class="col-lg-12 col-md-12" id="editcol-wrapper">
                    <div id="editcol">
					<p><img src="/lib/images/spinner.gif" width="16" /> {_ Loading ... _}</p>
                    </div>
				</div>
			{% endif %}

            {% include "_admin_edit_js.tpl" %}
            {% javascript %}
            	cotonic.ready.then( function() {
	                cotonic.broker.publish("$promised/menu/edit-default", { id: {{ id|default:"undefined" }} });
	            });
            {% endjavascript %}

		{% endwith %}
	</div>
	{% endwith %}
	{% endwith %}
{% endblock %}

{% block navbar %}
{# The buttons in the navbar click/sync with hidden counter parts in the resource edit form #}
<nav class="navbar navbar-fixed-top">
	<div class="container">
	<div class="container">
		<div class="row">
			{% if tree_id %}
				<div class="col-lg-4 col-md-4">
					{% block close_button %}
						{% if id.is_temporary %}
							<a href="{% url mx_resource_cleanup id=id %}" class="btn btn-default">{_ Close _}</a>
						{% else %}
							<a href="{{ id.page_url }}" class="btn btn-default">{_ Close _}</a>
						{% endif %}
					{% endblock %}
				</div>
				<div class="col-lg-8 col-md-8" id="save-buttons" style="display:none">
			{% else %}
				<div class="col-lg-12 col-md-12" id="save-buttons" style="display:none">
			{% endif %}
				<span class="navbar-brand visible-lg visible-md">{_ This page _}</span>

				{% button class="btn btn-primary" text=_"Save" title=_"Save this page."
						  action={script script="$('#save_stay').click();"}
				 %}

				{% button id="save_view_nav" class="btn btn-default" text=_"View" title=_"View the page."
						  action={script script="$('#save_view').click();"}
				 %}

                {% include "_admin_edit_preview_button.tpl" %}
	    	</div>
		</div>
	</div>
	</div>
</nav>
{% endblock %}

{% block _js_include_extra %}
    {% include "_admin_undo.tpl" %}
    {% include "_admin_frontend_menu.tpl" %}
	{% lib
    	"js/modules/jquery.hotkeys.js"
	    "js/modules/z.adminwidget.js"
	    "js/modules/z.tooltip.js"
	    "js/modules/z.feedback.js"
	    "js/modules/z.formreplace.js"
	    "js/modules/z.datepicker.js"
	    "js/modules/z.menuedit.js"
	    "js/modules/z.formdirty.js"
	    "js/modules/jquery.shorten.js"
	    "js/modules/jquery.timepicker.min.js"

	    "js/apps/admin-common.js"
        "js/admin-undo.js"
        "js/admin-edit-language-scroll.js"
	    "js/modules/admin-frontend.js"
	%}
	{% lib
	    "js/jquery.ui.nestedSortable.js"
	%}
	{% all include "_admin_lib_js.tpl" %}

	{% include "_admin_frontend_editor.tpl"
			  is_editor_include
			  overrides_tpl="_admin_frontend_tinymce_overrides_js.tpl"
	%}

	{% optional include "_fileuploader_worker.tpl" %}
	{% optional include "_fileuploader_admin.tpl" %}

	{% javascript %}
		window.z_translations = window.z_translations || {};
        window.z_translations["Files are still uploading. Leave this editor and hide the upload progress?"]
            = "{{ _"Files are still uploading. Leave this editor and hide the upload progress?"|escapejs }}";
	    window.z_translations["Yes, discard changes"] = "{_ Yes, discard changes _}";
	    window.z_translations["There are unsaved changes. Are you sure you want to leave without saving?"]
	    	= "{_ There are unsaved changes. Are you sure you want to leave without saving? _}";
	{% endjavascript %}
{% endblock %}
