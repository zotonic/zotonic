{% wire id=#form type="submit" postback={restore id=id} delegate=`controller_admin_backup` %}
{# Send the backup as multipart. The media uploader applies unrelated media ACLs. #}
<form id="{{ #form }}" method="POST" action="postback" class="form z_cookie_form" enctype="multipart/form-data">
	<p>{_ Select a JSON backup. _} {_ Maximum size _} {{ m.backup.resource_limit|filesizeformat }}</p>

    <div class="form-group">
		<input class="form-control" id="{{ #upload }}" name="file" type="file" accept=".json" />
		{% validate id=#upload name="file" type={presence} %}
	</div>

	<p class="alert alert-warning"><strong>{_ Warning! _}</strong> {_ This will overwrite your page with the contents of the backup file. _}</p>

    <div class="modal-footer">
		{% button class="btn btn-default" action={dialog_close} text=_"Cancel" tag="a" %}
		<button class="btn btn-primary" type="submit">{_ Restore backup _}</button>
    </div>
</form>
