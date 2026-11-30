{% live template="_rsc_item.tpl" topic=id id=id catinclude is_page_block %}

<hr/>

<strong>{{ m.rsc.haspart.title }}</strong>

<div id="{{ #undo_message }}"></div>

{% include "_admin_edit_connection_list.tpl"
    id=id
    predicate=`haspart`
    button_label=button_label
    button_class=button_class
    dialog_title_add=dialog_title_add
    callback=callback
    action=action
    unlink_action=unlink_action
    undo_message_id=#undo_message
    list_id=list_id
    is_editable=id.is_editable
%}

<hr />
