{% if in_sorter == 'category' %}
	{# Category - items can only appear once, strict handling #}
    {% wire name="admin-menu-select"
            action={
                dialog_open
                intent="select"
                template="_action_dialog_connect.tpl"
                title=_"Add category"
                callback="window.zMenuEditDone"
                category=`category`
                in_sorter=in_sorter
                tabs_enabled=["new"]
                center=0
                autoclose
                width="large"
            }
    %}
{% elseif is_hierarchy %}
	{# Hierarchy - items can only appear once #}
    {% wire name="admin-menu-select"
            action={
                dialog_open
                intent="select"
                template="_action_dialog_connect.tpl"
                title=_"Add item"
                callback="window.zMenuEditDone"
                category=cat_id
                tabs_enabled=["new", "find"]
                tab="new"
                nocatselect
                in_sorter=in_sorter
                center=0
                autoclose
                width="large"
            }
    %}
{% else %}
	{# Menu - items can appear multiple times #}
    {% wire name="admin-menu-select"
            action={dialog_open
                intent="select"
                template="_action_dialog_connect.tpl"
                catinclude
                id=tree_id
                title=_"Add menu item"
                callback="window.zMenuEditDone"
                category=cat_id
                in_sorter=in_sorter
                center=0
                autoclose
                width="large"
                is_zlink
            }
    %}
{% endif %}

{% if admin_menu_edit_action /= `none` %}
	{% wire
	    name="admin-menu-edit"
        action=admin_menu_edit_action|default:{
            dialog_edit_basics
            callback="window.zMenuEditDone"
        }
	%}
{% endif %}


{% javascript %}

window.menu_insert_queue = [];
window.menu_is_busy = false;


function menu_dequeue()
{
    if (!menu_is_busy && menu_insert_queue.length > 0) {
        let msg = menu_insert_queue.shift();
        let $menu_item;
        let parent_id = msg.payload.parent_id;
        let sub_id = msg.payload.sub_id;


        if (msg.payload.menu_item) {
            $menu_item = msg.payload.menu_item;
        } else {
            $menu_item = $('#{{ menu_id }} ul.tree-list li [data-page-id='+parent_id+']').closest(".menu-item");
        }

        switch (msg.cmd) {
            case "insert-below":
                let $sorter = $('#{{ in_sorter }}');
                let options = $sorter.data().uiMenuedit.options;

                window.zMenuNewItem = function(rsc_id, html) {
                    $submenu = $(">ul", $menu_item);
                    if ($submenu.length > 0) {
                        $submenu.append(html);
                    } else {
                        $menu_item.append("<ul>"+html+"</ul>");
                    }
                    $menu_item
                        .addClass("has-submenu")
                        .addClass("submenu-open");
                    $sorter.trigger('sortupdate');

                    menu_is_busy = false;
                    menu_dequeue();
                };

                menu_is_busy = true;
                z_transport("mod_menu", "ubf", {
                        cmd: "menu-item-render",
                        id: sub_id,
                        callback: "window.zMenuNewItem",
                        template: options.item_template || ""
                    });
                break;
            case "menu-edit-done":
                let where = msg.payload.where;
                let object_id = msg.payload.object_id;

                window.zMenuNewItem = function(rsc_id, html) {
                    if (where == 'top') {
                        msg.payload.sorter.prepend(html);
                    } else if (where == 'bottom') {
                        msg.payload.sorter.append(html);
                    } else if (where == 'before') {
                        $(html).insertBefore($menu_item);
                    } else if (where == 'below') {
                        $submenu = $(">ul", $menu_item);
                        if ($submenu.length > 0) {
                            $submenu.append(html);
                        } else {
                            $menu_item.append("<ul>"+html+"</ul>");
                        }
                        msg.payload.menu_item
                            .addClass("has-submenu")
                            .addClass("submenu-open");
                    } else if (where == 'after') {
                        $(html).insertAfter($menu_item);
                    }
                    msg.payload.sorter.trigger('sortupdate');
                    cotonic.broker.publish("menu/insert", {
                        menu_id: '{{ menu_id }}',
                        id: rsc_id
                    });

                    menu_is_busy = false;
                    menu_dequeue();
                };

                {% if is_hierarchy or in_sorter == 'category' %}
                    var $duplicate = msg.payload.sorter.find('[data-page-id='+object_id+']');
                    if ($duplicate.length > 0) {
                        z_dialog_alert({text: "{_ This item is already in the hierarchy. Every item can only occur once. _}"});
                        $duplicate.fadeTo(500, 0.5, function() { $duplicate.fadeTo(500, 1); });
                        return;
                    }
                {% endif %}

                menu_is_busy = true;
                z_transport("mod_menu", "ubf", {
                        cmd: "menu-item-render",
                        id: object_id,
                        callback: "window.zMenuNewItem",
                        template: msg.payload.options.item_template || ""
                    });

                break;
            default:
                console.log("Unknown menu queue command", msg);
                break;
        }
    }
}


cotonic.ready.then(
    function() {
    	let sortupdater = undefined;

    	cotonic.broker.subscribe("bridge/origin/model/rsc/event/+id/delete", function(args, bindings) {
            const id = parseInt(bindings.id);
    		const elts = $('#{{ menu_id }} [data-page-id='+bindings.id+']').closest('li.menu-item');
    		if (elts.length) {
    			elts.remove();
    			if (sortupdater) {
    				clearTimeout(sortupdater);
    			}
    			sortupdater = setTimeout(function() {
    				$('#{{ in_sorter }}').trigger('sortupdate');
    			}, 150);
    		}
    	});

        cotonic.broker.subscribe("menu/edit", function(msg, bindings) {
            z_event("admin-menu-edit", { id: msg.payload.id, tree_id: {{ tree_id|default:"undefined" }} });
        });

        cotonic.broker.subscribe("menu/edit/insert-below", function(msg, bindings) {
            const m = {
                cmd: "insert-below",
                payload: msg.payload
            }
            menu_insert_queue.push(m);
            menu_dequeue();
        });
    });

$('#{{ menu_id }}').on('click', '.menu-edit', function(e) {
	const id = $(this).closest('[data-page-id]').data('page-id');
	window.zMenuEditDone = function(id, title) {
		$(".title-"+id+" .menu-label").html(title);
	};
	z_event("admin-menu-edit", { id: id, tree_id: {{ tree_id|default:"undefined" }} });
	e.preventDefault();
});

$('#{{ menu_id }}').on('click', '.menu-toggle', function(e) {
	e.stopImmediatePropagation();
	$(this).closest('li').toggleClass('submenu-open');
});

$('#{{ menu_id }}').on('click', '.dropdown-menu a', function(e) {
	let $a = $(e.currentTarget);
	let where = $a.data('where');
	let $menu_item = $a.closest('li.menu-item');
	let $sorter = $('#{{ in_sorter }}');
	let $menuedit = $a.closest(".do_menuedit");
    let options = $sorter.data().uiMenuedit.options;

	if ($menuedit.length === 0) {
		$menuedit = $(".do_menuedit", $a.closest("div"));
	}
	if ($menuedit.length === 0) {
		$menuedit = $(".do_menuedit", $a.closest(".widget"));
	}

	if (where == 'remove') {
        let page_id = $menu_item.find('[data-page-id]').data('page-id');

		{% if is_hierarchy or in_sorter == 'category' %}
			z_transport('mod_menu', 'ubf', {
				cmd: "delete",
				id: page_id
			});
		{% else %}
            const self = this;
            let title = html_escape($menu_item.find(".menu-label:not(.color-danger, .text-danger):first").text().trim());
            if (!title) {
                title = html_escape($menu_item.find(".title:first").text().trim());
            }
            if (!title) {
                title = '{_ <em>Untitled</em> _}';
            }
            const page_ids = [...new Set(
                $menu_item.find('[data-page-id]').map(function() {
                    return $(this).data('page-id');
                }).get()
            )];
            const removal_text = {
                remove_only: "",
                recover_menu: "<br><br>{_ You can undo this change by restoring a previous revision. _}",
                delete_dependent: "<br><br>{_ Dependent pages may also be deleted. _} <b>{_ THIS CAN NOT BE UNDONE! _}</b>",
                recover_dependent: "<br><br>{_ Dependent pages may also be deleted. _} {_ You can undo this change by restoring a previous revision. _} {_ Deleted dependent pages can be recovered from the deleted pages overview. _}"
            };

            cotonic.broker
                .call("bridge/origin/model/menu/get/removal_status", page_ids)
                .then((m) => {
                    const status = m.payload.result;
                    if (!Object.prototype.hasOwnProperty.call(removal_text, status)) {
                        throw new Error("Could not determine menu removal status");
                    }
                    z_dialog_confirm({
                        text: "{{ _"Are you sure you want to remove <b>{title}</b> and all indented items below it?"|escapejs }}"
                            .replace("{title}", () => title)
                            + removal_text[status],
                        ok: "{_ Remove _}",
                        on_confirm: function() {
                            $(self).closest('li.menu-item').fadeOut(500, function() {
                                $(this).remove();
                                $sorter.trigger('sortupdate');
                            });
                        },
                        is_danger: true
                    });
                })
                .catch(() => {
                    z_growl_add("{_ Could not check the selected items. Please try again. _}", false, "error");
                });
		{% endif %}
	} else if (where == 'copy') {
		z_transport("mod_menu", "ubf", {
			cmd: "copy",
			id: $menu_item.children('[data-page-id]').data('page-id'),
            template: options.item_template || ""
		});
	} else {
		window.zMenuEditDone = function(v) {
            let m = {
                cmd: "menu-edit-done",
                payload: {
                    where: where,
                    object_id: v.object_id,
                    sorter: $sorter,
                    menuedit: $menuedit,
                    menu_item: $menu_item,
                    options: options
                }
            }
            menu_insert_queue.push(m);
            menu_dequeue();
		};
		z_event("admin-menu-select", {tab: "{{ connect_tab|default:"find" }}"});
	}
	e.preventDefault();
});

window.zMenuInsertAfter = function(after_id, html) {
	const $menu_item = $('#{{ menu_id }} div[data-page-id='+after_id+']').closest('li.menu-item');
	$html = $(html);
	$html.insertAfter($menu_item);
	$('#{{ in_sorter }}').trigger('sortupdate');
    cotonic.broker.publish("menu/insert", {
        menu_id: '{{ menu_id }}',
        id: $html.children('div').data('page-id')
    });
}

{% endjavascript %}
