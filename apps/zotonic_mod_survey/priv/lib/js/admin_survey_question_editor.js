/**
 * Support functions for the survey questions editor
 */

function ZSurveyEditor() {
	var self = this;
	$('#admin-survey-questions').on('click', 'a', function(e) { self.action(e); });


	this.set_page_sorters($(".pages"));

	$('#modal-question [data-block-type]').on('click', function() {
		$('#modal-question').modal('hide');
		const type = $(this).attr('data-block-type');
		if (self._pick_here) self.question_add_here(type);
		else self.question_add_select(type);
	});

	this._unique_id = 1;
	this.tab_urls();
	this.drawer();
}

// The drawer on the left with the question types (see _admin_survey_question_editor.tpl).
// Drag a type into the survey outline or between the question cards: a blue line shows where
// the question goes. A click or Enter adds it under the selected question, or at the end of
// the last page.
ZSurveyEditor.prototype.drawer = function() {
	var self = this;
	var drawer = document.getElementById('survey-drawer');
	if (!drawer) return;
	var tab = document.getElementById('survey-drawer-tab');
	var panel = document.getElementById('survey-drawer-panel');
	var line = document.getElementById('survey-drawer-drop');
	var list = drawer.querySelector('.survey-drawer-list');
	var dragType = null;
	var target = null;

	// The types and their texts come from the question types dialog, with its groups.
	$('#modal-question .survey-block-group').each(function() {
		var group = document.createElement('section');
		group.className = 'survey-drawer-group';
		var title = document.createElement('h4');
		title.textContent = $(this).find('h4').text();
		group.append(title);
		$(this).find('[data-block-type]').each(function() {
			var item = document.createElement('div');
			item.className = 'survey-drawer-item';
			item.draggable = true;
			item.tabIndex = 0;
			item.setAttribute('role', 'button');
			item.dataset.blockType = this.getAttribute('data-block-type');
			var name = document.createElement('span');
			name.className = 'survey-drawer-name';
			name.textContent = $(this).find('strong').text();
			var desc = document.createElement('span');
			desc.className = 'survey-drawer-desc';
			desc.textContent = $(this).find('span').first().text();
			item.append(name, desc);
			group.append(item);
		});
		list.append(group);
	});

	var page = drawer.closest('.admin-container');
	var isOpen = false;
	var moving = null;     // The running animations.
	var movingTimer;

	// The + in the outline, or in the bar of the folded outline.
	function plusButtons() {
		return Array.from(document.querySelectorAll('#admin-survey-questions .survey-add-questions, #admin-survey-questions .survey-rail-add'));
	}
	function visiblePlus() {
		return plusButtons().find(function(b) { return b.getClientRects().length > 0; });
	}
	function plusRect() {
		var plus = visiblePlus();
		return plus ? plus.getBoundingClientRect() : null;
	}
	// While it moves the panel is a popover: above the page, so it doesn't slide along with it.
	function lift(up) {
		if (!panel.showPopover) return;
		if (up) {
			panel.popover = 'manual';
			panel.showPopover();
		} else {
			panel.removeAttribute('popover');
		}
	}
	function finish() {
		clearTimeout(movingTimer);
		if (!moving) return;
		var done = moving;
		moving = null;
		panel.hidden = !isOpen;
		done.forEach(function(a) { a.cancel(); });
		lift(false);
	}
	// The timer is for a background tab, where animations stand still.
	function finishLater() {
		clearTimeout(movingTimer);
		movingTimer = setTimeout(finish, 1500);
	}
	// The blue + grows into the blue title bar while the page moves aside. Then the title bar moves
	// up and the question types open below it. Closing is the reverse.
	function move() {
		if (moving) {
			moving.forEach(function(a) { a.reverse(); });
			finishLater();
			return;
		}
		// While it moves the page has the layout of the open panel, with room for it on the left.
		// Laying out a long survey for every frame is too slow, so the page only slides.
		var narrow = window.innerWidth <= 900;
		if (!isOpen && narrow) panel.hidden = true;
		// Where the + is with the panel closed. On a narrow screen the header wraps differently then.
		var plus = isOpen || narrow ? plusRect() : null;
		panel.hidden = false;
		var pageStyle = page ? getComputedStyle(page) : null;
		var shift = page ? (parseFloat(pageStyle.marginLeft) || 0) - (parseFloat(pageStyle.marginRight) || 0) : 0;
		var box = panel.getBoundingClientRect();
		var button = visiblePlus();
		if (!isOpen && !narrow && button) {
			var rect = button.getBoundingClientRect();
			plus = new DOMRect(rect.left - shift, rect.top, rect.width, rect.height);
		}
		var head = panel.querySelector('.survey-drawer-head');
		var headHeight = head.offsetHeight;
		// Without a + in view, the title bar comes from the left edge at the top.
		var barTop = 0;
		var from = 'inset(0px ' + box.width + 'px ' + (box.height - headHeight) + 'px 0px round 0px)';
		if (plus && plus.top >= box.top && plus.bottom <= box.bottom) {
			var left = plus.left - box.left;
			barTop = Math.max(0, plus.top + plus.height / 2 - box.top - headHeight / 2);
			from = 'inset(' + (plus.top - box.top) + 'px ' + (box.width - left - plus.width) + 'px '
				+ (box.bottom - plus.bottom) + 'px ' + left + 'px round ' + plus.height / 2 + 'px)';
		}
		var bar = 'inset(' + barTop + 'px 0px ' + (box.height - barTop - headHeight) + 'px 0px round 0px)';
		var options = {duration: 550, fill: 'both', direction: isOpen ? 'normal' : 'reverse'};
		var easing = 'ease-in-out';
		var middle = 0.45;
		moving = [panel.animate([
			{clipPath: from, easing: easing},
			{clipPath: bar, offset: middle, easing: easing},
			// Outside the right edge is the shadow.
			{clipPath: 'inset(0px -12px 0px 0px round 0px)'}
		], options)];
		Array.from(panel.children).forEach(function(child) {
			moving.push(child.animate([
				{transform: 'translateY(' + barTop + 'px)'},
				{transform: 'translateY(' + barTop + 'px)', offset: middle, easing: easing},
				{transform: 'none'}
			], options));
		});
		// The title and the X appear when the bar has room for them.
		Array.from(head.children).forEach(function(child) {
			moving.push(child.animate([{opacity: 0}, {opacity: 0, offset: 0.25}, {opacity: 1, offset: middle}, {opacity: 1}], options));
		});
		if (shift) {
			moving.push(page.animate([
				{transform: 'translateX(' + -shift + 'px)', easing: easing},
				{transform: 'none', offset: middle},
				{transform: 'none'}
			], options));
		}
		lift(true);
		moving[0].onfinish = finish;
		finishLater();
	}
	function setOpen(open, animate) {
		if (open === isOpen) return;
		isOpen = open;
		tab.hidden = open;
		[tab].concat(plusButtons()).forEach(function(b) { b.setAttribute('aria-expanded', String(open)); });
		try { localStorage.setItem('survey-drawer-open', open ? '1' : ''); } catch (e) {}
		if (animate && panel.animate && !window.matchMedia('(prefers-reduced-motion: reduce)').matches) {
			move();
		} else {
			finish();
			panel.hidden = !open;
		}
	}
	tab.addEventListener('click', function() { setOpen(true, true); });
	document.getElementById('survey-drawer-close').addEventListener('click', function() {
		setOpen(false, true);
		visiblePlus()?.focus({preventScroll: true});
	});
	try { if (localStorage.getItem('survey-drawer-open') === '1') setOpen(true); } catch (e) {}

	// The question touched last: clicked or focused in the questions, or picked in the outline.
	var lastTouched = null;
	function touch(e) {
		var t = e.target;
		if (!t.closest) return;
		var row = t.closest('#admin-survey-questions .survey-outline-question-row');
		var block = row ? $(row).data('survey-node') : t.closest('#admin-survey-questions ol.pages li.block');
		if (block && block.matches && block.matches('li.block')) lastTouched = block;
	}
	document.addEventListener('pointerdown', touch, true);
	document.addEventListener('focusin', touch, true);

	var reduceMotion = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
	// The new question grows into view with a short yellow highlight.
	function arrive(added) {
		added.classList.remove('survey-block-arrive');
		void added.offsetWidth;
		added.classList.add('survey-block-arrive');
		added.addEventListener('animationend', function done(ev) {
			if (ev.target !== added || ev.animationName !== 'survey-block-arrive-flash') return;
			added.classList.remove('survey-block-arrive');
			added.removeEventListener('animationend', done);
		});
	}
	// First a space opens with a dotted line around it; then a card with the type's name flies
	// from the drawer item into that space, and the question grows in.
	function fly(from, added) {
		if (!from || reduceMotion || !from.getBoundingClientRect || !from.offsetParent) { arrive(added); return; }
		added.classList.add('survey-block-slot');
		setTimeout(function() { flyIn(from, added); }, 380);
	}
	function flyIn(from, added) {
		var a = from.getBoundingClientRect();
		var b = added.getBoundingClientRect();
		var to = { left: b.left, top: b.top, width: b.width, height: b.height };
		var ghost = document.createElement('div');
		ghost.className = 'survey-fly-ghost';
		ghost.textContent = (from.querySelector('.survey-drawer-name') || from).textContent.trim();
		ghost.style.left = a.left + 'px';
		ghost.style.top = a.top + 'px';
		ghost.style.width = a.width + 'px';
		ghost.style.height = a.height + 'px';
		document.body.appendChild(ghost);
		var anim = ghost.animate([
			{ left: a.left + 'px', top: a.top + 'px', width: a.width + 'px', height: a.height + 'px', opacity: 1 },
			{ left: to.left + 'px', top: to.top + 'px', width: to.width + 'px', height: to.height + 'px', opacity: 0.85 }
		], { duration: 550, easing: 'cubic-bezier(.3,.7,.3,1)' });
		anim.onfinish = anim.oncancel = function() {
			ghost.remove();
			added.classList.remove('survey-block-slot');
			arrive(added);
		};
	}

	// Add a question of this type: 'above' or 'below' a question, or 'append' to a page.
	function add(type, where, node, from) {
		self._event_target = node;
		self._event_where = where;
		self.question_add_select(type);
		var added = document.getElementById('zsurvey' + (self._unique_id - 1));
		if (added) {
			lastTouched = added;
			window.z_survey_editor_tools?.setQuestionPageExpanded(added.closest('.page'), true);
			added.scrollIntoView({ block: 'center', behavior: 'instant' });
			fly(from, added);
		}
	}
	function addHere(type, from) {
		var current = lastTouched && lastTouched.isConnected && lastTouched.offsetParent ? lastTouched : null;
		current = current || document.querySelector('#admin-survey-questions .block.survey-current');
		if (current) {
			add(type, 'below', current, from);
		} else {
			var lists = document.querySelectorAll('#admin-survey-questions .pages > .page .question-list');
			if (lists.length) add(type, 'append', lists[lists.length - 1], from);
		}
	}

	this.question_add_here = addHere;

	function outline() { return document.querySelector('#admin-survey-questions .survey-outline'); }
	// Where a drop goes, from the pointer position over the outline.
	function findTarget(y) {
		var nav = outline();
		var rows = nav.querySelectorAll('.survey-outline-question-row');
		for (var i = 0; i < rows.length; i++) {
			var r = rows[i].getBoundingClientRect();
			if (y >= r.top && y <= r.bottom) {
				var node = $(rows[i]).data('survey-node');
				var before = y < r.top + r.height / 2;
				return { where: before ? 'above' : 'below', node: node, y: before ? r.top : r.bottom, r: r };
			}
		}
		// Over a page header or an empty page: at the end of that page.
		var pages = nav.querySelectorAll('.survey-outline-page');
		for (var j = 0; j < pages.length; j++) {
			var p = pages[j].getBoundingClientRect();
			if (y >= p.top && y <= p.bottom) {
				var qlist = $(pages[j]).find('.survey-outline-questions').data('survey-node');
				var last = pages[j].querySelector('.survey-outline-questions') || pages[j];
				var lr = last.getBoundingClientRect();
				return qlist ? { where: 'append', node: qlist, y: lr.bottom, r: p } : null;
			}
		}
		return null;
	}
	function showLine(t) {
		if (!t) { line.hidden = true; return; }
		line.style.left = t.r.left + 'px';
		line.style.width = t.r.width + 'px';
		line.style.top = (t.y - 2) + 'px';
		line.hidden = false;
	}
	function overOutline(e) {
		var nav = outline();
		return nav && nav.contains(e.target);
	}
	function mainPages() { return document.querySelector('#admin-survey-questions ol.pages'); }
	function overMain(e) {
		var pages = mainPages();
		return pages && pages.contains(e.target);
	}
	// Where a drop goes between the question cards: above the first card whose middle is below
	// the pointer, or at the end of the page.
	function findMainTarget(y) {
		var pages = mainPages();
		if (!pages) return null;
		var page = Array.prototype.find.call(pages.children, function(p) {
			var r = p.getBoundingClientRect();
			return p.offsetParent && y >= r.top && y <= r.bottom;
		});
		var qlist = page && page.querySelector('.question-list');
		if (!qlist) return null;
		var lr = qlist.getBoundingClientRect();
		var blocks = Array.prototype.filter.call(qlist.children, function(b) {
			return b.matches('.block') && b.offsetParent;
		});
		for (var i = 0; i < blocks.length; i++) {
			var r = blocks[i].getBoundingClientRect();
			if (y < r.top + r.height / 2) {
				return { where: 'above', node: blocks[i], y: r.top - 5, r: lr };
			}
		}
		var last = blocks[blocks.length - 1];
		var bottom = last ? last.getBoundingClientRect().bottom + 5 : lr.top;
		if (!qlist.offsetParent) bottom = page.querySelector('.survey-page-header, .page-header')?.getBoundingClientRect().bottom || page.getBoundingClientRect().top;
		return { where: 'append', node: qlist, y: bottom, r: qlist.offsetParent ? lr : page.getBoundingClientRect() };
	}

	list.querySelectorAll('.survey-drawer-item').forEach(function(item) {
		item.addEventListener('click', function() { addHere(item.dataset.blockType, item); });
		item.addEventListener('keydown', function(e) {
			if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); addHere(item.dataset.blockType, item); }
		});
		item.addEventListener('dragstart', function(e) {
			dragType = item.dataset.blockType;
			item.classList.add('is-lifted');
			e.dataTransfer.effectAllowed = 'copy';
			try { e.dataTransfer.setData('text/plain', dragType); } catch (err) {}
		});
		item.addEventListener('dragend', function() {
			item.classList.remove('is-lifted');
			dragType = null;
			target = null;
			line.hidden = true;
		});
	});
	document.addEventListener('dragover', function(e) {
		if (!dragType) return;
		if (overOutline(e)) target = findTarget(e.clientY);
		else if (overMain(e)) target = findMainTarget(e.clientY);
		else { line.hidden = true; target = null; return; }
		if (target) {
			e.preventDefault();
			e.dataTransfer.dropEffect = 'copy';
		}
		showLine(target);
	});
	document.addEventListener('drop', function(e) {
		if (!dragType || !(overOutline(e) || overMain(e))) return;
		e.preventDefault();
		var t = target || (overOutline(e) ? findTarget(e.clientY) : findMainTarget(e.clientY));
		var type = dragType;
		line.hidden = true;
		if (t) {
			add(type, t.where, t.node);
			var dropped = document.getElementById('zsurvey' + (self._unique_id - 1));
			if (dropped) arrive(dropped);
		}
	});
};

// Each survey tab has its own URL: #description, #settings, #questions, #results.
ZSurveyEditor.prototype.tab_urls = function() {
	var $tabs = $('a[data-tab-hash]');
	if (!$tabs.length) return;
	function show_from_hash() {
		var hash = window.location.hash.replace(/^#/, '');
		var $tab = $tabs.filter(function() { return $(this).attr('data-tab-hash') === hash; });
		if ($tab.length && !$tab.parent().hasClass('active')) {
			$tab.tab('show');
		}
	}
	$tabs.on('shown.bs.tab', function() {
		var hash = '#' + $(this).attr('data-tab-hash');
		if (window.location.hash !== hash) {
			history.replaceState(history.state, '', hash);
		}
	});
	$(window).on('hashchange', show_from_hash);
	show_from_hash();
};

ZSurveyEditor.prototype.action = function(e) {
	switch ($(e.target).attr('href'))
	{
		case '#page-above':
			this.page_new(e, 'above');
			e.preventDefault();
			break;
		case '#page-below':
			this.page_new(e, 'below');
			e.preventDefault();
			break;
		case '#page-append':
			this.page_new(e, 'append');
			e.preventDefault();
			break;
		case '#page-delete':
			this.page_delete($(e.target).closest(".page").attr('id'));
			e.preventDefault();
			break;
		case '#question-up':
		case '#question-down':
			e.preventDefault();
		    e.stopPropagation();
		    let $block = $(e.target).closest('.block');
		    const node = $block[0];
		    const move = {node, parent: node.parentElement, next: node.nextElementSibling, previous: node.previousElementSibling};
		    let top = $block.offset().top;
		    const scroller = window.z_survey_editor_tools?.scrollContainer
		        || node.closest('#editcol-wrapper') || window;
		    z_editor_save($block);
		    z_editor_remove($block);
		    if ($(e.target).attr('href') == '#question-down') {
			    if ($block.next('.block').length == 0) {
				// Last of page, move to top of next page
			    	let page = $(e.target).closest('.page').next('.page');
			    	if (page.length > 0) {
			    		page.find(".question-list").prepend($block);
			    	}
			    } else {
				    $block.next('.block').after($block);
				}
			} else {
			    if ($block.prev('.block').length == 0) {
			    	// First of page, move to bottom of previous page
			    	let page = $(e.target).closest('.page').prev('.page');
			    	if (page.length > 0) {
			    		page.find(".question-list").append($block);
			    	}
			    } else {
				    $block.prev('.block').before($block);
				}
			}
		    z_editor_add($block);
		    if (node.parentElement !== move.parent || node.nextElementSibling !== move.next) {
			$block.trigger('survey:reordered', [move]);
		    }
		    $block.closest('form').trigger('change');
		    $block.effect("highlight", {}, 1000)
		    	.find(".widget").effect("highlight", {}, 1000);
		    let delta = $block.offset().top - top;
		    scroller.scrollBy({ top: delta, behavior: scroller === window ? 'smooth' : 'instant' });
			break;
		case '#question-above':
			this.question_new(e, 'above');
			e.preventDefault();
			break;
		case '#question-below':
			this.question_new(e, 'below');
			e.preventDefault();
			break;
		case '#question-append':
			this.question_new(e, 'append');
			e.preventDefault();
			break;
		case '#question-prepend':
			this.question_new(e, 'prepend');
			e.preventDefault();
			break;
		case '#question-delete':
			this.question_delete($(e.target).closest(".block").attr('id'));
			e.preventDefault();
			break;
		case '#question-copy':
			this.question_copy($(e.target).closest(".block"));
			e.preventDefault();
			break;
		case '#jump-add':
			this.jump_new(e);
			e.preventDefault();
			break;
		case '#jump-delete':
			this.jump_delete($(e.target).closest(".page-jump").attr('id'));
			e.preventDefault();
			break;
		case '#jump-go':
			this.jump_go($(e.target).closest(".page-jump"));
			e.preventDefault();
			break;
		case '#page-preview':
		case '#question-preview':
			// Collect args
			// Send to server
			// Server puts args in session, loads iframe.
			// Server opens iframe
			e.preventDefault();
			break;
		default:
			break;
	}
};


ZSurveyEditor.prototype.question_new = function(e, where) {
    window.z_survey_editor_tools?.setQuestionPageExpanded($(e.target).closest('.page')[0], true);
	this._event_target = e.target;
	this._event_where = where;
	this._pick_here = false;
	$('#modal-question').modal();
	e.preventDefault();
};

// The + on a phone: the chosen type goes below the selected question, as with the panel.
ZSurveyEditor.prototype.question_pick = function() {
	this._pick_here = true;
	$('#modal-question').modal();
};

ZSurveyEditor.prototype.question_add_select = function(block) {
	var id = this.unique_id();
	var q = $('#question-template > ul > li')
				.clone()
				.attr('id', id);
	$(".nosubmit", q).removeClass('nosubmit');
	q.addClass('survey-type-' + block);
	$("label.block-type", q).text(block.split("_").pop());
	$("input.block-type", q).val(block);
	switch (this._event_where) {
		case 'above':
			q.insertBefore($(this._event_target).closest(".block"));
			break;
		case 'below':
			q.insertAfter($(this._event_target).closest(".block"));
			break;
		case 'append':
			$(this._event_target)
				.closest('li.page')
				.find('.question-list')
				.append(q);
			break;
		case 'prepend':
			$(this._event_target)
				.closest('li.page')
				.find('.question-list')
				.prepend(q);
			break;
		default:
			break;
	}
    var langs = '';
    
    $('input[name=language]:checked').each(function() { langs += ',' + $(this).val(); });

	z_event("insert-block", {
			element: id,
			block: block,
			language: langs,
            edit_language: $('.language-tabs .active').attr('lang')
	});
	window.z_survey_editor_tools?.offerAddUndo(q[0]);
};

// Copy a question: the server renders the copy from the question's current form
// values, directly after the original, with _01 (or the next free number) after the name.
ZSurveyEditor.prototype.question_copy = function($block) {
	z_editor_save($block);
	var fields = [];
	$block.find(':input[name^="blocks[]."]').each(function() {
		if (this.disabled) return;
		if ((this.type === 'checkbox' || this.type === 'radio') && !this.checked) return;
		var value = $(this).val();
		if (Array.isArray(value)) {
			var name = this.name;
			value.forEach(function(v) { fields.push([name, v]); });
		} else {
			fields.push([this.name, value === null || value === undefined ? '' : value]);
		}
	});
	var names = $('input.block-name').map(function() { return $(this).val(); }).get();
	var base = ($block.find('input.block-name').val() || '').replace(/_\d+$/, '');
	var n = 1;
	var copy_name;
	do {
		copy_name = base + '_' + (n < 10 ? '0' : '') + n;
		n++;
	} while (names.indexOf(copy_name) !== -1);
	fields.forEach(function(f) { if (f[0] === 'blocks[].name') f[1] = copy_name; });

	var block = $block.find('input.block-type').val();
	var id = this.unique_id();
	var q = $('#question-template > ul > li')
				.clone()
				.attr('id', id)
				.addClass('survey-type-' + block);
	$(".nosubmit", q).removeClass('nosubmit');
	$("input.block-type", q).val(block);
	q.insertAfter($block);

	var langs = '';
	$('input[name=language]:checked').each(function() { langs += ',' + $(this).val(); });
	z_event("insert-block", {
		element: id,
		block: block,
		fields: JSON.stringify(fields),
		language: langs,
		edit_language: $('.language-tabs .active').attr('lang')
	});
};

// Deletions are reversible through the shared undo banner.
ZSurveyEditor.prototype.delete_item = function(id) {
    const node = document.getElementById(id);
    if (!node) return;
    if (window.z_survey_editor_tools) {
        // Keep the item visible until any reference warning has been confirmed.
        window.z_survey_editor_tools.deleteItem(node);
    } else {
        $(node).fadeOut('fast', function() {
            z_editor_remove($(this));
            this.remove();
        });
    }
};

ZSurveyEditor.prototype.question_delete = function(id) {
	this.delete_item(id);
};

ZSurveyEditor.prototype.page_new = function(e, where) {
	var id = this.unique_id();
	var p = $('#page-template > ul > li')
				.clone()
				.attr('id', id);
	$(".nosubmit", p).removeClass('nosubmit');

	switch (where) {
		case 'above':
			p.insertBefore($(e.target).closest(".page"));
			break;
		case 'below':
			p.insertAfter($(e.target).closest(".page"));
			break;
		case 'append':
			$('.pages').append(p);
			break;
		default:
			break;
	}
	this.set_page_sorters(p);
};

ZSurveyEditor.prototype.set_page_sorters = function(p) {
	$(".jump-list", p).sortable({
		helper: 'clone',
		handle: '.drag-handle',
		revert: 'invalid',
		connectWith: ".jump-list",
		axis: 'y',
		start: function(event, ui) {
			const node = ui.item[0];
			ui.item.data('survey-move', {node, parent: node.parentElement,
				next: ui.item.nextAll('.page-jump').first()[0] || null,
				previous: ui.item.prevAll('.page-jump').first()[0] || null});
		},
		stop: function(event, ui) {
			const move = ui.item.data('survey-move');
			ui.item.removeData('survey-move');
			if (move && (move.node.parentElement !== move.parent || (ui.item.nextAll('.page-jump').first()[0] || null) !== move.next)) {
				ui.item.trigger('survey:reordered', [move]);
				ui.item.closest('form').trigger('z:editorChange');
			}
		}
	});
};

ZSurveyEditor.prototype.page_delete = function(id) {
	this.delete_item(id);
};

ZSurveyEditor.prototype.jump_new = function(e) {
	var id = this.unique_id();
	var g = $('#jump-template > ul > li')
				.clone()
				.attr('id', id);
	$("input.jump-condition", g)
		.attr('name', 'jump-condition-'+id)
		.attr('id', 'jump-condition-'+id)
		.removeClass('nosubmit');
	$("input.jump-target", g)
		.attr('name', 'jump-target-'+id)
		.attr('id', 'jump-target-'+id)
		.removeClass('nosubmit');
    $(".page-jump-condition > label", g).attr('for', 'jump-condition-'+id);
    $(".page-jump-destination > label", g).attr('for', 'jump-target-'+id);
	$(e.target)
		.closest('.jumps')
		.children('.jump-list')
		.append(g);
};

ZSurveyEditor.prototype.jump_delete = function(id) {
	this.delete_item(id);
};

ZSurveyEditor.prototype.jump_go = function($jump) {
	var $target_input = $(".jump-target", $jump);
	if (window.z_survey_editor_tools) {
		window.z_survey_editor_tools.goTarget($target_input[0]);
		return;
	}
	var target_name = $target_input.val();
	var $target = $('input.block-name').filter(function() { return $(this).val() == target_name; });

	if ($target.length) {
		$('html, body').animate({ scrollTop: Math.max(0, $target.offset().top-100) }, 500);
	} else {
		$target_input
			.stop()
			.css("background-color", "#f88")
			.animate({backgroundColor: "white"}, 500);
	}
};

ZSurveyEditor.prototype.unique_id = function() {
	return "zsurvey" + this._unique_id++;
};
