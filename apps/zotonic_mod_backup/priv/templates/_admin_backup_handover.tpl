{% if transfer.role == "destination" and m.acl.is_admin and m.acl.use.mod_backup %}
    {% if transfer.phase == "ready" or transfer.phase == "completing" %}
        <p>{_ Check mail routing before activating this site. Pending messages from both sites can be delivered after completion. Keep the source reachable until handover succeeds. It will remain read-only. _}</p>
        {% button class="btn btn-primary" text=_"Complete move" postback={handover action=`complete`} delegate=`controller_admin_backup` %}
    {% endif %}
    {% if transfer.phase == "ready" or transfer.phase == "restore_failed" or transfer.phase == "interrupted" or transfer.phase == "cancelling" %}
        <p>{_ Cancelling leaves pending mail on the source, resumes the source and keeps the destination offline until an operator verifies its data. _}</p>
        {% button class="btn btn-danger" text=_"Cancel move" postback={handover action=`cancel`} delegate=`controller_admin_backup` %}
    {% endif %}
{% endif %}
