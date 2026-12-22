{% if m.acl.use.mod_admin_config %}
    {% with m.admin_status.media_maintenance as maintenance %}
        {% if maintenance %}
            <dl class="dl-horizontal">
                <dt>{_ Media deduplication _}</dt>
                <dd>
                    {% include "_admin_status_media_maintenance_state.tpl" status=maintenance.migration %}
                </dd>
                <dt>{_ Stored previews _}</dt>
                <dd>
                    {% include "_admin_status_media_maintenance_state.tpl" status=maintenance.preview_check %}
                    {% with maintenance.preview_report as report %}
                        {% if report %}
                            <div>
                                <strong>{% if report.mode == `dry_run` %}{_ Dry run _}{% else %}{_ Repair _}{% endif %}</strong>
                                {% if report.state == `completed` %}{_ Completed _}{% elseif report.state == `stopped` %}{_ Stopped _}{% else %}{_ Updated _}{% endif %}
                                {{ report.updated|date:"Y-m-d H:i" }}
                            </div>
                            <div>
                                {_ Checked _} {{ report.checked|default:0 }} ·
                                {_ Valid _} {{ report.valid|default:0 }} ·
                                {_ Missing _} {{ report.missing|default:0 }} ·
                                {_ Invalid _} {{ report.invalid_image|default:0 }} ·
                                {_ Placeholders _} {{ report.placeholder|default:0 }} ·
                                {_ Skipped _} {{ report.skipped|default:0 }} ·
                                {% if report.mode == `repair` %}{_ Repaired _} {{ report.repaired|default:0 }} ·{% endif %}
                                {_ Failed _} {{ report.failed|default:0 }}
                            </div>
                        {% endif %}
                    {% endwith %}
                </dd>
                <dt>{_ Preview cleanup _}</dt>
                <dd>
                    {% include "_admin_status_media_maintenance_state.tpl" status=maintenance.previews %}
                </dd>
            </dl>
        {% else %}
            <p class="text-warning">{_ Media maintenance status is unavailable. _}</p>
        {% endif %}
    {% endwith %}
    <p class="help-block">{_ Media maintenance runs in the background. Waiting tasks resume automatically. Remote deletion follows the filestore retention policy. _}</p>
    {% wire type="interval" interval=5000 action={update target="admin-status-media-maintenance" template="_admin_status_media_maintenance.tpl"} %}
{% endif %}
