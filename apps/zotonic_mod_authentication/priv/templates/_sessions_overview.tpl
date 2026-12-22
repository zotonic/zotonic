{% if session_user_id and (m.acl.is_admin or session_user_id == m.acl.user) %}
{% with m.authentication.hide_session_ip_addresses as hide_ip %}
<div class="row">
    <div class="col-md-12">
        <section class="widget">
            <h3 class="widget-header">{_ Active sessions in the last hour _}</h3>
            <div class="widget-content">
                <p class="help-block">
                    {_ Sessions that have been used by a browser in the last hour. _}<br>
                    {_ Note: sessions will appear here only when actively used by a browser tab, it’s recommended to keep this page open for a while. _}
                </p>

                <table id="active_sessions" class="table">
                    <thead>
                        <tr>
                            <th scope="col"></th>
                            <th scope="col">{_ Last seen _}</th>
                            {% if not hide_ip %}<th scope="col">{_ IP Address _}</th>{% endif %}
                            <th scope="col">{_ Browser info _}</th>
                        </tr>
                    </thead>

                    <tbody id="active_sessions_rows">
                    </tbody>
                </table>

                {% if is_self_service and session_user_id == m.acl.user %}
                    <p>
                        {% button class="btn btn-danger" text=_"Log out on all devices"
                            action={
                                dialog_open
                                title=_"Log out on all devices?"
                                template="_dialog_session_close.tpl"
                            }
                        %}
                    </p>

                    <p class="help-block">
                        {_ This logs you out of this site in every browser, including this one. _}
                        {_ Old sessions may still appear in the list for a while, but they no longer give access to your account. _}
                    </p>
                {% endif %}
            </div>
        </section>

        <section class="widget">
            <h3 class="widget-header">{_ Last known logins _}</h3>
            <div class="widget-content">
                <p class="help-block">
                    {% if is_self_service %}
                        {_ Below are the last known logins to your account. _}<br>
                    {% endif %}
                    {_ Note: these are periodically deleted. _}
                </p>

                <table id="known_logons" class="table">
                    <thead>
                        <tr>
                            <th scope="col">#</th>
                            <th scope="col">{_ Logon time _}</th>
                            {% if not hide_ip %}<th scope="col">{_ IP Address _}</th>{% endif %}
                            <th scope="col" width="60%">{_ Browser info _}</th>
                        </tr>
                    </thead>

                    <tbody>
                        {% for user_agent, ip_address, logon_time in m.identity[session_user_id].logon_history %}
                            <tr>
                                <td scope="row">{{ forloop.counter }}</td>
                                <td>
                                    {{ logon_time|date:_"Y-m-d" }}
                                    <span class="text-muted">{{ logon_time|date:_"H:i:s" }}</span>
                                </td>
                                {% if not hide_ip %}<td>{{ ip_address|escape }}</td>{% endif %}
                                <td class="text-muted">{{ user_agent|escape }}</td>
                            </tr>
                        {% empty %}
                            <tr>
                                <td scope="row">{_ No recent known logons _}</td>
                                {% if not hide_ip %}<td>-</td>{% endif %}
                                <td>-</td>
                                <td>-</td>
                            </tr>
                        {% endfor %}
                    </tbody>
                </table>
            </div>
        </section>
    </div>
</div>

{% javascript %}
const sessionRows = document.getElementById("active_sessions_rows");
const relativeTime = new Intl.RelativeTimeFormat(document.documentElement.lang || undefined, { numeric: "auto" });

function updateLastSeen(time) {
    const seconds = Math.max(0, Math.floor((Date.now() - Date.parse(time.dateTime)) / 1000));
    if (seconds < 60) {
        time.textContent = relativeTime.format(seconds < 10 ? 0 : -seconds, "second");
    } else if (seconds < 3600) {
        time.textContent = relativeTime.format(-Math.floor(seconds / 60), "minute");
    } else {
        time.textContent = relativeTime.format(-Math.floor(seconds / 3600), "hour");
    }
}

const sessionTimer = setInterval(() => {
    if (!sessionRows.isConnected) {
        clearInterval(sessionTimer);
        return;
    }
    sessionRows.querySelectorAll("time").forEach(updateLastSeen);
}, 10000);

cotonic.broker.subscribe("bridge/origin/user/{{ session_user_id|escapejs }}/sessions/+sessionId", function(msg, bindings) {
    cotonic.broker.call("model/sessionId/get").then((sessionMsg) => {
            const reported_session_id = bindings.sessionId;
            const this_session_id = sessionMsg.payload;
            let tr = document.getElementById("session-" + reported_session_id);
            if (tr) {
                tr.remove();
            }
            if (!msg.payload) {
                return;
            }

            const date = new Date(msg.payload.timestamp);
            tr = document.createElement("tr");
            tr.id = "session-" + reported_session_id;
            tr.setAttribute('timestamp', msg.payload.timestamp);

            let td = document.createElement("td");
            if (reported_session_id == this_session_id) {
                let span = document.createElement('span');
                span.className = 'glyphicon glyphicon-user';
                span.title = '{_ This is you _}';
                td.append(span);
            }
            tr.append(td);

            td = document.createElement("td");
            if (Number.isFinite(date.getTime())) {
                const time = document.createElement("time");
                time.dateTime = date.toISOString();
                time.title = date.toLocaleString();
                updateLastSeen(time);
                td.append(time);
            }
            tr.append(td);

            {% if not hide_ip %}
                td = document.createElement("td");
                td.textContent = msg.payload.ip_address ?? '';
                tr.append(td);
            {% endif %}

            td = document.createElement("td");
            td.className = 'text-muted';
            td.textContent = msg.payload.user_agent ?? '';
            tr.append(td);

            sessionRows.prepend(tr);

            // Sort table
            let rows = sessionRows.querySelectorAll("tr");
            let rowsArray = Array.from(rows);
            let sorted = rowsArray.sort(sorter);
            function sorter(a,b) {
                return b.getAttribute('timestamp').localeCompare(a.getAttribute("timestamp"));
            }
            sorted.forEach(e => document.querySelector("#active_sessions_rows").appendChild(e));
        });
});

{% if is_self_service %}
setTimeout(() => cotonic.broker.publish("model/auth/post/check"), 500);
{% endif %}
{% endjavascript %}
{% endwith %}
{% endif %}
