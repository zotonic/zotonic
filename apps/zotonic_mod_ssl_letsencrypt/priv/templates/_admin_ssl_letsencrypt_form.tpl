{% if not m.site.hostname|is_letsencrypt_valid_hostname %}
    <div class="alert alert-danger">
        <p>{_ Make sure your hostname is reachable and resolves to a routable address. _}</p>

        <p>{_ Check the following urls: _}</p>

        <ul>
            <li><a href="http://{{ m.site.hostname|escape }}/">http://{{ m.site.hostname|escape }}/</a></li>
            <li><a href="https://{{ m.site.hostname|escape }}/">https://{{ m.site.hostname|escape }}/</a></li>
        </ul>
    </div>
{% else %}
    <div class="well">
        <p>{_ The checked hostnames will be added to the certificate. _}</p>

        {% wire id=#letsencrypt_hosts type="submit"
            postback={request_cert hostname=m.site.hostname}
            delegate=`mod_ssl_letsencrypt`
        %}
        <form id="{{ #letsencrypt_hosts }}" method="POST" action="postback">
            <ul class="list-unstyled">
                <li>
                    <label>
                        <input type="checkbox" checked disabled> {{ m.site.hostname|escape }}
                    </label>
                    <span class="text-success">√ – primary</span>
                </li>
            </ul>

            {% if m.site.hostalias %}
                <div class="form-group">
                    <ul class="list-unstyled">
                    {% for hostalias in m.site.hostalias %}
                        {% if hostalias|is_letsencrypt_valid_hostname %}
                            <li>
                                <label>
                                    <input type="checkbox" name="san" value="{{ hostalias|escape }}" checked> {{ hostalias|escape }}
                                </label>
                                <span class="text-success">√ – alias</span>
                            </li>
                        {% else %}
                            <li>
                                <label class="text-muted">
                                    <input type="checkbox" disabled> {{ hostalias|escape }}
                                </label>
                                <em class="text-danger">&times; – {_ Configure DNS-01 for wildcards or check HTTP reachability. _}</em>
                            </li>
                        {% endif %}
                    {% endfor %}
                    </ul>
                </div>
            {% endif %}
            <div class="form-group">
                <button class="btn btn-primary" type="submit">{_ Request Certificate _}</button>
            </div>
        </form>
    </div>
{% endif %}
