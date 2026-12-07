{% with m.admin_status.media_processing as media %}
{% if media %}
<div class="widget" id="media-processing-status">
    <div class="widget-header">{_ Media processing _}</div>
    <div class="widget-content">
        {% if media.configuration_error %}
            <p class="alert alert-danger" role="alert">{_ The media runner configuration is invalid. _}</p>
        {% elseif media.remote %}
            <p>{_ Media commands use remote runners. _}
                {% if media.local_fallback %}
                    {_ Local fallback is enabled. _}
                {% else %}
                    {_ Local fallback is disabled. _}
                {% endif %}
            </p>
        {% else %}
            <p>{_ Media commands run locally. _}</p>
        {% endif %}

        {% if media.remote and not media.local_fallback %}
            <details>
                <summary>{_ Local sandbox and tools (local processing disabled) _}</summary>
        {% endif %}
        <h5>{_ Local sandbox _}</h5>
        {% if media.sandbox == `available` and media.sandbox_mode == `required` %}
            <p class="text-success">
            {_ Sandbox isolation is available and required. Media processing commands that run locally use a restricted environment for additional security. _}
            </p>
        {% elif media.sandbox == `available` and media.sandbox_mode == `disabled` %}
            <p class="alert alert-danger" role="alert">
            {_ Sandbox isolation is available but disabled. Media processing commands run without sandbox protection, reducing protection against malicious uploads. _}
            </p>
        {% elseif media.sandbox == `unsupported` and media.sandbox_mode != `invalid` %}
            <p class="alert alert-warning" role="alert">
            {_ Sandbox isolation is not supported on this system. Local media commands run without isolation. _}
            </p>
        {% elif media.sandbox_mode == `disabled` %}
            <p class="alert alert-danger" role="alert">
            {_ Sandbox isolation cannot be used on this system and is disabled. Media processing commands run without isolation, reducing protection against malicious media files. _}
            </p>
        {% else %}
            <p class="alert alert-danger" role="alert">
            {_ Sandbox isolation cannot be used on this system, and media processing commands will not run. _}
            </p>
        {% endif %}

        <hr>
        <h5>{_ Local tools _}</h5>
        {% include "_admin_status_media_tools.tpl" imagemagick=media.local_imagemagick exiftool=media.local_exiftool ffmpeg=media.local_ffmpeg xberg=media.local_xberg %}
        {% if media.remote and not media.local_fallback %}
            </details>
        {% endif %}

        {% if media.runners %}
            <hr>
            <h5>{_ Media runners _}</h5>
            {% for runner in media.runners %}
                <div class="panel panel-default">
                    <div class="panel-heading">
                        <span class="label {% if runner.reachable %}label-success{% else %}label-danger{% endif %}">
                            {% if runner.reachable %}{_ Connected _}{% else %}{_ Unreachable _}{% endif %}
                        </span>
                        <strong class="text-break">{{ runner.url|escape }}</strong>
                    </div>
                    {% if runner.reachable %}
                        <div class="panel-body">
                            {% include "_admin_status_media_tools.tpl" imagemagick=runner.imagemagick exiftool=runner.exiftool ffmpeg=runner.ffmpeg xberg=runner.xberg %}
                        </div>
                    {% else %}
                        <div class="panel-body text-muted">
                            {_ Capabilities and versions could not be retrieved. _}
                        </div>
                    {% endif %}
                </div>
            {% endfor %}
            <p class="help-block">{_ Runner availability and tool capabilities are cached for up to one minute. Failed probes are retried after five seconds. Refresh this page to check again. _}</p>
            <p class="help-block">{_ Remote sandbox isolation and queue details are available on each runner’s dashboard. _}</p>
        {% endif %}
        <p class="help-block">{_ Metadata stripping supports images only. PDF metadata can be extracted, but PDF files are not stripped. _}</p>
    </div>
</div>
{% endif %}
{% endwith %}
