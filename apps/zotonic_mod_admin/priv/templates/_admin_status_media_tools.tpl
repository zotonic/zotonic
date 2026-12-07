<div class="table-responsive">
    <table class="table table-condensed">
        <thead>
            <tr>
                <th scope="col">{_ Tool / version _}</th>
                <th scope="col">{_ Status _}</th>
                <th scope="col">{_ Capabilities _}</th>
            </tr>
        </thead>
        <tbody>
            <tr>
                <th scope="row">
                    ImageMagick
                    {% if imagemagick.version %}
                        <div><small class="text-muted">{{ imagemagick.version|escape }}</small></div>
                    {% endif %}
                </th>
                <td>
                    {% if imagemagick.available %}
                        <span class="label label-success">{_ Available _}</span>
                    {% else %}
                        <span class="label label-default">{_ Unavailable _}</span>
                    {% endif %}
                </td>
                <td>
                    {% if imagemagick.available %}
                        {_ Image identification and previews _}
                    {% else %}
                        <span class="text-muted">—</span>
                    {% endif %}
                </td>
            </tr>
            <tr>
                <th scope="row">
                    FFmpeg
                    {% if ffmpeg.version %}
                        <div><small class="text-muted">{{ ffmpeg.version|escape }}</small></div>
                    {% endif %}
                </th>
                <td>
                    {% if not ffmpeg.reported %}
                        <span class="label label-default">{_ Not reported _}</span>
                    {% elseif ffmpeg.available %}
                        <span class="label label-success">{_ Available _}</span>
                    {% else %}
                        <span class="label label-default">{_ Unavailable _}</span>
                    {% endif %}
                </td>
                <td>
                    {% if ffmpeg.available %}
                        {_ Audio/video conversion and video previews _}
                    {% elseif not ffmpeg.reported %}
                        <small class="text-muted">{_ This runner does not report FFmpeg capabilities. _}</small>
                    {% else %}
                        <span class="text-muted">—</span>
                    {% endif %}
                </td>
            </tr>
            <tr>
                <th scope="row">
                    ExifTool
                    {% if exiftool.version %}
                        <div><small class="text-muted">{{ exiftool.version|escape }}</small></div>
                    {% endif %}
                </th>
                <td>
                    {% if exiftool.available %}
                        <span class="label label-success">{_ Available _}</span>
                    {% else %}
                        <span class="label label-default">{_ Unavailable _}</span>
                    {% endif %}
                </td>
                <td>
                    {% if exiftool.available %}
                        <div>{_ PDF metadata extraction _}</div>
                        {% if exiftool.strip_formats %}
                            <div>
                                {_ Metadata stripping _}:
                                {% for format in exiftool.strip_formats %}
                                    <span class="label label-default">
                                        {% if format == "image/jpeg" %}JPEG{% elseif format == "image/png" %}PNG{% elseif format == "image/gif" %}GIF{% else %}{{ format|escape }}{% endif %}
                                    </span>
                                {% endfor %}
                            </div>
                        {% else %}
                            <small class="text-muted">{_ Metadata stripping unavailable _}</small>
                        {% endif %}
                    {% else %}
                        <span class="text-muted">—</span>
                    {% endif %}
                </td>
            </tr>
            <tr>
                <th scope="row">
                    Xberg
                    {% if xberg.version %}
                        <div><small class="text-muted">{{ xberg.version|escape }}</small></div>
                    {% endif %}
                </th>
                <td>
                    {% if xberg.available %}
                        <span class="label label-success">{_ Available _}</span>
                    {% else %}
                        <span class="label label-default">{_ Unavailable _}</span>
                    {% endif %}
                </td>
                <td>{_ PDF and Office text extraction _}</td>
            </tr>
        </tbody>
    </table>
</div>
