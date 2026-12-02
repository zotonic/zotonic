{% if m.acl.is_admin_editable %}
{% with m.media_privacy.settings as policy %}
<div class="widget" id="media-privacy">
    <div class="widget-header">{_ Uploaded media _}</div>
    <div class="widget-content">
        <p>{_ These settings apply to future uploads and replacements. Existing files and previously imported resource text are not changed. _}</p>
        <p>{_ Metadata stripping covers JPEG, PNG and GIF. PDF and other formats are not stripped. Their extracted metadata is subject to the retention settings below. _}</p>
        <p>{_ Image pixels, color profiles, colorspace, animation and rendering orientation are preserved. Identifying information in filenames, visible image content, or retained text is not anonymized. _}</p>
        {% if not policy %}<p class="alert alert-danger">{_ The stored media privacy configuration is invalid. Save valid settings to allow uploads again. _}</p>{% endif %}
        {% wire id="media-privacy-form" type="submit" postback=`media_privacy_save` delegate=`mod_media_exif` %}
        <form id="media-privacy-form" method="post" action="postback">
            <div class="checkbox"><label><input type="checkbox" name="strip" value="1" {% if policy.strip %}checked{% endif %}> {_ Strip metadata from uploaded images _}</label></div>
            <p class="help-block">{_ When enabled, supported image uploads fail if stripping is unavailable or cannot be verified. Retained descriptive fields are stored in Zotonic, not written back into the downloadable image. _}</p>
            <p class="help-block">{_ Retention and location settings affect stored metadata only. Enable file stripping to remove embedded metadata from downloadable images. _}</p>
            <div class="form-group">
                <label for="privacy-retain">{_ Retain extracted metadata in Zotonic _}</label>
                <select class="form-control" id="privacy-retain" name="retain">
                    <option value="all" {% if policy.retain == "all" %}selected{% endif %}>{_ All metadata _}</option>
                    <option value="selected" {% if policy.retain == "selected" %}selected{% endif %}>{_ Selected fields _}</option>
                    <option value="none" {% if policy.retain == "none" %}selected{% endif %}>{_ None _}</option>
                </select>
            </div>
            <fieldset id="privacy-selected-fields-group" aria-labelledby="privacy-selected-fields" {% if policy.retain != "selected" %}hidden{% endif %}>
                <hr>
                <h5 id="privacy-selected-fields">{_ Selected fields _}</h5>
                <div class="checkbox">
                    <label><input type="checkbox" id="privacy-field-title" name="field_title" value="1" aria-describedby="privacy-field-title-help" {% if "title"|member:policy.fields %}checked{% endif %}> {_ Title _}</label>
                    <span class="text-muted" id="privacy-field-title-help">— {_ EXIF document name, XMP or PNG title, IPTC object name or headline, or PDF title. _}</span>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" id="privacy-field-description" name="field_description" value="1" aria-describedby="privacy-field-description-help" {% if "description"|member:policy.fields %}checked{% endif %}> {_ Description _}</label>
                    <span class="text-muted" id="privacy-field-description-help">— {_ EXIF or XMP description, IPTC caption, PNG description, PDF subject, or image comments. Used for the summary and body when importing text is enabled. _}</span>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" id="privacy-field-creator" name="field_creator" value="1" aria-describedby="privacy-field-creator-help" {% if "creator"|member:policy.fields %}checked{% endif %}> {_ Creator _}</label>
                    <span class="text-muted" id="privacy-field-creator-help">— {_ EXIF artist, XMP creator, IPTC by-line, PNG author, or PDF author. _}</span>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" id="privacy-field-copyright" name="field_copyright" value="1" aria-describedby="privacy-field-copyright-help" {% if "copyright"|member:policy.fields %}checked{% endif %}> {_ Copyright _}</label>
                    <span class="text-muted" id="privacy-field-copyright-help">— {_ EXIF copyright, XMP rights, IPTC copyright notice, or PNG copyright text. _}</span>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" id="privacy-field-keywords" name="field_keywords" value="1" aria-describedby="privacy-field-keywords-help" {% if "keywords"|member:policy.fields %}checked{% endif %}> {_ Keywords _}</label>
                    <span class="text-muted" id="privacy-field-keywords-help">— {_ IPTC keywords, XMP subjects, PNG Keywords text or PDF keywords. _}</span>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" id="privacy-field-credit_source" name="field_credit_source" value="1" aria-describedby="privacy-field-credit_source-help" {% if "credit_source"|member:policy.fields %}checked{% endif %}> {_ Credit / source _}</label>
                    <span class="text-muted" id="privacy-field-credit_source-help">— {_ IPTC or XMP credit and source information, including Creative Commons attribution. With the Copyright module enabled, these fill attribution, provenance and source URL on new media resources. _}</span>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" id="privacy-field-license" name="field_license" value="1" aria-describedby="privacy-field-license-help" {% if "license"|member:policy.fields %}checked{% endif %}> {_ License _}</label>
                    <span class="text-muted" id="privacy-field-license-help">— {_ XMP license links, rights statements and usage terms. With the Copyright module enabled, a recognized license fills the new media resource’s License property. Other license text remains in the retained metadata. _}</span>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" id="privacy-field-focus_point" name="field_focus_point" value="1" aria-describedby="privacy-field-focus_point-help" {% if "focus_point"|member:policy.fields %}checked{% endif %}> {_ Focus point _}</label>
                    <span class="text-muted" id="privacy-field-focus_point-help">— {_ EXIF subject area, converted to a focus point for image cropping. _}</span>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" id="privacy-field-capture_date" name="field_capture_date" value="1" aria-describedby="privacy-field-capture_date-help" {% if "capture_date"|member:policy.fields %}checked{% endif %}> {_ Capture date _}</label>
                    <span class="text-muted" id="privacy-field-capture_date-help">— {_ EXIF original, digitized and image dates, or the PNG modification timestamp. The first valid date, preferring original capture time, then digitized time, then image modification time, fills the created resource's start date, end date and original publication date. _}</span>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" id="privacy-field-camera" name="field_camera" value="1" aria-describedby="privacy-field-camera-help" {% if "camera"|member:policy.fields %}checked{% endif %}> {_ Camera _}</label>
                    <span class="text-muted" id="privacy-field-camera-help">— {_ Camera make and model, lens information, aperture, shutter speed, ISO and other exposure settings from EXIF. Camera make and model can also come from XMP. Camera and lens serial numbers are excluded. _}</span>
                </div>
                <div class="checkbox">
                    <label><input type="checkbox" id="privacy-field-location" name="field_location" value="1" aria-describedby="privacy-field-location-help" {% if "location"|member:policy.fields %}checked{% endif %}> {_ Location _}</label>
                    <span class="text-muted" id="privacy-field-location-help">— {_ GPS latitude and longitude from EXIF or XMP. These set the GPS coordinates of the created media resource. The location retention settings below control whether they are removed, rounded or kept exactly. _}</span>
                </div>
            </fieldset>
            <fieldset id="privacy-location-group" aria-labelledby="privacy-location-heading" {% if policy.retain == "all" or policy.retain == "selected" and "location"|member:policy.fields %}{% else %}hidden{% endif %}>
                <hr>
                <h5 id="privacy-location-heading">{_ Location retention _}</h5>
                <p class="help-block">{_ Retained GPS coordinates are used for the created media resource's location. _}</p>
                <div class="row">
                    <div class="form-group col-sm-6">
                        <label for="privacy-location">{_ Location _}</label>
                        <select class="form-control" id="privacy-location" name="location">
                            <option value="remove" {% if policy.location == "remove" %}selected{% endif %}>{_ Remove _}</option>
                            <option value="rounded" {% if policy.location == "rounded" %}selected{% endif %}>{_ Rounded coordinates _}</option>
                            <option value="exact" {% if policy.location == "exact" %}selected{% endif %}>{_ Exact coordinates _}</option>
                        </select>
                        <p class="help-block">{_ Removing or rounding location retains only recognized fields and discards raw metadata containers, even when All metadata is selected. With Selected fields, Location must also be selected. Rounding reduces precision; it does not guarantee anonymity. _}</p>
                    </div>
                    <div class="form-group col-sm-6" id="privacy-precision-group" {% if policy.location != "rounded" %}hidden{% endif %}>
                        <label for="privacy-precision">{_ Coordinate decimal places when rounding _}</label>
                        {% with policy.precision|default_if_undefined:3 as precision %}
                            <select class="form-control" id="privacy-precision" name="precision" aria-describedby="privacy-precision-help">
                                <option value="0" {% if precision == 0 %}selected{% endif %}>{_ 0 decimal places — approximately 100 km _}</option>
                                <option value="1" {% if precision == 1 %}selected{% endif %}>{_ 1 decimal place — approximately 10 km _}</option>
                                <option value="2" {% if precision == 2 %}selected{% endif %}>{_ 2 decimal places — approximately 1 km _}</option>
                                <option value="3" {% if precision == 3 %}selected{% endif %}>{_ 3 decimal places — approximately 100 m _}</option>
                                <option value="4" {% if precision == 4 %}selected{% endif %}>{_ 4 decimal places — approximately 10 m _}</option>
                                <option value="5" {% if precision == 5 %}selected{% endif %}>{_ 5 decimal places — approximately 1 m _}</option>
                                <option value="6" {% if precision == 6 %}selected{% endif %}>{_ 6 decimal places — approximately 0.1 m _}</option>
                            </select>
                        {% endwith %}
                        <p class="help-block" id="privacy-precision-help">{_ Distances indicate the approximate spacing between rounded latitude values. Longitude spacing is smaller away from the equator. _}</p>
                    </div>
                </div>
            </fieldset>
            <fieldset aria-labelledby="privacy-import-fields">
                <hr>
                <h5 id="privacy-import-fields">{_ Populate empty resource text from retained metadata _}</h5>
                <label class="checkbox-inline"><input type="checkbox" name="import_title" value="1" {% if policy.import_title %}checked{% endif %}> {_ Title _}</label>
                <label class="checkbox-inline"><input type="checkbox" name="import_summary" value="1" {% if policy.import_summary %}checked{% endif %}> {_ Summary _}</label>
                <label class="checkbox-inline"><input type="checkbox" name="import_body" value="1" {% if policy.import_body %}checked{% endif %}> {_ Body (full description) _}</label>
            </fieldset>
            <p class="help-block">{_ These defaults apply only to new resources. Supplied editorial text is preserved. Without a metadata title, the filename remains the title fallback. _}</p>
            <div class="form-group">
                <button class="btn btn-primary" type="submit">{_ Save _}</button>
                {% button class="btn btn-default" text=_"Apply recommended privacy settings" postback=`media_privacy_preset` delegate=`mod_media_exif` %}
            </div>
        </form>
        <p class="help-block">{_ The recommended settings strip image metadata, retain title, description, copyright and focus point, and remove locations, capture dates and camera information. _}</p>
        <p><a href="{% url admin_status %}">{_ Check media sandbox and runner capabilities _}</a></p>
    </div>
</div>
{% javascript %}
    (() => {
        const location = document.getElementById("privacy-location");
        const precision = document.getElementById("privacy-precision-group");
        const updatePrecision = () => {
            precision.hidden = location.value !== "rounded";
        };
        location.addEventListener("change", updatePrecision);
        updatePrecision();

        const retention = document.getElementById("privacy-retain");
        const selectedFields = document.getElementById("privacy-selected-fields-group");
        const locationField = document.getElementById("privacy-field-location");
        const locationGroup = document.getElementById("privacy-location-group");
        const updateRetention = () => {
            selectedFields.hidden = retention.value !== "selected";
            locationGroup.hidden = !(retention.value === "all"
                || (retention.value === "selected" && locationField.checked));
        };
        retention.addEventListener("change", updateRetention);
        locationField.addEventListener("change", updateRetention);
        updateRetention();
    })();
{% endjavascript %}
{% endwith %}
{% endif %}
