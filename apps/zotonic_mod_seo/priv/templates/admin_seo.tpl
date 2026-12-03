{% extends "admin_base.tpl" %}

{% block title %}{_ Search Engine Optimization _}{% endblock %}

{% block content %}

    <div class="admin-header">
        <h2>{_ Search Engine Optimization _}</h2>
        <p>{_ Here you find settings to optimize the indexing of your site by search engines. _}</p>
    </div>

    {% all include "_admin_seo.tpl" %}

    {% if m.acl.is_admin_editable %}
    <div class="widget">
        <h3 class="widget-header">{_ Links in rich text _}</h3>
        <div class="widget-content">
            {% wire id="seo-link-nofollow" action={config_toggle module="site" key="link_nofollow"} %}
            <label class="checkbox">
                <input id="seo-link-nofollow" type="checkbox" value="1" {% if m.link_policy.nofollow %}checked{% endif %}>
                {_ Add nofollow to new external links by default _}
            </label>
            <p class="help-block">{_ Editors with permission to approve URLs can override this default. Other editors’ new URLs always receive nofollow. Existing links are not automatically approved. _}</p>
        </div>
    </div>
    {% endif %}

    {% wire id="admin-seo" type="submit" postback="admin_seo" %}
    <form name="admin-seo" id="admin-seo" method="POST" action="postback">
        <div class="widget">
            <h3 class="widget-header">{_ General SEO Optimization _}</h3>
            <div class="widget-content">
                <div class="form-group label-floating">
                    <input type="text" id="seo-keywords" name="seo-keywords" value="{{ m.config.seo.keywords.value|escape }}" class="form-control" placeholder="{_ Keywords _}">
                    <label class="control-label" for="seo-keywords">{_ Keywords _}</label>
                    <p class="help-block">
                        {_ Keywords to include on every page. Separate keywords with a "," _}
                    </p>
                </div>

                <div class="form-group label-floating">
                    <input type="text" id="seo-description" name="seo-description" value="{{ m.config.seo.description.value|escape }}" class="form-control" placeholder="{_ Description _}">
                    <p class="help-block">
                    <label class="control-label" for="seo-description">{_ Description _}</label>
                        {_ Description to include on every page _}
                    </p>
                </div>

                <div class="form-group label-floating">
                    <input type="url" id="seo-search_action_url" name="seo-search_action_url" value="{{ m.config.seo.search_action_url.value|escape }}" class="form-control" placeholder="{_ Site search _}">
                    <label class="control-label" for="seo-search_action_url">{_ Site search _}</label>
                    <p class="help-block">
                        {_ Url for the search action on the site. Defaults to: _}
                        <tt>{% url search qs="TEXT" absolute_url z_language=undefined %}</tt>
                    </p>
                </div>

                <div class="form-group">
                    <label class="checkbox">
                        <input type="checkbox" id="seo-noindex" name="seo-search_action_hide" value="1" {% if m.config.seo.search_action_hide.value %}checked="checked"{% endif %} />
                        {_ Do not show site search action  _}
                    </label>
                    <p class="help-block">
                        {_ If your site does not have a search page, check this box to prevent displaying a search box on Google et al. _}
                    </p>
                </div>

                {% if m.site.seo.noindex|is_defined %}
                    <p class="alert alert-info">
                        {% if m.site.seo.noindex %}
                            {_ The site configuration file excludes this site from search engines. _}
                        {% else %}
                            {_ The site configuration file allows this site to be indexed by search engines. _}
                        {% endif %}
                    </p>
                {% else %}
                    <div class="form-group">
                        <label class="checkbox">
                            <input type="checkbox" id="seo-noindex" name="seo-noindex" value="1" {% if m.config.seo.noindex.value %}checked="checked"{% endif %} />
                            {_ Exclude this site from search engines _}
                        </label>
                        <p class="help-block">
                            {_ Add a noindex, nofollow element to all pages. _}
                        </p>
                    </div>
                {% endif %}
            </div>
        </div>

        <div class="widget">
            <h3 class="widget-header">Google</h3>
            <div class="widget-content">
                <div class="form-group label-floating">
                    <input type="text" id="seo_google-analytics" name="seo_google-analytics" value="{{ m.config.seo_google.analytics.value|escape }}" class="form-control" placeholder="{_ Google Analytics tracking id _}">
                    <label class="control-label" for="seo_google-analytics">{_ Google Analytics tracking id _}</label>
                    <p class="help-block">
                        {% trans "You can find this ID in the tracking script. Its format is <strong>{format}</strong>." format="G-.........." %}
                        <a href="https://support.google.com/analytics/answer/9304153#add-tag&zippy=%2Cadd-the-tag-to-a-website-builder-or-cms-hosted-website-eg-hubspot-shopify-etc" title="Google Analytics Help" rel="noopener noreferrer" target="_blank">{_ Where can I find my tracking script? _}</a>
                    </p>
                </div>

                <div class="form-group label-floating">
                    <input type="text" id="seo_google-gtm" name="seo_google-gtm" value="{{ m.config.seo_google.gtm.value|escape }}" class="form-control" placeholder="{_ Google Tag Manager id _}">
                    <label class="control-label" for="seo_google-gtm">{_ Google Tag Manager id _}</label>
                    <p class="help-block">
                        {% trans "You can find this ID on your <a href='{url}' rel='noopener noreferrer' target='_blank'>Google Tag Manager account page</a>. Its format is <strong>{format}</strong>."
                            url="https://tagmanager.google.com/"
                            format="GTM-......"
                        %}
                    </p>
                </div>

                <div class="alert alert-danger" id="seo_google-gtm_insecure-warning" {% if not m.config.seo_google.gtm.value %}style="display:none"{% endif %}>
                    <p><span class="glyphicon glyphicon-exclamation-sign"></span> {_ For some GTM options (like custom templates) to work, Google allows code to be added to your website.<br>Anyone with access to the Google Tag Manager settings can run arbitrary code on your website.<br>To make this possible we have to lower the overall security of your website._}</p>
                    <p><b>{_ Allowing this is a security risk. _}</b></p>
                    <label class="checkbox">
                        <input type="checkbox" name="seo_google-gtm_insecure" value="1" {% if m.config.seo_google.gtm_insecure.value %}checked{% endif %}>
                        {_ I accept the security risk of adding custom code in Google Tag Manager _}
                    </label>
                </div>

                {% javascript %}
                    $('#seo_google-gtm').on('input', function() {
                        if ($(this).val() == '') {
                            $('#seo_google-gtm_insecure-warning').hide();
                        } else {
                            $('#seo_google-gtm_insecure-warning').fadeIn();
                        }
                    });
                {% endjavascript %}

                <div class="form-group label-floating">
                    <input type="text" id="seo_google-webmaster_verify" name="seo_google-webmaster_verify" value="{{ m.config.seo_google.webmaster_verify.value|escape }}" class="form-control" placeholder="{_ Google Search Console _}">
                    <label class="control-label col-md-4" for="seo_google-webmaster">{_ Google Search Console _}</label>
                    <p class="help-block">
                        {_ Enter here the verification code for _} <a href="https://search.google.com/search-console" rel="noopener noreferrer" target="_blank">{_ Google Search Console _}</a>.<br/>
                        {_ Copy the value of the content attribute in the meta tag provided by Google. _}<br/>
                        {_ Multiple codes can be added at once, separated by commas. _}
                    </p>
                </div>
            </div>
        </div>

        <div class="widget">
            <h3 class="widget-header">Bing &amp; Yahoo!</h3>
            <div class="widget-content">
                <div class="form-group label-floating">
                    <input type="text" id="seo_bing-webmaster_verify" name="seo_bing-webmaster_verify" value="{{ m.config.seo_bing.webmaster_verify.value|escape }}" class="form-control" placeholder="{_ Bing Webmaster validation id _}">
                    <label class="control-label" for="seo_bing-webmaster_verify">{_ Bing Webmaster validation id _}</label>
                    <p class="help-block">
                        {_ Enter here the verification code for _} <a href="https://www.bing.com/webmasters" rel="noopener noreferrer" target="_blank">{_ Bing Webmaster _}</a>.<br/>
                        {_ You find this id in the content attribute of the meta tag, it has the format _} <strong>8103A84C247E45185F39A97C50D40731</strong>.<br/>
                        {_ Multiple codes can be added at once, separated by commas. _}
                    </p>
                </div>
            </div>
        </div>

        <div class="widget">
            <h3 class="widget-header">Plausible</h3>
            <div class="widget-content">
                <div class="form-group">
                    <label class="checkbox">
                        <input type="checkbox" id="seo_plausible-analytics" name="seo_plausible-analytics" value="1"
                        {% if m.config.seo_plausible.analytics.value %}checked{% endif %}>
                        {_ Add Plausible tracking script _}
                    </label>
                    <p class="help-block">
                        {% trans "If you check this then the default tracking script for Plausible will be added, using the domain <tt>{domain}</tt>." domain=m.site.hostname
                        %}
                    </p>
                </div>
            </div>
        </div>

        <div class="widget">
            <h3 class="widget-header">Yandex</h3>
            <div class="widget-content">
                <div class="form-group label-floating">
                    <input type="text" id="seo_yandex-webmaster_verify" name="seo_yandex-webmaster_verify" value="{{ m.config.seo_yandex.webmaster_verify.value|escape }}" class="form-control" placeholder="{_ Yandex Webmaster validation id _}">
                    <label class="control-label" for="seo_yandex-webmaster_verify">{_ Yandex Webmaster validation id _}</label>
                    <p class="help-block">
                        {_ Enter here the verification code for _} <a href="https://webmaster.yandex.com/sites/?noRedirect=yes&amp;hostnameFilter=" rel="noopener noreferrer" target="_blank">{_ Yandex Webmaster _}</a>.<br/>
                        {_ You find this id in the content attribute of the meta tag, it has the format _} <strong>937800ae8c5a6cbf</strong>.<br/>
                        {_ Multiple codes can be added at once, separated by commas. _}
                    </p>
                </div>
            </div>
        </div>


        <div class="widget sticky-bottom">
            <div class="widget-content">
                <button class="btn btn-primary" type="submit">{_ Save SEO settings _}</button>
            </div>
        </div>
    </form>


{% endblock %}
