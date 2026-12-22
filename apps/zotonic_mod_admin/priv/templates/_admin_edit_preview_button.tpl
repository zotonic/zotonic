<button type="button" class="btn btn-default admin-edit-preview-open" data-admin-preview="toggle"
        aria-controls="admin-edit-preview" aria-expanded="false"
        title="{_ Show or hide a live preview beside the editor. _}"
        data-panel-open-label="{% if compact %}{_ Show panel _}{% else %}{_ Open panel _}{% endif %}" data-panel-close-label="{_ Close panel _}">
    <svg width="20" height="16" viewBox="0 0 20 16" aria-hidden="true" focusable="false">
        <rect x="1" y="1" width="18" height="14" rx="2" fill="none" stroke="currentColor"/>
        <path d="M12 1v14" fill="none" stroke="currentColor"/>
        <path d="M13 2h4a1 1 0 0 1 1 1v10a1 1 0 0 1-1 1h-4z" fill="currentColor"/>
    </svg>
    <span data-admin-preview-label>{% if compact %}{_ Show panel _}{% else %}{_ Open panel _}{% endif %}</span>
</button>
