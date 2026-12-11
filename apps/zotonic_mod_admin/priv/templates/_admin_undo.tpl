{# Shared by all admin undo operations; instantiated once, when first needed. #}
<template id="admin-undo-template">
    <div class="admin-undo-banner" hidden>
        <span role="status" aria-live="polite"></span>
        <button type="button" class="btn btn-default admin-undo-action">{_ Undo _}</button>
        <button type="button" class="btn btn-default admin-undo-dismiss" aria-label="{_ Dismiss _}">×</button>
    </div>
</template>
