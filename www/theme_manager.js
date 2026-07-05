/**
 * OncoDash R Theme Manager
 * Handles persistent theme switching (Light/Dark)
 */

const ThemeManager = {
    STORAGE_KEY: 'oncodash-theme',

    init() {
        const stored = localStorage.getItem(this.STORAGE_KEY);
        const prefersDark = window.matchMedia('(prefers-color-scheme: dark)').matches;
        const theme = stored || (prefersDark ? 'dark' : 'light');
        this.apply(theme);

        // Listen for OS preference changes
        window.matchMedia('(prefers-color-scheme: dark)').addEventListener('change', (e) => {
            if (!localStorage.getItem(this.STORAGE_KEY)) {
                this.apply(e.matches ? 'dark' : 'light');
            }
        });
        
        // Expose toggle function to Shiny
        Shiny.addCustomMessageHandler('toggleTheme', (message) => {
            this.toggle();
        });
    },

    apply(theme) {
        document.documentElement.setAttribute('data-theme', theme);
        localStorage.setItem(this.STORAGE_KEY, theme);
        
        // Notify Shiny about the theme change so plots can update
        Shiny.setInputValue('current_theme', theme, {priority: 'event'});
    },

    toggle() {
        const current = document.documentElement.getAttribute('data-theme');
        this.apply(current === 'dark' ? 'light' : 'dark');
    },

    isDark() {
        return document.documentElement.getAttribute('data-theme') === 'dark';
    }
};

// Initialize on page load
$(document).on('shiny:connected', function() {
    ThemeManager.init();
});
