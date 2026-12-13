/**
 * Celestial R Theme Manager
 * Handles persistent theme switching (Light/Dark) and toggle accessibility
 */

const ThemeManager = {
    STORAGE_KEY: 'celestial-theme',
    _initialized: false,
    _shinyBound: false,
    _shinyConnected: false,

    getPreferred() {
        const stored = localStorage.getItem(this.STORAGE_KEY);
        if (stored === 'light' || stored === 'dark') {
            return stored;
        }
        const prefersDark = window.matchMedia &&
            window.matchMedia('(prefers-color-scheme: dark)').matches;
        return prefersDark ? 'dark' : 'light';
    },

    init() {
        const theme = this.getPreferred();
        this.apply(theme, false);

        if (!this._initialized) {
            this._initialized = true;

            // Follow OS preference changes when the user has not set an explicit choice
            if (window.matchMedia) {
                window.matchMedia('(prefers-color-scheme: dark)').addEventListener('change', (e) => {
                    if (!localStorage.getItem(this.STORAGE_KEY)) {
                        this.apply(e.matches ? 'dark' : 'light', false);
                    }
                });
            }

            // Allow Space key to activate the keyboard-focusable theme toggle
            document.addEventListener('keydown', (e) => {
                if ((e.key === ' ' || e.key === 'Spacebar') &&
                    e.target && e.target.id === 'toggle_theme') {
                    e.preventDefault();
                    e.target.click();
                }
            });
        }

        this.bindShiny();
    },

    bindShiny() {
        if (!window.Shiny) return;
        if (!this._shinyBound) {
            this._shinyBound = true;
            // Shiny rejects a handler that does not declare exactly one argument
            Shiny.addCustomMessageHandler('toggleTheme', (message) => {
                this.toggle();
            });
        }
        if (this._shinyConnected && typeof Shiny.setInputValue === 'function') {
            const current = document.documentElement.getAttribute('data-theme') || this.getPreferred();
            Shiny.setInputValue('current_theme', current, { priority: 'event' });
        }
    },

    updateToggleA11y(theme) {
        const btn = document.getElementById('toggle_theme');
        if (!btn) return;
        const dark = theme === 'dark';
        const label = dark ? 'Switch to light theme' : 'Switch to dark theme';
        btn.setAttribute('aria-pressed', dark ? 'true' : 'false');
        btn.setAttribute('aria-label', label);
        btn.setAttribute('title', label);
    },

    apply(theme, persist = true) {
        document.documentElement.setAttribute('data-theme', theme);
        if (persist) {
            localStorage.setItem(this.STORAGE_KEY, theme);
        }
        this.updateToggleA11y(theme);

        // Notify Shiny about the theme change so plots can update
        if (this._shinyConnected && window.Shiny && typeof Shiny.setInputValue === 'function') {
            Shiny.setInputValue('current_theme', theme, { priority: 'event' });
        }
    },

    toggle() {
        const current = document.documentElement.getAttribute('data-theme');
        this.apply(current === 'dark' ? 'light' : 'dark', true);
    },

    isDark() {
        return document.documentElement.getAttribute('data-theme') === 'dark';
    }
};

// Apply preferred theme immediately to prevent flash of wrong theme
ThemeManager.apply(ThemeManager.getPreferred(), false);

document.addEventListener('DOMContentLoaded', function() {
    ThemeManager.updateToggleA11y(
        document.documentElement.getAttribute('data-theme') || ThemeManager.getPreferred()
    );
});

// Initialize Shiny bridge once connected
$(document).on('shiny:connected', function() {
    ThemeManager._shinyConnected = true;
    ThemeManager.init();
});
