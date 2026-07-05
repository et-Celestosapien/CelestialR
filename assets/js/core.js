/**
 * ============================================================
 * OncoDash Core JavaScript Module
 * Shared utilities for theming, API calls, and UI components.
 * ============================================================
 */

/**
 * API_BASE_URL
 * ─────────────────────────────────────────────────────────────
 * Leave as '' when the Flask API is served behind the same
 * origin as the frontend (e.g. via an Nginx reverse-proxy on
 * the production VPS that forwards /api/* → Flask container).
 *
 * If you are running Flask independently on a different port
 * during local development, temporarily override this to
 * 'http://localhost:5000' and revert before deploying.
 * ─────────────────────────────────────────────────────────────
 */
const API_BASE_URL = '';

/** Set to true only in local development to surface API errors in the console. */
const DEBUG = false;

/* ============================================================
   1. Theme Manager
   ============================================================ */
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
    },

    apply(theme) {
        document.documentElement.setAttribute('data-theme', theme);
        localStorage.setItem(this.STORAGE_KEY, theme);
        this._updateToggleButtons();
    },

    toggle() {
        const current = document.documentElement.getAttribute('data-theme');
        this.apply(current === 'dark' ? 'light' : 'dark');
    },

    isDark() {
        return document.documentElement.getAttribute('data-theme') === 'dark';
    },

    _updateToggleButtons() {
        // Intentional no-op: icon visibility is handled entirely via
        // CSS [data-theme="dark"] attribute selectors in core.css.
    },

    /** Creates the theme toggle button HTML */
    createToggleHTML() {
        return `
            <button class="theme-toggle" id="theme-toggle" aria-label="Toggle theme" title="Toggle dark/light mode">
                <svg class="theme-toggle-icon icon-sun" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" style="color: #f59e0b;">
                    <circle cx="12" cy="12" r="5"></circle>
                    <line x1="12" y1="1" x2="12" y2="3"></line>
                    <line x1="12" y1="21" x2="12" y2="23"></line>
                    <line x1="4.22" y1="4.22" x2="5.64" y2="5.64"></line>
                    <line x1="18.36" y1="18.36" x2="19.78" y2="19.78"></line>
                    <line x1="1" y1="12" x2="3" y2="12"></line>
                    <line x1="21" y1="12" x2="23" y2="12"></line>
                    <line x1="4.22" y1="19.78" x2="5.64" y2="18.36"></line>
                    <line x1="18.36" y1="5.64" x2="19.78" y2="4.22"></line>
                </svg>
                <svg class="theme-toggle-icon icon-moon" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" style="color: #818cf8;">
                    <path d="M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z"></path>
                </svg>
            </button>
        `;
    }
};


/* ============================================================
   2. Auth Manager
   ============================================================ */
const AuthManager = {
    getToken() {
        return localStorage.getItem('access_token');
    },
    getRefreshToken() {
        return localStorage.getItem('refresh_token');
    },
    getUser() {
        try {
            return JSON.parse(localStorage.getItem('user'));
        } catch { return null; }
    },
    isLoggedIn() {
        return !!this.getToken() && !!this.getUser();
    },
    setTokens(accessToken, refreshToken) {
        if (accessToken) localStorage.setItem('access_token', accessToken);
        if (refreshToken) localStorage.setItem('refresh_token', refreshToken);
    },
    clearTokens() {
        localStorage.removeItem('access_token');
        localStorage.removeItem('refresh_token');
        localStorage.removeItem('user');
    },
    logout(redirectUrl = 'auth.html') {
        const token = this.getToken();
        if (token) {
            // Fire and forget — use raw axios to avoid interceptor interference
            axios.post(`${API_BASE_URL}/auth/logout`, null, {
                headers: { 'Authorization': `Bearer ${token}` }
            }).catch(() => { });
        }
        this.clearTokens();
        window.location.href = redirectUrl;
    },
    requireAuth() {
        if (!this.isLoggedIn()) {
            window.location.href = 'auth.html';
            return false;
        }
        // Strict inactivity check (match access token expiry)
        if (!InteractionMonitor.wasActiveRecently(30)) {
            UIService.toast('Session timed out due to inactivity.', 'info');
            this.logout();
            return false;
        }
        return true;
    },
    /** Check if user has one of the allowed roles. Accepts a single role string or an array. */
    requireRole(...roles) {
        if (!this.requireAuth()) return false;
        const user = this.getUser();
        const flatRoles = roles.flat();
        if (!flatRoles.includes(user.role)) {
            window.location.href = this.getDashboardUrl(user);
            return false;
        }
        return true;
    },
    /** Returns the correct dashboard URL for a user based on their role. */
    getDashboardUrl(user) {
        if (!user) return 'index.html';
        if (user.role === 'superuser' || user.role === 'consultant') return 'admin_dashboard.html';
        if (user.role === 'resident') return 'user_dashboard.html';
        return 'index.html';
    },
    isSuperuser() {
        const user = this.getUser();
        return user && user.role === 'superuser';
    },
    isAdmin() {
        const user = this.getUser();
        return user && (user.role === 'consultant' || user.role === 'superuser');
    }
};

/* ============================================================
   2.5. Interaction Monitor & Token Utility
   ============================================================ */
const TokenUtils = {
    getTokenExpiry(token) {
        try {
            const payload = JSON.parse(atob(token.split('.')[1]));
            return payload.exp * 1000; // in milliseconds
        } catch (e) {
            return null;
        }
    },
    isTokenExpiringSoon(token, bufferMinutes = 1) {
        const expiry = this.getTokenExpiry(token);
        if (!expiry) return true;
        const now = Date.now();
        const bufferMs = bufferMinutes * 60 * 1000;
        return (expiry - now) < bufferMs;
    }
};

const InteractionMonitor = {
    STORAGE_KEY: 'oncodash-last-interaction',
    isRefreshing: false,
    refreshPromise: null,

    init() {
        const events = ['mousemove', 'keydown', 'click', 'scroll'];
        const throttleUpdate = () => {
            const now = Date.now();
            const last = parseInt(localStorage.getItem(this.STORAGE_KEY) || '0');
            if (now - last > 1000) {
                localStorage.setItem(this.STORAGE_KEY, now.toString());
            }
        };
        events.forEach(e => window.addEventListener(e, throttleUpdate, { passive: true }));
        
        // Initial set if empty
        if (!localStorage.getItem(this.STORAGE_KEY)) {
            localStorage.setItem(this.STORAGE_KEY, Date.now().toString());
        }

        // Background check to force logout if inactive
        setInterval(() => {
            if (AuthManager.isLoggedIn() && !this.wasActiveRecently(30)) {
                UIService.toast('Session timed out due to inactivity.', 'info');
                AuthManager.logout();
            }
        }, 60000); // Check every minute in production
    },

    wasActiveRecently(minutes = 15) {
        const last = parseInt(localStorage.getItem(this.STORAGE_KEY) || '0');
        return (Date.now() - last) < (minutes * 60 * 1000);
    },

    async refreshToken() {
        if (this.isRefreshing) return this.refreshPromise;

        const refreshToken = AuthManager.getRefreshToken();
        if (!refreshToken) return false;

        this.isRefreshing = true;
        // Use raw axios (NOT apiClient) to avoid triggering interceptors recursively
        this.refreshPromise = axios.post(`${API_BASE_URL}/auth/refresh`, null, {
            headers: {
                'Authorization': `Bearer ${refreshToken}`,
                'Content-Type': 'application/json'
            }
        }).then(res => {
            AuthManager.setTokens(res.data.access_token, res.data.refresh_token);
            return true;
        }).catch(() => {
            AuthManager.clearTokens();
            return false;
        }).finally(() => {
            this.isRefreshing = false;
        });

        return this.refreshPromise;
    }
};

// Initialize monitor
InteractionMonitor.init();



/* ============================================================
   3. Axios Client & API Service
   ============================================================ */

/**
 * apiClient — Centralized Axios instance.
 * All authenticated API requests flow through this instance.
 * Interceptors handle JWT attachment, proactive refresh,
 * 401 retry, and 429 rate-limit toasts automatically.
 */
const apiClient = axios.create({
    baseURL: API_BASE_URL,
    timeout: 30000, // 30s — covers long analytical queries
    headers: { 'Content-Type': 'application/json' }
});

// ---- Queued refresh mechanism (prevents duplicate refresh storms) ----
let _isRefreshing = false;
let _failedQueue = [];

function _processQueue(error, token = null) {
    _failedQueue.forEach(prom => {
        if (error) {
            prom.reject(error);
        } else {
            prom.resolve(token);
        }
    });
    _failedQueue = [];
}

// ---- Request Interceptor: attach JWT + proactive refresh ----
apiClient.interceptors.request.use(async (config) => {
    // Skip auth header injection for requests explicitly marked
    if (config._skipAuth) return config;

    let token = AuthManager.getToken();

    // Proactive refresh: if the token is expiring within 1 minute
    // and the user has been active recently, refresh before sending.
    if (token && TokenUtils.isTokenExpiringSoon(token, 1) && InteractionMonitor.wasActiveRecently(30)) {
        const refreshed = await InteractionMonitor.refreshToken();
        if (refreshed) {
            token = AuthManager.getToken();
        }
    }

    if (token) {
        config.headers['Authorization'] = `Bearer ${token}`;
    }

    return config;
}, (error) => Promise.reject(error));

// ---- Response Interceptor: 401 retry + 429 handling ----
apiClient.interceptors.response.use(
    // Success path — Axios already parsed JSON into response.data
    (response) => response,

    // Error path
    async (error) => {
        const originalRequest = error.config;

        // --- 401 Unauthorized: attempt silent refresh & retry ---
        if (error.response && error.response.status === 401 && !originalRequest._retry) {
            // If this request opted out of auth redirect (e.g. login page), reject immediately
            if (originalRequest._skipAuthRedirect) {
                const serverMsg = error.response.data;
                const msg = (serverMsg && (serverMsg.error || serverMsg.msg)) || `Authentication failed (401)`;
                return Promise.reject(new Error(msg));
            }

            // If already refreshing, queue this request
            if (_isRefreshing) {
                return new Promise((resolve, reject) => {
                    _failedQueue.push({ resolve, reject });
                }).then(token => {
                    originalRequest.headers['Authorization'] = `Bearer ${token}`;
                    return apiClient(originalRequest);
                }).catch(err => Promise.reject(err));
            }

            originalRequest._retry = true;
            _isRefreshing = true;

            try {
                const refreshed = await InteractionMonitor.refreshToken();
                if (refreshed) {
                    const newToken = AuthManager.getToken();
                    _processQueue(null, newToken);
                    originalRequest.headers['Authorization'] = `Bearer ${newToken}`;
                    return apiClient(originalRequest);
                } else {
                    _processQueue(new Error('Refresh failed'), null);
                    UIService.toast('Session expired. Please log in again.', 'error');
                    AuthManager.clearTokens();
                    setTimeout(() => window.location.href = 'auth.html', 1000);
                    return Promise.reject(error);
                }
            } catch (refreshError) {
                _processQueue(refreshError, null);
                return Promise.reject(refreshError);
            } finally {
                _isRefreshing = false;
            }
        }

        // --- 429 Too Many Requests ---
        if (error.response && error.response.status === 429) {
            return Promise.reject(new Error(
                "You're making requests a bit too quickly. For security, please pause and wait a few minutes before trying again."
            ));
        }

        // --- Generic server error: extract message ---
        if (error.response && error.response.data) {
            const d = error.response.data;
            const msg = d.error || d.msg || d.message || `Request failed (${error.response.status})`;
            return Promise.reject(new Error(msg));
        }

        // --- Network / timeout errors ---
        return Promise.reject(error);
    }
);


const APIService = {
    /**
     * General JSON API call.
     * @param {string} url        API endpoint path (e.g. '/admin/users')
     * @param {string} method     HTTP method (default 'GET')
     * @param {object} body       Request payload (ignored for GET)
     * @param {object} options    { skipAuthRedirect, silent }
     * @returns {object|null}     Parsed JSON data or null on error
     */
    async call(url, method = 'GET', body = null, options = {}) {
        try {
            const config = {
                url,
                method,
                _skipAuthRedirect: !!options.skipAuthRedirect
            };
            if (body && method !== 'GET') {
                config.data = body;
            }

            const response = await apiClient.request(config);
            return response.data;
        } catch (error) {
            if (!options.silent) {
                UIService.toast(error.message, 'error');
            }
            if (DEBUG) console.error('API Error:', error);
            return null;
        }
    },

    /**
     * File upload via multipart FormData.
     * @param {string}   url       API endpoint path
     * @param {FormData} formData  The FormData object to upload
     * @returns {object|null}      Parsed JSON data or null on error
     */
    async upload(url, formData) {
        try {
            const response = await apiClient.post(url, formData, {
                headers: { 'Content-Type': undefined } // Let Axios/browser set the boundary
            });
            return response.data;
        } catch (error) {
            UIService.toast(error.message || 'Upload failed', 'error');
            if (DEBUG) console.error('Upload Error:', error);
            return null;
        }
    },

    /**
     * Download a binary Blob (CSV exports, backups, etc.).
     * @param {string} url  API endpoint path
     * @returns {Blob|null}
     */
    async downloadBlob(url) {
        try {
            const response = await apiClient.get(url, {
                responseType: 'blob'
            });
            return response.data;
        } catch (error) {
            // Axios wraps blob errors; try to read the blob as JSON for a message
            if (error.response && error.response.data instanceof Blob) {
                try {
                    const text = await error.response.data.text();
                    const json = JSON.parse(text);
                    const msg = json.error || json.message || `Download failed (${error.response.status})`;
                    UIService.toast(msg, 'error');
                } catch {
                    UIService.toast(error.message || 'Download failed.', 'error');
                }
            } else {
                UIService.toast(error.message || 'Network error during download.', 'error');
            }
            return null;
        }
    }
};


/* ============================================================
   4. UI Service
   ============================================================ */
const UIService = {
    // ---- Toast ----
    _ensureToastContainer() {
        let container = document.getElementById('toast-container');
        if (!container) {
            container = document.createElement('div');
            container.id = 'toast-container';
            container.className = 'toast-container';
            document.body.appendChild(container);
        }
        return container;
    },

    toast(message, type = 'success', duration = 5000) {
        const container = this._ensureToastContainer();

        const iconMap = {
            success: '<i class="lucide-circle-check-big" style="color: var(--color-success)"></i>',
            error: '<i class="lucide-circle-x" style="color: var(--color-danger)"></i>',
            info: '<i class="lucide-info" style="color: var(--color-info)"></i>'
        };

        const toast = document.createElement('div');
        toast.className = `toast toast-${type}`;
        toast.innerHTML = `
            <span class="toast-icon">${iconMap[type] || iconMap.info}</span>
            <span>${message}</span>
        `;
        container.appendChild(toast);

        // Use rAF to trigger the animation after DOM insertion
        requestAnimationFrame(() => {
            requestAnimationFrame(() => {
                toast.classList.add('show');
            });
        });

        setTimeout(() => {
            toast.classList.remove('show');
            toast.addEventListener('transitionend', () => toast.remove(), { once: true });
            // Fallback removal
            setTimeout(() => toast.remove(), 600);
        }, duration);
    },

    // ---- Loading Overlay ----
    _ensureLoadingOverlay() {
        let overlay = document.getElementById('loading-overlay');
        if (!overlay) {
            overlay = document.createElement('div');
            overlay.id = 'loading-overlay';
            overlay.className = 'loading-overlay';
            overlay.innerHTML = '<div class="spinner"></div>';
            document.body.appendChild(overlay);
        }
        return overlay;
    },

    showLoading() {
        this._ensureLoadingOverlay().classList.add('show');
    },

    hideLoading() {
        const overlay = document.getElementById('loading-overlay');
        if (overlay) overlay.classList.remove('show');
    },

    // ---- Modal ----
    modal(title, bodyHtml, onSubmit, { submitText = 'Save Changes', submitClass = 'btn-primary' } = {}) {
        const overlay = document.createElement('div');
        overlay.className = 'modal-overlay';
        overlay.innerHTML = `
            <div class="modal">
                <div class="modal-header">
                    <h3 class="modal-title">${title}</h3>
                    <button class="btn-icon close-modal" aria-label="Close modal">
                        <i class="lucide-x" style="width:20px;height:20px;"></i>
                    </button>
                </div>
                <form id="modal-form" class="modal-body">${bodyHtml}</form>
                <div class="modal-footer">
                    <button type="button" class="btn btn-secondary close-modal">Cancel</button>
                    <button type="submit" form="modal-form" class="btn ${submitClass}">${submitText}</button>
                </div>
            </div>
        `;
        document.body.appendChild(overlay);

        // Animate in
        requestAnimationFrame(() => overlay.classList.add('show'));

        const close = () => {
            overlay.classList.remove('show');
            overlay.addEventListener('transitionend', () => overlay.remove(), { once: true });
            setTimeout(() => overlay.remove(), 400);
        };

        overlay.querySelectorAll('.close-modal').forEach(btn => btn.addEventListener('click', close));
        overlay.addEventListener('click', (e) => { if (e.target === overlay) close(); });

        const form = overlay.querySelector('#modal-form');
        form.addEventListener('submit', async (e) => {
            e.preventDefault();
            if (onSubmit) await onSubmit(form);
            close();
        });

        return { close, overlay, form };
    },

    /** Confirmation modal (returns a Promise<boolean>) */
    confirm(title, message) {
        return new Promise((resolve) => {
            const overlay = document.createElement('div');
            overlay.className = 'modal-overlay';
            overlay.innerHTML = `
                <div class="modal" style="max-width:420px;">
                    <div class="modal-header">
                        <h3 class="modal-title">${title}</h3>
                    </div>
                    <div class="modal-body">
                        <p style="color: var(--color-text-secondary);">${message}</p>
                    </div>
                    <div class="modal-footer">
                        <button type="button" class="btn btn-secondary" id="confirm-cancel">Cancel</button>
                        <button type="button" class="btn btn-danger" id="confirm-ok">Confirm</button>
                    </div>
                </div>
            `;
            document.body.appendChild(overlay);
            requestAnimationFrame(() => overlay.classList.add('show'));

            const close = (result) => {
                overlay.classList.remove('show');
                overlay.addEventListener('transitionend', () => overlay.remove(), { once: true });
                setTimeout(() => overlay.remove(), 400);
                resolve(result);
            };

            overlay.querySelector('#confirm-cancel').addEventListener('click', () => close(false));
            overlay.querySelector('#confirm-ok').addEventListener('click', () => close(true));
            overlay.addEventListener('click', (e) => { if (e.target === overlay) close(false); });
        });
    },

    /** Password prompt modal (returns Promise<string|null>) */
    passwordPrompt(promptText, { submitText = 'Confirm Delete', submitClass = 'btn-danger' } = {}) {
        return new Promise((resolve) => {
            const overlay = document.createElement('div');
            overlay.className = 'modal-overlay';
            overlay.innerHTML = `
                <div class="modal" style="max-width:420px;">
                    <div class="modal-header">
                        <h3 class="modal-title">Confirm Action</h3>
                    </div>
                    <form id="password-form" class="modal-body">
                        <p style="color: var(--color-text-secondary);">${promptText}</p>
                        <div class="form-group">
                            <label class="form-label" for="password-input">Password</label>
                            <input type="password" id="password-input" class="form-input" placeholder="Enter your password" required>
                        </div>
                    </form>
                    <div class="modal-footer">
                        <button type="button" class="btn btn-secondary" id="pw-cancel">Cancel</button>
                        <button type="submit" form="password-form" class="btn ${submitClass}">${submitText}</button>
                    </div>
                </div>
            `;
            document.body.appendChild(overlay);
            requestAnimationFrame(() => overlay.classList.add('show'));

            const close = (val) => {
                overlay.classList.remove('show');
                overlay.addEventListener('transitionend', () => overlay.remove(), { once: true });
                setTimeout(() => overlay.remove(), 400);
                resolve(val);
            };

            overlay.querySelector('#pw-cancel').addEventListener('click', () => close(null));
            overlay.addEventListener('click', (e) => { if (e.target === overlay) close(null); });
            overlay.querySelector('#password-form').addEventListener('submit', (e) => {
                e.preventDefault();
                close(overlay.querySelector('#password-input').value);
            });
        });
    },

    /** Trigger a file download from a Blob */
    downloadFile(blob, filename) {
        const url = window.URL.createObjectURL(blob);
        const a = document.createElement('a');
        a.style.display = 'none';
        a.href = url;
        a.download = filename;
        document.body.appendChild(a);
        a.click();
        window.URL.revokeObjectURL(url);
        a.remove();
    },
    /** Injects shared UI elements (brand, footer) into placeholders */
    initSharedElements() {
        // 1. Unified Brand (Logo + Text)
        document.querySelectorAll('[data-unified-brand]').forEach(container => {
            const isPlain = container.hasAttribute('data-brand-plain');
            const link = container.getAttribute('data-brand-link') || 'index.html';
            const extraText = container.getAttribute('data-brand-extra') || '';

            let html = `
                <a href="${link}" class="brand-unified ${isPlain ? 'brand-plain' : ''}">
                    <img src="assets/img/logo.png" alt="OncoDash Logo">
                    <span class="brand-text">OncoDash</span>
                    ${extraText ? `
                        <span class="brand-separator" style="color:var(--color-border); margin: 0 0.75rem; font-weight:300; font-size:1.25rem;">|</span>
                        <span class="gradient-text-alt" style="font-size:1.125rem; font-weight:700; letter-spacing:-0.01em;">${extraText}</span>
                    ` : ''}
                </a>
            `;
            container.innerHTML = html;
        });

        // 2. Unified Footer
        document.querySelectorAll('[data-unified-footer]').forEach(container => {
            container.className = 'footer-unified container';
            container.innerHTML = `
                <p class="text-sm-footer">
                    &copy; 2026 <span class="gradient-text-alt">et Celestosapien</span>. All rights reserved.
                </p>
            `;
        });

        // 3. Mobile Navigation
        this.initMobileNav();
    },

    /** Mobile Navigation Logic */
    initMobileNav() {
        if (document.querySelector('.mobile-drawer')) return; // Already initialized

        // Create Drawer & Overlay
        const overlay = document.createElement('div');
        overlay.className = 'drawer-overlay';
        overlay.id = 'drawer-overlay';

        const drawer = document.createElement('div');
        drawer.className = 'mobile-drawer';
        drawer.id = 'mobile-drawer';
        const isLoggedIn = typeof AuthManager !== 'undefined' && AuthManager.isLoggedIn();

        drawer.innerHTML = `
            <div class="drawer-header">
                <div data-unified-brand data-brand-plain></div>
                <button class="btn-icon" id="close-drawer">
                    <i data-lucide="x"></i>
                </button>
            </div>
            <div class="drawer-content">
                <nav class="drawer-nav" id="drawer-nav-list"></nav>
            </div>
            <div class="drawer-footer" style="display:flex; flex-direction:column; gap:0.75rem;">
                ${isLoggedIn ? `
                <a href="user_dashboard.html" class="btn btn-secondary btn-sm" aria-label="Profile" style="align-self:center;">
                    <i data-lucide="user-circle" style="width:16px;height:16px;"></i> Profile
                </a>` : ''}
                <button class="theme-toggle drawer-theme-toggle" aria-label="Toggle theme" style="align-self:center;">
                    <svg class="theme-toggle-icon icon-sun" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round">
                        <circle cx="12" cy="12" r="5"></circle><line x1="12" y1="1" x2="12" y2="3"></line><line x1="12" y1="21" x2="12" y2="23"></line><line x1="4.22" y1="4.22" x2="5.64" y2="5.64"></line><line x1="18.36" y1="18.36" x2="19.78" y2="19.78"></line><line x1="1" y1="12" x2="3" y2="12"></line><line x1="21" y1="12" x2="23" y2="12"></line><line x1="4.22" y1="19.78" x2="5.64" y2="18.36"></line><line x1="18.36" y1="5.64" x2="19.78" y2="4.22"></line>
                    </svg>
                    <svg class="theme-toggle-icon icon-moon" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round">
                        <path d="M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z"></path>
                    </svg>
                </button>
                ${isLoggedIn ? `
                <button class="btn btn-danger btn-full btn-sm" id="drawer-logout">
                    <i data-lucide="log-out" style="width:16px;height:16px;"></i> Logout
                </button>` : ''}
            </div>
        `;

        document.body.appendChild(overlay);
        document.body.appendChild(drawer);

        // Click Events
        const openBtn = document.querySelector('.hamburger-menu');
        const closeBtn = document.getElementById('close-drawer');
        const logoutBtn = document.getElementById('drawer-logout');

        const toggleDrawer = (force) => {
            const isOpen = typeof force === 'boolean' ? force : !drawer.classList.contains('active');
            drawer.classList.toggle('active', isOpen);
            overlay.classList.toggle('active', isOpen);
            document.body.style.overflow = isOpen ? 'hidden' : '';
        };

        if (openBtn) openBtn.onclick = () => toggleDrawer(true);
        closeBtn.onclick = () => toggleDrawer(false);
        overlay.onclick = () => toggleDrawer(false);

        if (logoutBtn) {
            logoutBtn.onclick = () => {
                if (window.AuthManager) AuthManager.logout();
            };
        }

        // Attach theme toggle logic specifically for the drawer if UI_System exists
        const drawerThemeToggle = document.querySelector('.drawer-theme-toggle');
        if (drawerThemeToggle && window.UI_System) {
            drawerThemeToggle.onclick = () => window.UI_System.toggleTheme();
        }

        // Re-init brand in drawer
        this.initSharedElements_BrandOnly(drawer);
        if (window.lucide) lucide.createIcons();

        // Populate items
        this.syncMobileNav();
    },

    syncMobileNav() {
        const navList = document.getElementById('drawer-nav-list');
        if (!navList) return;

        navList.innerHTML = '';

        // Find links in all relevant containers
        const sources = document.querySelectorAll('[data-mobile-nav]:not(.hidden)');
        sources.forEach(source => {
            const links = source.querySelectorAll('a, button:not(.hamburger-menu):not(.theme-toggle)');
            links.forEach(link => {
                // Skip icons, logos, and the explicit logout button (it's in the footer)
                if (link.classList.contains('brand-unified') || link.querySelector('img') || link.id === 'logout-btn') return;

                // Skip Profile since it's already at the bottom of the drawer
                const text = link.textContent.trim();
                if (text.toLowerCase() === 'profile') return;

                const item = document.createElement('a');
                item.href = link.href || 'javascript:void(0)';
                if (link.onclick) item.onclick = link.onclick;
                item.className = 'drawer-nav-item';

                // Keep the icon if it exists, no chevron otherwise
                const icon = link.querySelector('i[data-lucide]');

                item.innerHTML = `
                    ${icon ? icon.outerHTML : ''}
                    <span>${text}</span>
                `;
                navList.appendChild(item);
            });
        });

        if (window.lucide) lucide.createIcons();
    },

    /** Helper for brand-only re-init inside a scoped root element */
    initSharedElements_BrandOnly(root) {
        root.querySelectorAll('[data-unified-brand]').forEach(el => {
            const isPlain = el.hasAttribute('data-brand-plain');
            const link = el.getAttribute('data-brand-link') || 'index.html';
            el.innerHTML = `
                <a href="${link}" class="brand-unified ${isPlain ? 'brand-plain' : ''}">
                    <img src="assets/img/logo.png" alt="OncoDash Logo" style="width:24px; height:24px;">
                    <span class="brand-text" style="font-size:1rem;">OncoDash</span>
                </a>
            `;
        });
    },

    /** Specifically updates the brand extra text without a full re-render if possible */
    updateBrandExtra(text) {
        document.querySelectorAll('[data-unified-brand]').forEach(container => {
            container.setAttribute('data-brand-extra', text);
        });
        this.initSharedElements();
    }
};


/* ============================================================
   5. Sidebar Controller (for Dashboard pages)
   ============================================================ */
const SidebarController = {
    init() {
        const sidebar = document.getElementById('sidebar');
        const overlay = document.getElementById('sidebar-overlay');
        const openBtn = document.getElementById('open-sidebar');
        const closeBtn = document.getElementById('close-sidebar');

        if (!sidebar) return;

        const open = () => {
            sidebar.classList.add('open');
            if (overlay) overlay.classList.add('active');
        };
        const close = () => {
            sidebar.classList.remove('open');
            if (overlay) overlay.classList.remove('active');
        };

        if (openBtn) openBtn.addEventListener('click', open);
        if (closeBtn) closeBtn.addEventListener('click', close);
        if (overlay) overlay.addEventListener('click', close);

        // Close on nav click (mobile)
        sidebar.querySelectorAll('.sidebar-link').forEach(link => {
            link.addEventListener('click', () => {
                if (window.innerWidth < 1024) close();
            });
        });
    }
};


/* ============================================================
   6. Global Initialization
   ============================================================ */
document.addEventListener('DOMContentLoaded', () => {
    // Initialize theme ASAP
    ThemeManager.init();

    // Initialize shared elements (brand, footer)
    UIService.initSharedElements();

    // Initialize sidebar
    SidebarController.init();
});

// Use event delegation for global buttons to handle dynamic elements & duplicate IDs
document.addEventListener('click', (e) => {
    // Theme Toggle
    if (e.target.closest('.theme-toggle, #theme-toggle')) {
        ThemeManager.toggle();
    }

    // Logout
    if (e.target.closest('#logout-btn, .logout-btn, #drawer-logout')) {
        e.preventDefault();
        if (typeof AuthManager !== 'undefined') {
            AuthManager.logout('index.html');
        }
    }
});
