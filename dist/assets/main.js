// The page has no server: Arizona's static client runs its event attributes
// (the theme switch, the tabs, the dialog, copy, Picture-in-Picture) in the
// browser.
import { hooks, setAll, start } from './arizona-static.min.js';

const THEME_KEY = 'arizona-theme';

// Pop-out needs Document Picture-in-Picture, which only some browsers have.
hooks.NeedsPip = {
    mounted() {
        if (!('documentPictureInPicture' in window)) this.el.hidden = true;
    },
};

// A page swapped in by `az_navigate` is new markup: give it the saved theme and
// highlight its code, as a load does.
let swapped = false;
hooks.Page = {
    mounted() {
        followChoices(this.el);
        if (swapped) {
            applySavedTheme();
            globalThis.Prism?.highlightAllUnder(this.el);
        }
        swapped = true;
    },
};

hooks.Choices = {
    mounted() {
        followChoices(this.el);
    },
};

// The example's tabs: the arrow keys move between them, and only the one shown is
// in the Tab order.
hooks.Tabs = {
    mounted() {
        followChoices(this.el);
        this.el.addEventListener('keydown', (e) => {
            // With a modifier the keys are the browser's: Alt+Left is Back.
            if (e.altKey || e.ctrlKey || e.metaKey || e.shiftKey) return;
            const tabs = [...this.el.querySelectorAll('[role=tab]')];
            const at = tabs.indexOf(e.target);
            const to = {
                ArrowLeft: at - 1,
                ArrowRight: at + 1,
                Home: 0,
                End: tabs.length - 1,
            }[e.key];
            if (at < 0 || to === undefined) return;
            e.preventDefault();
            const tab = tabs.at(to % tabs.length);
            tab.focus();
            tab.click();
        });
    },
};

// Tells assistive technology which button is the active choice, as the stylesheet
// shows it: from the `data-tab` and `data-theme` the buttons set.
function followChoices(el) {
    const mark = () => {
        for (const button of el.querySelectorAll('[data-choice], [data-theme-choice]')) {
            const { choice, themeChoice } = button.dataset;
            const owner = button.closest(choice ? '[data-tab]' : '[data-theme]');
            const active = choice
                ? owner.dataset.tab === choice
                : owner.dataset.theme === themeChoice;
            if (button.getAttribute('role') === 'tab') {
                button.setAttribute('aria-selected', String(active));
                button.tabIndex = active ? 0 : -1;
            } else {
                button.setAttribute('aria-pressed', String(active));
            }
        }
    };
    mark();
    new MutationObserver(mark).observe(el, { attributeFilter: ['data-tab', 'data-theme'] });
}

// Each copy button's timer, so a second copy shows "Copied" for its whole time.
const copied = new Map();
document.addEventListener('arizona:copied', (e) => {
    const { id } = /** @type {CustomEvent} */ (e).detail;
    const button = document.getElementById(id);
    clearTimeout(copied.get(id));
    copied.set(
        id,
        setTimeout(() => button?.removeAttribute('data-copied'), 2000),
    );
});

start();

// The switch only sets the page's `theme` slot; remembering the choice across
// visits is this script's job, from the event the switch dispatches.
function applySavedTheme() {
    try {
        const saved = localStorage.getItem(THEME_KEY);
        if (saved) setAll('theme', saved);
    } catch {
        // Storage blocked: the page keeps following the OS.
    }
}
applySavedTheme();
document.addEventListener('arizona:theme', (e) => {
    try {
        localStorage.setItem(THEME_KEY, /** @type {CustomEvent} */ (e).detail.theme);
    } catch {
        // Storage blocked: the choice lasts for this visit.
    }
});
