/**
 * Theme hook for Hemis UI
 *
 * Provides theme management with:
 * - Light and dark themes
 * - System preference detection
 * - Persistence to localStorage
 * - CSS variable injection
 */

import { useState, useEffect, useCallback } from 'react';

export type Theme = 'light' | 'dark' | 'system';
export type ResolvedTheme = 'light' | 'dark';

interface ThemeColors {
  // Background
  bgPrimary: string;
  bgSecondary: string;
  bgTertiary: string;
  bgHover: string;
  bgActive: string;

  // Text
  textPrimary: string;
  textSecondary: string;
  textTertiary: string;
  textInverse: string;

  // Border
  borderColor: string;
  borderHover: string;

  // Accent
  primaryColor: string;
  primaryHover: string;
  primaryActive: string;

  // Semantic
  successColor: string;
  warningColor: string;
  errorColor: string;
  infoColor: string;

  // Editor
  editorBg: string;
  editorFg: string;
  editorSelection: string;
  editorLineHighlight: string;

  // Syntax highlighting (for Monaco)
  syntaxComment: string;
  syntaxKeyword: string;
  syntaxString: string;
  syntaxNumber: string;
  syntaxFunction: string;
}

const lightTheme: ThemeColors = {
  bgPrimary: '#ffffff',
  bgSecondary: '#f9fafb',
  bgTertiary: '#f3f4f6',
  bgHover: '#f3f4f6',
  bgActive: '#e5e7eb',

  textPrimary: '#1f2937',
  textSecondary: '#6b7280',
  textTertiary: '#9ca3af',
  textInverse: '#ffffff',

  borderColor: '#e5e7eb',
  borderHover: '#d1d5db',

  primaryColor: '#4f46e5',
  primaryHover: '#4338ca',
  primaryActive: '#3730a3',

  successColor: '#10b981',
  warningColor: '#f59e0b',
  errorColor: '#ef4444',
  infoColor: '#3b82f6',

  editorBg: '#ffffff',
  editorFg: '#1f2937',
  editorSelection: '#dbeafe',
  editorLineHighlight: '#f9fafb',

  syntaxComment: '#6b7280',
  syntaxKeyword: '#7c3aed',
  syntaxString: '#059669',
  syntaxNumber: '#dc2626',
  syntaxFunction: '#2563eb',
};

const darkTheme: ThemeColors = {
  bgPrimary: '#1f2937',
  bgSecondary: '#111827',
  bgTertiary: '#374151',
  bgHover: '#374151',
  bgActive: '#4b5563',

  textPrimary: '#f9fafb',
  textSecondary: '#d1d5db',
  textTertiary: '#9ca3af',
  textInverse: '#1f2937',

  borderColor: '#374151',
  borderHover: '#4b5563',

  primaryColor: '#6366f1',
  primaryHover: '#818cf8',
  primaryActive: '#a5b4fc',

  successColor: '#34d399',
  warningColor: '#fbbf24',
  errorColor: '#f87171',
  infoColor: '#60a5fa',

  editorBg: '#111827',
  editorFg: '#f9fafb',
  editorSelection: '#1e3a8a',
  editorLineHighlight: '#1f2937',

  syntaxComment: '#9ca3af',
  syntaxKeyword: '#c084fc',
  syntaxString: '#6ee7b7',
  syntaxNumber: '#fca5a5',
  syntaxFunction: '#93c5fd',
};

const STORAGE_KEY = 'hemis-theme';

/**
 * Get system theme preference
 */
function getSystemTheme(): ResolvedTheme {
  if (typeof window === 'undefined') return 'light';

  return window.matchMedia('(prefers-color-scheme: dark)').matches
    ? 'dark'
    : 'light';
}

/**
 * Apply theme colors as CSS variables
 */
function applyTheme(theme: ResolvedTheme) {
  const colors = theme === 'dark' ? darkTheme : lightTheme;
  const root = document.documentElement;

  Object.entries(colors).forEach(([key, value]) => {
    // Convert camelCase to kebab-case
    const cssVar = key.replace(/([A-Z])/g, '-$1').toLowerCase();
    root.style.setProperty(`--${cssVar}`, value);
  });

  // Update data attribute for CSS selectors
  root.setAttribute('data-theme', theme);
}

/**
 * Main theme hook
 */
export function useTheme() {
  const [theme, setTheme] = useState<Theme>(() => {
    // Load from localStorage or default to 'system'
    if (typeof window === 'undefined') return 'system';

    const stored = localStorage.getItem(STORAGE_KEY);
    return (stored as Theme) || 'system';
  });

  const [resolvedTheme, setResolvedTheme] = useState<ResolvedTheme>(() => {
    if (theme === 'system') {
      return getSystemTheme();
    }
    return theme as ResolvedTheme;
  });

  // Listen to system theme changes
  useEffect(() => {
    if (theme !== 'system') return;

    const mediaQuery = window.matchMedia('(prefers-color-scheme: dark)');

    const handleChange = (e: MediaQueryListEvent) => {
      setResolvedTheme(e.matches ? 'dark' : 'light');
    };

    mediaQuery.addEventListener('change', handleChange);
    return () => mediaQuery.removeEventListener('change', handleChange);
  }, [theme]);

  // Apply theme colors
  useEffect(() => {
    applyTheme(resolvedTheme);
  }, [resolvedTheme]);

  // Update resolved theme when theme changes
  useEffect(() => {
    if (theme === 'system') {
      setResolvedTheme(getSystemTheme());
    } else {
      setResolvedTheme(theme as ResolvedTheme);
    }
  }, [theme]);

  const setAndStoreTheme = useCallback((newTheme: Theme) => {
    setTheme(newTheme);
    localStorage.setItem(STORAGE_KEY, newTheme);
  }, []);

  const toggleTheme = useCallback(() => {
    const current = resolvedTheme;
    const next: Theme = current === 'dark' ? 'light' : 'dark';
    setAndStoreTheme(next);
  }, [resolvedTheme, setAndStoreTheme]);

  return {
    theme,
    resolvedTheme,
    setTheme: setAndStoreTheme,
    toggleTheme,
    isDark: resolvedTheme === 'dark',
    isLight: resolvedTheme === 'light',
  };
}

/**
 * Get Monaco editor theme based on current theme
 */
export function getMonacoTheme(theme: ResolvedTheme): string {
  return theme === 'dark' ? 'vs-dark' : 'vs';
}

/**
 * Get theme colors for external use
 */
export function getThemeColors(theme: ResolvedTheme): ThemeColors {
  return theme === 'dark' ? darkTheme : lightTheme;
}
