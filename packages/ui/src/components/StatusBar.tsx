import React from 'react';
import { GitBranch, AlertCircle, AlertTriangle, Info, Bell } from 'lucide-react';
import { cursorColors as colors } from '../theme/cursor';

interface StatusBarProps {
  isConnected: boolean;
  projectName?: string;
  currentFile?: string;
  line?: number;
  column?: number;
  encoding?: string;
  language?: string;
  indentation?: string;
  lineEnding?: string;
  gitBranch?: string;
  problems?: { errors: number; warnings: number };
}

export const StatusBar: React.FC<StatusBarProps> = ({
  isConnected,
  projectName,
  currentFile,
  line = 1,
  column = 1,
  encoding = 'UTF-8',
  language,
  indentation = 'Spaces: 2',
  lineEnding = 'LF',
  gitBranch,
  problems = { errors: 0, warnings: 0 },
}) => {
  const indicatorColor = isConnected ? colors.success : colors.error;

  // Derive language from file extension if not provided
  const derivedLanguage = language || (currentFile ? getLanguageFromFile(currentFile) : 'Plain Text');

  return (
    <div
      style={{
        height: '22px',
        borderTop: `1px solid ${colors.border}`,
        padding: '0 10px',
        fontSize: '12px',
        lineHeight: '22px',
        display: 'flex',
        justifyContent: 'space-between',
        alignItems: 'center',
        background: colors.statusBarBg,
        color: colors.textSecondary,
      }}
    >
      {/* Left section */}
      <div style={{ display: 'flex', alignItems: 'center', gap: '10px' }}>
        {/* Git branch */}
        {gitBranch && (
          <StatusItem>
            <GitBranch className="w-[14px] h-[14px]" />
            <span>{gitBranch}</span>
          </StatusItem>
        )}

        {/* Problems */}
        <StatusItem>
          <AlertCircle className="w-[14px] h-[14px]" style={{ color: problems.errors > 0 ? colors.error : undefined }} />
          <span>{problems.errors}</span>
          <AlertTriangle className="w-[14px] h-[14px] ml-1" style={{ color: problems.warnings > 0 ? colors.warning : undefined }} />
          <span>{problems.warnings}</span>
        </StatusItem>

        {/* Connection status */}
        <StatusItem>
          <span
            style={{
              display: 'inline-block',
              width: 8,
              height: 8,
              borderRadius: '50%',
              backgroundColor: indicatorColor,
            }}
          />
          <span>{isConnected ? 'Connected' : 'Disconnected'}</span>
        </StatusItem>
      </div>

      {/* Right section */}
      <div style={{ display: 'flex', alignItems: 'center', gap: '10px' }}>
        {/* Line and column */}
        <StatusItem>
          Ln {line}, Col {column}
        </StatusItem>

        {/* Indentation */}
        <StatusItem>{indentation}</StatusItem>

        {/* Encoding */}
        <StatusItem>{encoding}</StatusItem>

        {/* Line ending */}
        <StatusItem>{lineEnding}</StatusItem>

        {/* Language */}
        <StatusItem>{derivedLanguage}</StatusItem>

        {/* Notifications */}
        <StatusItem>
          <Bell className="w-[14px] h-[14px]" />
        </StatusItem>
      </div>
    </div>
  );
};

// Helper component for status bar items
const StatusItem: React.FC<{ children: React.ReactNode }> = ({ children }) => (
  <div
    className="flex items-center gap-1 px-1 rounded cursor-pointer transition-colors"
    style={{ height: '18px' }}
    onMouseEnter={(e) => {
      e.currentTarget.style.backgroundColor = colors.listHover;
    }}
    onMouseLeave={(e) => {
      e.currentTarget.style.backgroundColor = 'transparent';
    }}
  >
    {children}
  </div>
);

// Helper function to derive language from filename
function getLanguageFromFile(filename: string): string {
  const ext = filename.split('.').pop()?.toLowerCase();
  const languageMap: Record<string, string> = {
    ts: 'TypeScript',
    tsx: 'TypeScript React',
    js: 'JavaScript',
    jsx: 'JavaScript React',
    py: 'Python',
    rb: 'Ruby',
    go: 'Go',
    rs: 'Rust',
    java: 'Java',
    c: 'C',
    cpp: 'C++',
    h: 'C Header',
    hpp: 'C++ Header',
    css: 'CSS',
    scss: 'SCSS',
    less: 'Less',
    html: 'HTML',
    json: 'JSON',
    yaml: 'YAML',
    yml: 'YAML',
    md: 'Markdown',
    sql: 'SQL',
    sh: 'Shell Script',
    bash: 'Bash',
    lisp: 'Common Lisp',
    el: 'Emacs Lisp',
    clj: 'Clojure',
    swift: 'Swift',
    kt: 'Kotlin',
    xml: 'XML',
    toml: 'TOML',
  };
  return languageMap[ext || ''] || 'Plain Text';
}
