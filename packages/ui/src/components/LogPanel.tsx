import React, { useEffect, useRef, useState } from 'react';
import {
  ChevronRight,
  ChevronDown,
  Trash2,
  AlertCircle,
  AlertTriangle,
  Info,
  Bug,
  Terminal,
} from 'lucide-react';
import { cn } from '../lib/utils';

export interface LogEntry {
  id: number;
  timestamp: Date;
  level: 'info' | 'warn' | 'error' | 'debug';
  source: string;
  message: string;
}

interface LogPanelProps {
  logs: LogEntry[];
  isCollapsed: boolean;
  onToggleCollapse: () => void;
  onClear: () => void;
  height: number;
  onResize: (height: number) => void;
}

// Cursor Dark Anysphere colors
const colors = {
  panelBg: '#141414',
  editorBg: '#181818',
  headerBg: '#141414',
  border: '#E4E4E413',
  text: '#E4E4E4EB',
  textMuted: '#E4E4E48D',
  textDimmed: '#E4E4E442',
  info: '#007FD4',
  warn: '#F1B467',
  error: '#E34671',
  debug: '#E4E4E45E',
  source: '#B48EAD',
  listHover: '#E4E4E41A',
  listActive: '#0E639C',
  inputBg: '#E4E4E40A',
  buttonBg: '#E4E4E41A',
  buttonHover: '#E4E4E42E',
};

const LEVEL_CONFIG = {
  info: {
    icon: Info,
    color: colors.info,
    bg: '',
    label: 'INFO',
  },
  warn: {
    icon: AlertTriangle,
    color: colors.warn,
    bg: 'rgba(204, 167, 0, 0.1)',
    label: 'WARN',
  },
  error: {
    icon: AlertCircle,
    color: colors.error,
    bg: 'rgba(241, 76, 76, 0.1)',
    label: 'ERROR',
  },
  debug: {
    icon: Bug,
    color: colors.debug,
    bg: '',
    label: 'DEBUG',
  },
};

export const LogPanel: React.FC<LogPanelProps> = ({
  logs,
  isCollapsed,
  onToggleCollapse,
  onClear,
  height,
  onResize,
}) => {
  const logsEndRef = useRef<HTMLDivElement>(null);
  const [isResizing, setIsResizing] = useState(false);
  const [filter, setFilter] = useState<string>('');
  const [levelFilter, setLevelFilter] = useState<Set<string>>(new Set(['info', 'warn', 'error', 'debug']));

  // Auto-scroll to bottom when new logs arrive
  useEffect(() => {
    if (!isCollapsed && logsEndRef.current) {
      logsEndRef.current.scrollIntoView({ behavior: 'smooth' });
    }
  }, [logs, isCollapsed]);

  // Handle resize
  useEffect(() => {
    if (!isResizing) return;

    const handleMouseMove = (e: MouseEvent) => {
      const newHeight = Math.max(100, Math.min(500, window.innerHeight - e.clientY));
      onResize(newHeight);
    };

    const handleMouseUp = () => {
      setIsResizing(false);
    };

    document.addEventListener('mousemove', handleMouseMove);
    document.addEventListener('mouseup', handleMouseUp);

    return () => {
      document.removeEventListener('mousemove', handleMouseMove);
      document.removeEventListener('mouseup', handleMouseUp);
    };
  }, [isResizing, onResize]);

  const filteredLogs = logs.filter(log => {
    if (!levelFilter.has(log.level)) return false;
    if (filter && !log.message.toLowerCase().includes(filter.toLowerCase())) return false;
    return true;
  });

  const toggleLevel = (level: string) => {
    const newFilter = new Set(levelFilter);
    if (newFilter.has(level)) {
      newFilter.delete(level);
    } else {
      newFilter.add(level);
    }
    setLevelFilter(newFilter);
  };

  const formatTime = (date: Date) => {
    return date.toLocaleTimeString('en-US', { hour12: false, hour: '2-digit', minute: '2-digit', second: '2-digit' });
  };

  return (
    <div
      className="flex flex-col"
      style={{
        height: isCollapsed ? 'auto' : height,
        backgroundColor: colors.panelBg,
        borderTop: `1px solid ${colors.border}`,
      }}
    >
      {/* Resize handle - VS Code sash style */}
      {!isCollapsed && (
        <div
          className="h-[4px] cursor-ns-resize transition-colors hover:bg-[#007fd4]"
          style={{ backgroundColor: 'transparent' }}
          onMouseDown={() => setIsResizing(true)}
        />
      )}

      {/* Header - VS Code panel header style */}
      <div
        className="flex items-center justify-between px-3 h-[35px]"
        style={{ backgroundColor: colors.headerBg }}
      >
        <div className="flex items-center gap-3">
          <button
            onClick={onToggleCollapse}
            className="flex items-center gap-1.5 text-[13px] transition-colors hover:opacity-80"
            style={{ color: colors.text }}
          >
            {isCollapsed ? (
              <ChevronRight className="w-4 h-4" strokeWidth={1} />
            ) : (
              <ChevronDown className="w-4 h-4" strokeWidth={1} />
            )}
            <Terminal className="w-4 h-4" />
            <span>Output</span>
          </button>

          {!isCollapsed && (
            <>
              {/* Level filters */}
              <div className="flex items-center gap-1 ml-4">
                {(['info', 'warn', 'error', 'debug'] as const).map(level => {
                  const config = LEVEL_CONFIG[level];
                  const Icon = config.icon;
                  return (
                    <button
                      key={level}
                      onClick={() => toggleLevel(level)}
                      className="flex items-center gap-1 px-2 py-0.5 text-[11px] rounded transition-colors"
                      style={{
                        color: levelFilter.has(level) ? config.color : colors.textMuted,
                        backgroundColor: levelFilter.has(level) ? colors.buttonBg : 'transparent',
                      }}
                    >
                      <Icon className="w-3 h-3" />
                      {config.label}
                    </button>
                  );
                })}
              </div>

              {/* Search */}
              <input
                type="text"
                placeholder="Filter logs..."
                value={filter}
                onChange={(e) => setFilter(e.target.value)}
                className="px-2 py-1 text-[12px] rounded w-48 focus:outline-none border"
                style={{
                  backgroundColor: colors.inputBg,
                  color: colors.text,
                  borderColor: colors.border,
                }}
              />
            </>
          )}
        </div>

        <div className="flex items-center gap-2">
          <span className="text-[11px]" style={{ color: colors.textMuted }}>{logs.length} entries</span>
          <button
            onClick={onClear}
            className="flex items-center gap-1 text-[11px] px-2 py-1 rounded transition-colors"
            style={{ color: colors.textMuted }}
            onMouseEnter={(e) => e.currentTarget.style.backgroundColor = colors.buttonHover}
            onMouseLeave={(e) => e.currentTarget.style.backgroundColor = 'transparent'}
          >
            <Trash2 className="w-3 h-3" />
            Clear
          </button>
        </div>
      </div>

      {/* Log entries */}
      {!isCollapsed && (
        <div className="flex-1 overflow-y-auto font-mono text-[12px]" style={{ backgroundColor: colors.panelBg }}>
          {filteredLogs.length === 0 ? (
            <div className="p-4 text-center" style={{ color: colors.textMuted }}>
              {logs.length === 0 ? 'No logs yet' : 'No logs match current filters'}
            </div>
          ) : (
            filteredLogs.map((log) => {
              const config = LEVEL_CONFIG[log.level];
              const Icon = config.icon;
              return (
                <div
                  key={log.id}
                  className="px-3 py-[2px] flex items-start gap-2"
                  style={{ backgroundColor: config.bg || 'transparent' }}
                  onMouseEnter={(e) => e.currentTarget.style.backgroundColor = colors.listHover}
                  onMouseLeave={(e) => e.currentTarget.style.backgroundColor = config.bg || 'transparent'}
                >
                  <span style={{ color: colors.textMuted }} className="flex-shrink-0">{formatTime(log.timestamp)}</span>
                  <span className="flex items-center gap-1 flex-shrink-0" style={{ color: config.color }}>
                    <Icon className="w-3 h-3" />
                  </span>
                  <span style={{ color: colors.source }} className="flex-shrink-0">[{log.source}]</span>
                  <span style={{ color: colors.text }} className="break-all">{log.message}</span>
                </div>
              );
            })
          )}
          <div ref={logsEndRef} />
        </div>
      )}
    </div>
  );
};
