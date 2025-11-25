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

const LEVEL_CONFIG = {
  info: {
    icon: Info,
    color: 'text-blue-400',
    bg: '',
    label: 'INFO',
  },
  warn: {
    icon: AlertTriangle,
    color: 'text-yellow-400',
    bg: 'bg-yellow-900/10',
    label: 'WARN',
  },
  error: {
    icon: AlertCircle,
    color: 'text-red-400',
    bg: 'bg-red-900/20',
    label: 'ERROR',
  },
  debug: {
    icon: Bug,
    color: 'text-gray-400',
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
      className="bg-gray-900 border-t border-gray-700 flex flex-col"
      style={{ height: isCollapsed ? 'auto' : height }}
    >
      {/* Resize handle */}
      {!isCollapsed && (
        <div
          className="h-1 bg-gray-700 hover:bg-blue-500 cursor-ns-resize transition-colors"
          onMouseDown={() => setIsResizing(true)}
        />
      )}

      {/* Header */}
      <div className="flex items-center justify-between px-3 py-2 bg-gray-800 border-b border-gray-700">
        <div className="flex items-center gap-3">
          <button
            onClick={onToggleCollapse}
            className="flex items-center gap-1.5 text-gray-400 hover:text-gray-200 text-sm transition-colors"
          >
            {isCollapsed ? (
              <ChevronRight className="w-4 h-4" />
            ) : (
              <ChevronDown className="w-4 h-4" />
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
                      className={cn(
                        'flex items-center gap-1 px-2 py-0.5 text-xs rounded transition-colors',
                        levelFilter.has(level)
                          ? `${config.color} bg-gray-700`
                          : 'text-gray-600 bg-gray-800'
                      )}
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
                className="px-2 py-1 text-xs bg-gray-700 border border-gray-600 rounded text-gray-200 placeholder-gray-500 w-48 focus:outline-none focus:ring-1 focus:ring-blue-500"
              />
            </>
          )}
        </div>

        <div className="flex items-center gap-2">
          <span className="text-xs text-gray-500">{logs.length} entries</span>
          <button
            onClick={onClear}
            className="flex items-center gap-1 text-xs text-gray-400 hover:text-gray-200 px-2 py-1 hover:bg-gray-700 rounded transition-colors"
          >
            <Trash2 className="w-3 h-3" />
            Clear
          </button>
        </div>
      </div>

      {/* Log entries */}
      {!isCollapsed && (
        <div className="flex-1 overflow-y-auto font-mono text-xs">
          {filteredLogs.length === 0 ? (
            <div className="p-4 text-gray-500 text-center">
              {logs.length === 0 ? 'No logs yet' : 'No logs match current filters'}
            </div>
          ) : (
            filteredLogs.map((log) => {
              const config = LEVEL_CONFIG[log.level];
              const Icon = config.icon;
              return (
                <div
                  key={log.id}
                  className={cn(
                    'px-3 py-1 border-b border-gray-800 hover:bg-gray-800/50 flex items-start gap-2',
                    config.bg
                  )}
                >
                  <span className="text-gray-500 flex-shrink-0">{formatTime(log.timestamp)}</span>
                  <span className={cn('flex items-center gap-1 flex-shrink-0', config.color)}>
                    <Icon className="w-3 h-3" />
                  </span>
                  <span className="text-purple-400 flex-shrink-0">[{log.source}]</span>
                  <span className="text-gray-200 break-all">{log.message}</span>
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
