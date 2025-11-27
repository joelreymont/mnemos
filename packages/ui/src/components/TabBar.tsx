import React from 'react';
import { X } from 'lucide-react';
import { cursorColors as colors } from '../theme/cursor';

export interface OpenFile {
  path: string;
  name: string;
  isDirty?: boolean;
}

interface TabBarProps {
  openFiles: OpenFile[];
  activeFile: string | null;
  onSelectFile: (path: string) => void;
  onCloseFile: (path: string) => void;
}

export const TabBar: React.FC<TabBarProps> = ({
  openFiles,
  activeFile,
  onSelectFile,
  onCloseFile,
}) => {
  if (openFiles.length === 0) {
    return null;
  }

  return (
    <div
      className="flex items-center overflow-x-auto"
      style={{
        height: '35px',
        backgroundColor: colors.sidebarBg,
        borderBottom: `1px solid ${colors.border}`,
      }}
    >
      {openFiles.map((file) => {
        const isActive = file.path === activeFile;
        return (
          <div
            key={file.path}
            className="flex items-center gap-2 px-3 cursor-pointer group relative"
            style={{
              height: '35px',
              backgroundColor: isActive ? colors.tabActive : colors.tabInactive,
              borderRight: `1px solid ${colors.border}`,
              color: isActive ? colors.textPrimary : colors.textSecondary,
            }}
            onClick={() => onSelectFile(file.path)}
          >
            {/* Active indicator */}
            {isActive && (
              <div
                className="absolute top-0 left-0 right-0 h-[1px]"
                style={{ backgroundColor: colors.accent }}
              />
            )}

            <span className="text-[13px] whitespace-nowrap">
              {file.name}
              {file.isDirty && <span className="ml-1">•</span>}
            </span>

            <button
              className="p-0.5 rounded opacity-0 group-hover:opacity-100 transition-opacity"
              style={{
                color: colors.textMuted,
              }}
              onMouseEnter={(e) => e.currentTarget.style.backgroundColor = colors.listHover}
              onMouseLeave={(e) => e.currentTarget.style.backgroundColor = 'transparent'}
              onClick={(e) => {
                e.stopPropagation();
                onCloseFile(file.path);
              }}
            >
              <X className="w-4 h-4" />
            </button>
          </div>
        );
      })}
    </div>
  );
};
