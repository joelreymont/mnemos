import React from 'react';
import { ChevronRight } from 'lucide-react';
import { cursorColors as colors } from '../theme/cursor';

interface BreadcrumbProps {
  path: string;
  onNavigate?: (path: string) => void;
}

export const Breadcrumb: React.FC<BreadcrumbProps> = ({ path, onNavigate }) => {
  if (!path) {
    return null;
  }

  const parts = path.split('/').filter(Boolean);

  return (
    <div
      className="flex items-center gap-0.5 px-3 overflow-x-auto"
      style={{
        height: '22px',
        backgroundColor: colors.editorBg,
        borderBottom: `1px solid ${colors.border}`,
      }}
    >
      {parts.map((part, index) => {
        const isLast = index === parts.length - 1;
        const pathToHere = parts.slice(0, index + 1).join('/');

        return (
          <React.Fragment key={pathToHere}>
            <button
              className="text-[12px] whitespace-nowrap px-1 rounded transition-colors"
              style={{
                color: isLast ? colors.textPrimary : colors.textSecondary,
              }}
              onMouseEnter={(e) => {
                e.currentTarget.style.backgroundColor = colors.listHover;
              }}
              onMouseLeave={(e) => {
                e.currentTarget.style.backgroundColor = 'transparent';
              }}
              onClick={() => onNavigate?.(pathToHere)}
            >
              {part}
            </button>
            {!isLast && (
              <ChevronRight
                className="w-3 h-3 flex-shrink-0"
                style={{ color: colors.textMuted }}
              />
            )}
          </React.Fragment>
        );
      })}
    </div>
  );
};
