// Status bar component

import React from 'react';
import { cursorColors } from '../theme/cursor';

interface StatusBarProps {
  isConnected: boolean;
  projectName?: string;
}

export const StatusBar: React.FC<StatusBarProps> = ({
  isConnected,
  projectName,
}) => {
  const indicatorColor = isConnected ? cursorColors.success : cursorColors.error;

  return (
    <div
      style={{
        borderTop: `1px solid ${cursorColors.border}`,
        padding: '0.25rem 0.75rem',
        fontSize: '0.75rem',
        display: 'flex',
        justifyContent: 'space-between',
        alignItems: 'center',
        background: cursorColors.statusBarBg,
        color: cursorColors.textSecondary,
      }}
    >
      <div style={{ display: 'flex', gap: '1rem' }}>
        <span>
          <span
            style={{
              display: 'inline-block',
              width: 8,
              height: 8,
              borderRadius: '50%',
              backgroundColor: indicatorColor,
              marginRight: 6,
            }}
          />
          {isConnected ? 'Connected' : 'Disconnected'}
        </span>
        {projectName && <span>Project: {projectName}</span>}
      </div>
      <div>Hemis v0.1.0</div>
    </div>
  );
};
