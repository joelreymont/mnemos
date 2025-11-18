// Status bar component

import React from 'react';

interface StatusBarProps {
  isConnected: boolean;
  projectName?: string;
}

export const StatusBar: React.FC<StatusBarProps> = ({
  isConnected,
  projectName,
}) => {
  return (
    <div
      style={{
        borderTop: '1px solid #ddd',
        padding: '0.25rem 0.75rem',
        fontSize: '0.75rem',
        display: 'flex',
        justifyContent: 'space-between',
        alignItems: 'center',
        background: '#f9f9f9',
        color: '#666',
      }}
    >
      <div style={{ display: 'flex', gap: '1rem' }}>
        <span>
          {isConnected ? (
            <>
              <span style={{ color: '#28a745', marginRight: '0.25rem' }}>●</span>
              Connected
            </>
          ) : (
            <>
              <span style={{ color: '#dc3545', marginRight: '0.25rem' }}>●</span>
              Disconnected
            </>
          )}
        </span>
        {projectName && <span>Project: {projectName}</span>}
      </div>
      <div>Hemis v0.1.0</div>
    </div>
  );
};
