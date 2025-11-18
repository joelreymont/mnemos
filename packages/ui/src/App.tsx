import React from 'react';
import { useConnection } from './hooks/useConnection';
import { useProject } from './hooks/useProject';
import { useConversation } from './hooks/useConversation';
import { ConversationPanel } from './components/ConversationPanel';
import { StatusBar } from './components/StatusBar';

export const App: React.FC = () => {
  const { isConnected, isConnecting, error, api } = useConnection();
  const { project, openProject } = useProject(api);
  const { messages, isLoading, sendMessage, clearConversation } = useConversation(api);

  return (
    <div style={{ display: 'flex', flexDirection: 'column', height: '100vh', fontFamily: 'system-ui, sans-serif' }}>
      {/* Header */}
      <header
        style={{
          borderBottom: '2px solid #007bff',
          padding: '0.75rem 1rem',
          background: 'white',
          boxShadow: '0 1px 3px rgba(0,0,0,0.1)',
        }}
      >
        <h1 style={{ fontSize: '1.25rem', fontWeight: 600, margin: 0, color: '#007bff' }}>
          Hemis
        </h1>
        <p style={{ fontSize: '0.8rem', opacity: 0.7, margin: '0.25rem 0 0 0' }}>
          Second brain for your codebase
        </p>
      </header>

      {/* Main Content */}
      <div style={{ display: 'flex', flex: 1, overflow: 'hidden' }}>
        {/* Sidebar */}
        <aside style={{ width: '260px', borderRight: '1px solid #ddd', padding: '0.75rem', overflowY: 'auto' }}>
          <h2 style={{ fontSize: '0.9rem', fontWeight: 600, marginBottom: '0.75rem' }}>
            Project
          </h2>

          {!project ? (
            <div>
              <p style={{ fontSize: '0.85rem', opacity: 0.7, marginBottom: '0.5rem' }}>
                No project open
              </p>
              <button
                onClick={() => openProject('/path/to/project')}
                disabled={!isConnected}
                style={{
                  width: '100%',
                  padding: '0.5rem',
                  border: '1px solid #007bff',
                  borderRadius: 4,
                  background: isConnected ? '#007bff' : '#ccc',
                  color: 'white',
                  cursor: isConnected ? 'pointer' : 'not-allowed',
                  fontSize: '0.85rem',
                }}
              >
                Open Project
              </button>
            </div>
          ) : (
            <div>
              <div
                style={{
                  padding: '0.5rem',
                  background: '#f5f5f5',
                  borderRadius: 4,
                  marginBottom: '0.75rem',
                }}
              >
                <div style={{ fontSize: '0.85rem', fontWeight: 500 }}>
                  {project.name}
                </div>
                <div style={{ fontSize: '0.75rem', opacity: 0.6, marginTop: '0.25rem' }}>
                  {project.path}
                </div>
                {project.files !== undefined && (
                  <div style={{ fontSize: '0.75rem', opacity: 0.6, marginTop: '0.25rem' }}>
                    {project.files} files indexed
                  </div>
                )}
              </div>

              <div style={{ fontSize: '0.85rem', opacity: 0.7 }}>
                File tree (coming soon)
              </div>
            </div>
          )}

          <hr style={{ margin: '1rem 0', border: 'none', borderTop: '1px solid #ddd' }} />

          <h2 style={{ fontSize: '0.9rem', fontWeight: 600, marginBottom: '0.75rem' }}>
            Quick Actions
          </h2>
          <div style={{ display: 'flex', flexDirection: 'column', gap: '0.5rem' }}>
            <button
              onClick={() => sendMessage('list tools')}
              disabled={!isConnected}
              style={{
                padding: '0.5rem',
                border: '1px solid #ddd',
                borderRadius: 4,
                background: 'white',
                cursor: isConnected ? 'pointer' : 'not-allowed',
                fontSize: '0.85rem',
                textAlign: 'left',
              }}
            >
              List Tools
            </button>
            <button
              onClick={() => sendMessage('project info')}
              disabled={!isConnected || !project}
              style={{
                padding: '0.5rem',
                border: '1px solid #ddd',
                borderRadius: 4,
                background: 'white',
                cursor: isConnected && project ? 'pointer' : 'not-allowed',
                fontSize: '0.85rem',
                textAlign: 'left',
              }}
            >
              Project Info
            </button>
          </div>
        </aside>

        {/* Main Area */}
        <main style={{ flex: 1, display: 'flex', flexDirection: 'column', overflow: 'hidden' }}>
          {error && (
            <div
              style={{
                padding: '0.75rem',
                background: '#fee',
                borderBottom: '1px solid #fdd',
                color: '#c33',
                fontSize: '0.85rem',
              }}
            >
              Error: {error.message}
            </div>
          )}

          {!isConnected && (
            <div
              style={{
                padding: '0.75rem',
                background: '#fef3cd',
                borderBottom: '1px solid #ffeaa7',
                color: '#856404',
                fontSize: '0.85rem',
                display: 'flex',
                alignItems: 'center',
                gap: '0.5rem',
              }}
            >
              {isConnecting ? (
                <>
                  <span>Connecting to backend...</span>
                  <div
                    style={{
                      width: 16,
                      height: 16,
                      border: '2px solid #856404',
                      borderTopColor: 'transparent',
                      borderRadius: '50%',
                      animation: 'spin 1s linear infinite',
                    }}
                  />
                </>
              ) : (
                <>
                  <span>Not connected to backend. Make sure the server is running.</span>
                </>
              )}
            </div>
          )}

          <div style={{ flex: 1, display: 'flex', overflow: 'hidden' }}>
            {/* Code/Content Area */}
            <section style={{ flex: 2, borderRight: '1px solid #eee', padding: '0.75rem', overflowY: 'auto' }}>
              <h2 style={{ fontSize: '0.9rem', marginBottom: '0.5rem', opacity: 0.7 }}>
                Code Viewer
              </h2>
              <div
                style={{
                  border: '1px solid #eee',
                  borderRadius: 4,
                  padding: '0.75rem',
                  fontFamily: 'monospace',
                  fontSize: 12,
                  background: '#fafafa',
                  minHeight: 200,
                }}
              >
                {`; Code viewer will be here
; Select a file from the file tree to view its contents
;
; Features coming soon:
; - Syntax highlighting
; - Line numbers
; - Search in file
; - Symbol navigation`}
              </div>
            </section>

            {/* Conversation/Chat Area */}
            <section style={{ flex: 1, display: 'flex', flexDirection: 'column', minWidth: 320, maxWidth: 480 }}>
              <ConversationPanel
                messages={messages}
                isLoading={isLoading}
                onSendMessage={sendMessage}
                onClear={clearConversation}
              />
            </section>
          </div>
        </main>
      </div>

      {/* Status Bar */}
      <StatusBar isConnected={isConnected} projectName={project?.name} />

      {/* Add spin animation */}
      <style>{`
        @keyframes spin {
          to { transform: rotate(360deg); }
        }
      `}</style>
    </div>
  );
};
