// Conversation panel for chatting with AI

import React, { useState, useRef, useEffect } from 'react';
import type { Message } from '../hooks/useConversation';
import { cursorColors } from '../theme/cursor';

interface ConversationPanelProps {
  messages: Message[];
  isLoading: boolean;
  onSendMessage: (content: string) => void;
  onClear: () => void;
}

export const ConversationPanel: React.FC<ConversationPanelProps> = ({
  messages,
  isLoading,
  onSendMessage,
  onClear,
}) => {
  const [input, setInput] = useState('');
  const messagesEndRef = useRef<HTMLDivElement>(null);

  // Auto-scroll to bottom when new messages arrive
  useEffect(() => {
    messagesEndRef.current?.scrollIntoView({ behavior: 'smooth' });
  }, [messages]);

  const handleSubmit = (e: React.FormEvent) => {
    e.preventDefault();
    if (input.trim() && !isLoading) {
      onSendMessage(input);
      setInput('');
    }
  };

  return (
    <div
      style={{
        display: 'flex',
        flexDirection: 'column',
        height: '100%',
        backgroundColor: cursorColors.panelBg,
        color: cursorColors.textPrimary,
      }}
    >
      {/* Header */}
      <div
        style={{
          borderBottom: `1px solid ${cursorColors.border}`,
          padding: '0.5rem 0.75rem',
          display: 'flex',
          justifyContent: 'space-between',
          alignItems: 'center',
          background: cursorColors.titleBarBg,
        }}
      >
        <h2 style={{ fontSize: '0.9rem', fontWeight: 600, margin: 0, color: cursorColors.textPrimary }}>
          Conversation
        </h2>
        <button
          onClick={onClear}
          style={{
            fontSize: '0.8rem',
            padding: '0.25rem 0.5rem',
            border: `1px solid ${cursorColors.border}`,
            borderRadius: 4,
            background: cursorColors.listActive,
            cursor: 'pointer',
            color: cursorColors.textPrimary,
          }}
        >
          Clear
        </button>
      </div>

      {/* Messages */}
      <div
        style={{
          flex: 1,
          overflowY: 'auto',
          padding: '0.75rem',
          display: 'flex',
          flexDirection: 'column',
          gap: '0.75rem',
          background: cursorColors.panelBg,
        }}
      >
        {messages.length === 0 ? (
          <div style={{ opacity: 0.6, fontSize: '0.85rem', textAlign: 'center', marginTop: '2rem', color: cursorColors.textSecondary }}>
            Start a conversation by asking a question about your code.
          </div>
        ) : (
          messages.map((msg) => (
            <div
              key={msg.id}
              style={{
                alignSelf: msg.role === 'user' ? 'flex-end' : 'flex-start',
                maxWidth: '85%',
              }}
            >
              <div
                style={{
                  padding: '0.5rem 0.75rem',
                  borderRadius: 8,
                  fontSize: '0.85rem',
                  background: msg.role === 'user' ? cursorColors.accent : cursorColors.inputBg,
                  color: msg.role === 'user' ? '#141414' : cursorColors.textPrimary,
                  border: `1px solid ${cursorColors.border}`,
                }}
              >
                {msg.content}
                {msg.streaming && (
                  <span style={{ opacity: 0.7, marginLeft: '0.5rem' }}>...</span>
                )}
              </div>
              <div
                style={{
                  fontSize: '0.7rem',
                  opacity: 0.6,
                  marginTop: '0.25rem',
                  textAlign: msg.role === 'user' ? 'right' : 'left',
                  color: cursorColors.textMuted,
                }}
              >
                {new Date(msg.timestamp).toLocaleTimeString()}
              </div>
            </div>
          ))
        )}
        <div ref={messagesEndRef} />
      </div>

      {/* Input */}
      <form
        onSubmit={handleSubmit}
        style={{
          borderTop: `1px solid ${cursorColors.border}`,
          padding: '0.75rem',
          display: 'flex',
          gap: '0.5rem',
          background: cursorColors.panelBg,
        }}
      >
        <input
          type="text"
          value={input}
          onChange={(e) => setInput(e.target.value)}
          placeholder="Ask a question about your code..."
          disabled={isLoading}
          style={{
            flex: 1,
            padding: '0.5rem 0.75rem',
            border: `1px solid ${cursorColors.border}`,
            borderRadius: 4,
            fontSize: '0.85rem',
            outline: 'none',
            background: cursorColors.inputBg,
            color: cursorColors.textPrimary,
          }}
        />
        <button
          type="submit"
          disabled={isLoading || !input.trim()}
          style={{
            padding: '0.5rem 1rem',
            border: `1px solid ${cursorColors.accent}`,
            borderRadius: 4,
            background: isLoading || !input.trim() ? cursorColors.listHover : cursorColors.accent,
            color: isLoading || !input.trim() ? cursorColors.textSecondary : '#141414',
            cursor: isLoading || !input.trim() ? 'not-allowed' : 'pointer',
            fontSize: '0.85rem',
            fontWeight: 500,
          }}
        >
          {isLoading ? 'Sending...' : 'Send'}
        </button>
      </form>
    </div>
  );
};
