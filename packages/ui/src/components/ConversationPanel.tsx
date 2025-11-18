// Conversation panel for chatting with AI

import React, { useState, useRef, useEffect } from 'react';
import type { Message } from '../hooks/useConversation';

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
    <div style={{ display: 'flex', flexDirection: 'column', height: '100%' }}>
      {/* Header */}
      <div
        style={{
          borderBottom: '1px solid #ddd',
          padding: '0.5rem 0.75rem',
          display: 'flex',
          justifyContent: 'space-between',
          alignItems: 'center',
        }}
      >
        <h2 style={{ fontSize: '0.9rem', fontWeight: 600, margin: 0 }}>
          Conversation
        </h2>
        <button
          onClick={onClear}
          style={{
            fontSize: '0.8rem',
            padding: '0.25rem 0.5rem',
            border: '1px solid #ddd',
            borderRadius: 4,
            background: 'white',
            cursor: 'pointer',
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
        }}
      >
        {messages.length === 0 ? (
          <div style={{ opacity: 0.6, fontSize: '0.85rem', textAlign: 'center', marginTop: '2rem' }}>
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
                  background: msg.role === 'user' ? '#007bff' : '#f5f5f5',
                  color: msg.role === 'user' ? 'white' : 'black',
                }}
              >
                {msg.content}
                {msg.streaming && (
                  <span style={{ opacity: 0.6, marginLeft: '0.5rem' }}>▋</span>
                )}
              </div>
              <div
                style={{
                  fontSize: '0.7rem',
                  opacity: 0.5,
                  marginTop: '0.25rem',
                  textAlign: msg.role === 'user' ? 'right' : 'left',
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
          borderTop: '1px solid #ddd',
          padding: '0.75rem',
          display: 'flex',
          gap: '0.5rem',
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
            border: '1px solid #ddd',
            borderRadius: 4,
            fontSize: '0.85rem',
            outline: 'none',
          }}
        />
        <button
          type="submit"
          disabled={isLoading || !input.trim()}
          style={{
            padding: '0.5rem 1rem',
            border: 'none',
            borderRadius: 4,
            background: isLoading || !input.trim() ? '#ccc' : '#007bff',
            color: 'white',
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
