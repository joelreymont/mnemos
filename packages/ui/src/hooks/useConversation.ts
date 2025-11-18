// Hook for managing conversation/chat with AI

import { useState, useCallback } from 'react';
import type { HemisAPI } from '../services/api';

export interface Message {
  id: string;
  role: 'user' | 'assistant' | 'system';
  content: string;
  timestamp: number;
  streaming?: boolean;
}

export function useConversation(api: HemisAPI) {
  const [messages, setMessages] = useState<Message[]>([]);
  const [isLoading, setIsLoading] = useState(false);

  const addMessage = useCallback((message: Omit<Message, 'id' | 'timestamp'>) => {
    const newMessage: Message = {
      ...message,
      id: `msg-${Date.now()}-${Math.random()}`,
      timestamp: Date.now(),
    };
    setMessages((prev) => [...prev, newMessage]);
    return newMessage.id;
  }, []);

  const updateMessage = useCallback((id: string, update: Partial<Message>) => {
    setMessages((prev) =>
      prev.map((msg) => (msg.id === id ? { ...msg, ...update } : msg))
    );
  }, []);

  const sendMessage = useCallback(
    async (content: string) => {
      if (!content.trim() || !api.isConnected()) return;

      // Add user message
      const userMsgId = addMessage({
        role: 'user',
        content: content.trim(),
      });

      // Add assistant message (will be filled by streaming)
      const assistantMsgId = addMessage({
        role: 'assistant',
        content: '',
        streaming: true,
      });

      setIsLoading(true);

      try {
        let accumulatedContent = '';

        await api.sendCommandStreaming(content, (chunk) => {
          accumulatedContent += chunk;
          updateMessage(assistantMsgId, {
            content: accumulatedContent,
          });
        });

        // Mark as done
        updateMessage(assistantMsgId, {
          streaming: false,
        });
      } catch (error) {
        console.error('Failed to send message:', error);
        updateMessage(assistantMsgId, {
          content: `Error: ${(error as Error).message}`,
          streaming: false,
        });
      } finally {
        setIsLoading(false);
      }
    },
    [api, addMessage, updateMessage]
  );

  const clearConversation = useCallback(() => {
    setMessages([]);
  }, []);

  return {
    messages,
    isLoading,
    sendMessage,
    clearConversation,
  };
}
