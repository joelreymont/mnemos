// Hook for managing JSON-RPC connection

import { useState, useEffect, useCallback } from 'react';
import { getAPI } from '../services/api';

export function useConnection(url?: string) {
  const [isConnected, setIsConnected] = useState(false);
  const [isConnecting, setIsConnecting] = useState(false);
  const [error, setError] = useState<Error | null>(null);

  const api = getAPI(url);
  const client = api.getClient();

  useEffect(() => {
    // Set up event handlers
    client.onConnected = () => {
      setIsConnected(true);
      setIsConnecting(false);
      setError(null);
    };

    client.onDisconnected = () => {
      setIsConnected(false);
      setIsConnecting(false);
    };

    client.onError = (err) => {
      setError(err);
      setIsConnecting(false);
    };

    // Auto-connect on mount
    connect();

    // Cleanup on unmount
    return () => {
      client.disconnect();
    };
  }, []);

  const connect = useCallback(async () => {
    if (isConnected || isConnecting) return;

    setIsConnecting(true);
    setError(null);

    try {
      await api.connect();
    } catch (err) {
      setError(err as Error);
      setIsConnecting(false);
    }
  }, [isConnected, isConnecting]);

  const disconnect = useCallback(() => {
    api.disconnect();
  }, []);

  return {
    isConnected,
    isConnecting,
    error,
    connect,
    disconnect,
    api,
  };
}
