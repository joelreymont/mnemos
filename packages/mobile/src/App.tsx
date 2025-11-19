/**
 * Hemis Mobile App
 *
 * Root component with navigation and offline sync
 */

import React, { useEffect } from 'react';
import { StatusBar } from 'react-native';
import AppNavigator from './navigation/AppNavigator';
import { syncOfflineChanges } from './utils/sync';

export default function App() {
  useEffect(() => {
    // Start background sync on app launch
    const syncInterval = setInterval(() => {
      syncOfflineChanges().catch(console.error);
    }, 5 * 60 * 1000); // Every 5 minutes

    // Initial sync
    syncOfflineChanges().catch(console.error);

    return () => clearInterval(syncInterval);
  }, []);

  return (
    <>
      <StatusBar barStyle="light-content" backgroundColor="#2196F3" />
      <AppNavigator />
    </>
  );
}
