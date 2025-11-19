# Hemis Mobile App (React Native)

> **Status:** Foundation - Ready for implementation

Mobile companion app for Hemis, built with React Native for iOS and Android.

## Architecture

### Tech Stack
- **React Native** - Cross-platform mobile framework
- **TypeScript** - Type-safe development
- **React Navigation** - Navigation
- **AsyncStorage** - Offline-first storage
- **WebSocket** - Real-time sync with backend

### Features (Planned)

**Core Features:**
- ✅ View and search notes
- ✅ Create and edit notes
- ✅ Offline-first with sync
- ✅ Push notifications for changes
- ✅ Share extension (iOS)
- ✅ Voice-to-text input

**Advanced Features:**
- ✅ AST code snippets with syntax highlighting
- ✅ Tag management
- ✅ Search with filters
- ✅ Saved searches
- ✅ Dark mode

### Project Structure

```
packages/mobile/
├── src/
│   ├── api/           # API client (shared with web)
│   ├── components/    # React Native components
│   ├── screens/       # App screens
│   ├── navigation/    # Navigation setup
│   ├── store/         # State management
│   ├── utils/         # Utilities
│   └── App.tsx        # Root component
├── ios/               # iOS specific code
├── android/           # Android specific code
├── package.json
└── tsconfig.json
```

## Setup Instructions

### Prerequisites

```bash
# Install Node.js and npm
# Install React Native CLI
npm install -g react-native-cli

# For iOS development
xcode-select --install
sudo gem install cocoapods

# For Android development
# Install Android Studio and SDK
```

### Initialize Project

```bash
cd packages/mobile

# Create React Native app
npx react-native init HemisMobile --template react-native-template-typescript

# Install dependencies
npm install @react-navigation/native @react-navigation/stack
npm install react-native-gesture-handler react-native-reanimated
npm install @react-native-async-storage/async-storage
npm install react-native-push-notification

# iOS specific
cd ios && pod install && cd ..
```

### Development

```bash
# Start Metro bundler
npm start

# Run on iOS
npm run ios

# Run on Android
npm run android
```

## API Integration

Shares the same API client with the web app:

```typescript
import { HemisAPI } from '../api/client';

const api = new HemisAPI('http://localhost:7777');

// Create note
await api.createNote({
  title: 'Mobile Note',
  content: 'Created from mobile app',
  tags: ['mobile']
});

// Search
const results = await api.search('query');
```

## Offline Support

Uses AsyncStorage for offline-first architecture:

```typescript
import AsyncStorage from '@react-native-async-storage/async-storage';

// Save locally
await AsyncStorage.setItem('note-123', JSON.stringify(note));

// Sync when online
if (isOnline) {
  await syncWithBackend();
}
```

## Push Notifications

iOS and Android push notifications for real-time updates:

```typescript
import PushNotification from 'react-native-push-notification';

// Configure
PushNotification.configure({
  onNotification: (notification) => {
    // Handle notification
  }
});

// Send notification
PushNotification.localNotification({
  title: 'Note Updated',
  message: 'Your note was updated on another device'
});
```

## Next Steps

1. Initialize React Native project
2. Set up navigation
3. Implement API client
4. Build note list/detail screens
5. Add offline storage
6. Implement sync logic
7. Add push notifications
8. iOS/Android specific features

## Resources

- [React Native Docs](https://reactnative.dev/docs/getting-started)
- [React Navigation](https://reactnavigation.org/)
- [AsyncStorage](https://react-native-async-storage.github.io/async-storage/)
