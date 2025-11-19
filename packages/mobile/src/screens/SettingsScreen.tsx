/**
 * Settings Screen
 *
 * App configuration and server settings
 */

import React, { useState, useEffect } from 'react';
import {
  View,
  Text,
  TextInput,
  TouchableOpacity,
  StyleSheet,
  ScrollView,
  Alert,
  Switch,
} from 'react-native';
import AsyncStorage from '@react-native-async-storage/async-storage';
import { api } from '../api/client';

const SETTINGS_KEY = '@hemis:settings';

interface Settings {
  serverUrl: string;
  enableNotifications: boolean;
  autoSync: boolean;
  syncInterval: number;
}

const DEFAULT_SETTINGS: Settings = {
  serverUrl: 'http://localhost:7777',
  enableNotifications: true,
  autoSync: true,
  syncInterval: 300, // 5 minutes
};

export default function SettingsScreen() {
  const [settings, setSettings] = useState<Settings>(DEFAULT_SETTINGS);
  const [serverStatus, setServerStatus] = useState<'checking' | 'online' | 'offline'>('checking');

  useEffect(() => {
    loadSettings();
  }, []);

  const loadSettings = async () => {
    try {
      const saved = await AsyncStorage.getItem(SETTINGS_KEY);
      if (saved) {
        setSettings(JSON.parse(saved));
      }
    } catch (error) {
      console.error('Failed to load settings:', error);
    }
    checkServerHealth();
  };

  const saveSettings = async (newSettings: Settings) => {
    try {
      await AsyncStorage.setItem(SETTINGS_KEY, JSON.stringify(newSettings));
      setSettings(newSettings);
      Alert.alert('Success', 'Settings saved');
    } catch (error) {
      Alert.alert('Error', 'Failed to save settings');
    }
  };

  const checkServerHealth = async () => {
    setServerStatus('checking');
    try {
      const health = await api.health();
      setServerStatus(health.status === 'ok' ? 'online' : 'offline');
    } catch {
      setServerStatus('offline');
    }
  };

  const updateSetting = <K extends keyof Settings>(key: K, value: Settings[K]) => {
    const newSettings = { ...settings, [key]: value };
    setSettings(newSettings);
  };

  return (
    <ScrollView style={styles.container}>
      <View style={styles.section}>
        <Text style={styles.sectionTitle}>Server Configuration</Text>

        <Text style={styles.label}>Server URL</Text>
        <TextInput
          style={styles.input}
          value={settings.serverUrl}
          onChangeText={(value) => updateSetting('serverUrl', value)}
          placeholder="http://localhost:7777"
          placeholderTextColor="#999"
          autoCapitalize="none"
          autoCorrect={false}
        />

        <View style={styles.statusContainer}>
          <Text style={styles.label}>Server Status:</Text>
          <View style={[
            styles.statusBadge,
            serverStatus === 'online' ? styles.statusOnline :
            serverStatus === 'offline' ? styles.statusOffline :
            styles.statusChecking
          ]}>
            <Text style={styles.statusText}>
              {serverStatus === 'online' ? 'Online' :
               serverStatus === 'offline' ? 'Offline' :
               'Checking...'}
            </Text>
          </View>
          <TouchableOpacity
            style={styles.checkButton}
            onPress={checkServerHealth}
          >
            <Text style={styles.checkButtonText}>Check</Text>
          </TouchableOpacity>
        </View>
      </View>

      <View style={styles.section}>
        <Text style={styles.sectionTitle}>Sync Settings</Text>

        <View style={styles.settingRow}>
          <Text style={styles.label}>Auto Sync</Text>
          <Switch
            value={settings.autoSync}
            onValueChange={(value) => updateSetting('autoSync', value)}
          />
        </View>

        <Text style={styles.label}>Sync Interval (seconds)</Text>
        <TextInput
          style={styles.input}
          value={settings.syncInterval.toString()}
          onChangeText={(value) => updateSetting('syncInterval', parseInt(value) || 300)}
          placeholder="300"
          placeholderTextColor="#999"
          keyboardType="number-pad"
        />
      </View>

      <View style={styles.section}>
        <Text style={styles.sectionTitle}>Notifications</Text>

        <View style={styles.settingRow}>
          <Text style={styles.label}>Enable Notifications</Text>
          <Switch
            value={settings.enableNotifications}
            onValueChange={(value) => updateSetting('enableNotifications', value)}
          />
        </View>
      </View>

      <TouchableOpacity
        style={styles.saveButton}
        onPress={() => saveSettings(settings)}
      >
        <Text style={styles.saveButtonText}>Save Settings</Text>
      </TouchableOpacity>

      <View style={styles.infoSection}>
        <Text style={styles.infoTitle}>About</Text>
        <Text style={styles.infoText}>Hemis Mobile v1.0.0</Text>
        <Text style={styles.infoText}>A second brain for your codebase</Text>
      </View>
    </ScrollView>
  );
}

const styles = StyleSheet.create({
  container: {
    flex: 1,
    backgroundColor: '#f5f5f5',
  },
  section: {
    backgroundColor: '#fff',
    padding: 16,
    marginTop: 16,
    marginHorizontal: 16,
    borderRadius: 8,
  },
  sectionTitle: {
    fontSize: 18,
    fontWeight: 'bold',
    marginBottom: 16,
    color: '#333',
  },
  label: {
    fontSize: 14,
    fontWeight: '600',
    color: '#333',
    marginBottom: 8,
  },
  input: {
    fontSize: 16,
    borderWidth: 1,
    borderColor: '#ddd',
    borderRadius: 8,
    padding: 12,
    marginBottom: 16,
    backgroundColor: '#f9f9f9',
  },
  statusContainer: {
    flexDirection: 'row',
    alignItems: 'center',
    marginTop: 8,
  },
  statusBadge: {
    paddingHorizontal: 12,
    paddingVertical: 6,
    borderRadius: 12,
    marginLeft: 8,
  },
  statusOnline: {
    backgroundColor: '#4caf50',
  },
  statusOffline: {
    backgroundColor: '#f44336',
  },
  statusChecking: {
    backgroundColor: '#ff9800',
  },
  statusText: {
    color: '#fff',
    fontSize: 12,
    fontWeight: 'bold',
  },
  checkButton: {
    marginLeft: 'auto',
    backgroundColor: '#2196F3',
    paddingHorizontal: 16,
    paddingVertical: 8,
    borderRadius: 8,
  },
  checkButtonText: {
    color: '#fff',
    fontSize: 14,
    fontWeight: '600',
  },
  settingRow: {
    flexDirection: 'row',
    justifyContent: 'space-between',
    alignItems: 'center',
    marginBottom: 16,
  },
  saveButton: {
    backgroundColor: '#2196F3',
    padding: 16,
    margin: 16,
    borderRadius: 8,
    alignItems: 'center',
  },
  saveButtonText: {
    color: '#fff',
    fontSize: 16,
    fontWeight: 'bold',
  },
  infoSection: {
    padding: 16,
    marginTop: 16,
    alignItems: 'center',
  },
  infoTitle: {
    fontSize: 16,
    fontWeight: 'bold',
    marginBottom: 8,
    color: '#333',
  },
  infoText: {
    fontSize: 14,
    color: '#666',
    marginBottom: 4,
  },
});
