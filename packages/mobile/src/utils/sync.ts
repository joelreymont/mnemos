/**
 * Offline Sync Utilities
 *
 * Handles background synchronization of offline changes
 */

import { api, OfflineCache } from '../api/client';

interface PendingOperation {
  type: 'create' | 'update' | 'delete';
  noteId?: number;
  data?: any;
  timestamp: number;
}

/**
 * Sync all pending offline changes with the server
 */
export async function syncOfflineChanges(): Promise<void> {
  try {
    // Check if server is reachable
    const health = await api.health();
    if (health.status !== 'ok') {
      console.log('Server unhealthy, skipping sync');
      return;
    }

    // Get pending operations
    const pending = await OfflineCache.loadPending();
    if (pending.length === 0) {
      return;
    }

    console.log(`Syncing ${pending.length} pending operations...`);

    // Process each pending operation
    const results = await Promise.allSettled(
      pending.map((op: PendingOperation) => processPendingOperation(op))
    );

    // Check results
    const successful = results.filter((r) => r.status === 'fulfilled').length;
    const failed = results.filter((r) => r.status === 'rejected').length;

    console.log(`Sync complete: ${successful} successful, ${failed} failed`);

    // Clear successfully synced operations
    if (failed === 0) {
      await OfflineCache.clearPending();
    } else {
      // Keep failed operations for retry
      const failedOps = pending.filter((_, i) => results[i].status === 'rejected');
      await OfflineCache.clearPending();
      for (const op of failedOps) {
        await OfflineCache.addPending(op);
      }
    }

    // Refresh local cache with latest data
    const notes = await api.listNotes();
    await OfflineCache.saveNotes(notes);
  } catch (error) {
    console.error('Sync failed:', error);
  }
}

/**
 * Process a single pending operation
 */
async function processPendingOperation(op: PendingOperation): Promise<void> {
  switch (op.type) {
    case 'create':
      await api.createNote(op.data);
      break;

    case 'update':
      if (!op.noteId) {
        throw new Error('Update operation missing noteId');
      }
      await api.updateNote(op.noteId, op.data);
      break;

    case 'delete':
      if (!op.noteId) {
        throw new Error('Delete operation missing noteId');
      }
      await api.deleteNote(op.noteId);
      break;

    default:
      throw new Error(`Unknown operation type: ${(op as any).type}`);
  }
}

/**
 * Get sync status
 */
export async function getSyncStatus(): Promise<{
  pending: number;
  lastSync: number | null;
}> {
  const pending = await OfflineCache.loadPending();
  // Could store lastSync timestamp in AsyncStorage
  return {
    pending: pending.length,
    lastSync: null,
  };
}
