import { useState, useCallback } from 'react';
import { hemisApi } from '../services/hemis-api';
import type { Note } from '../types/hemis';

export function useNotes(filePath?: string) {
  const [notes, setNotes] = useState<Note[]>([]);
  const [loading, setLoading] = useState(false);
  const [error, setError] = useState<string | null>(null);

  const loadNotes = useCallback(async () => {
    setLoading(true);
    setError(null);
    try {
      const response = await hemisApi.listNotes(filePath ? { filePath } : {});
      setNotes(response.notes || []);
    } catch (err) {
      setError(err instanceof Error ? err.message : 'Failed to load notes');
      console.error('Error loading notes:', err);
    } finally {
      setLoading(false);
    }
  }, [filePath]);

  const createNote = useCallback(async (params: {
    title: string;
    content: string;
    color?: string;
    filePath: string;
    tags?: string[];
  }) => {
    setLoading(true);
    setError(null);
    try {
      const newNote = await hemisApi.createNote(params);
      setNotes(prev => [...prev, newNote]);
      return newNote;
    } catch (err) {
      setError(err instanceof Error ? err.message : 'Failed to create note');
      console.error('Error creating note:', err);
      throw err;
    } finally {
      setLoading(false);
    }
  }, []);

  const updateNote = useCallback(async (id: number, updates: {
    title?: string;
    content?: string;
    color?: string;
    tags?: string[];
  }) => {
    setLoading(true);
    setError(null);
    try {
      const updated = await hemisApi.updateNote({ id, ...updates });
      setNotes(prev => prev.map(n => n.id === id ? updated : n));
      return updated;
    } catch (err) {
      setError(err instanceof Error ? err.message : 'Failed to update note');
      console.error('Error updating note:', err);
      throw err;
    } finally {
      setLoading(false);
    }
  }, []);

  const deleteNote = useCallback(async (id: number) => {
    setLoading(true);
    setError(null);
    try {
      await hemisApi.deleteNote(id);
      setNotes(prev => prev.filter(n => n.id !== id));
    } catch (err) {
      setError(err instanceof Error ? err.message : 'Failed to delete note');
      console.error('Error deleting note:', err);
      throw err;
    } finally {
      setLoading(false);
    }
  }, []);

  const searchNotes = useCallback(async (query: string) => {
    setLoading(true);
    setError(null);
    try {
      const response = await hemisApi.searchNotes(query);
      return response.notes || [];
    } catch (err) {
      setError(err instanceof Error ? err.message : 'Failed to search notes');
      console.error('Error searching notes:', err);
      return [];
    } finally {
      setLoading(false);
    }
  }, []);

  return {
    notes,
    loading,
    error,
    loadNotes,
    createNote,
    updateNote,
    deleteNote,
    searchNotes,
  };
}
