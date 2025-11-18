import { useState, useEffect, useCallback } from 'react'
import { Note, CreateNoteRequest, UpdateNoteRequest } from '../types/note'
import { notesApi } from '../services/notes-api'

export function useNotesApi() {
  const [notes, setNotes] = useState<Note[]>([])
  const [loading, setLoading] = useState(false)
  const [error, setError] = useState<Error | null>(null)

  const loadNotes = useCallback(async (filters?: {
    file_path?: string
    tag?: string
    search?: string
    limit?: number
    offset?: number
  }) => {
    setLoading(true)
    setError(null)
    try {
      const result = await notesApi.list(filters)
      setNotes(result)
    } catch (err) {
      setError(err instanceof Error ? err : new Error('Failed to load notes'))
    } finally {
      setLoading(false)
    }
  }, [])

  const createNote = useCallback(async (request: CreateNoteRequest) => {
    setLoading(true)
    setError(null)
    try {
      const note = await notesApi.create(request)
      setNotes((prev) => [...prev, note])
      return note
    } catch (err) {
      setError(err instanceof Error ? err : new Error('Failed to create note'))
      throw err
    } finally {
      setLoading(false)
    }
  }, [])

  const updateNote = useCallback(async (id: number, request: UpdateNoteRequest) => {
    setLoading(true)
    setError(null)
    try {
      const note = await notesApi.update(id, request)
      setNotes((prev) => prev.map((n) => (n.id === id ? note : n)))
      return note
    } catch (err) {
      setError(err instanceof Error ? err : new Error('Failed to update note'))
      throw err
    } finally {
      setLoading(false)
    }
  }, [])

  const deleteNote = useCallback(async (id: number) => {
    setLoading(true)
    setError(null)
    try {
      await notesApi.delete(id)
      setNotes((prev) => prev.filter((n) => n.id !== id))
    } catch (err) {
      setError(err instanceof Error ? err : new Error('Failed to delete note'))
      throw err
    } finally {
      setLoading(false)
    }
  }, [])

  const getBacklinks = useCallback(async (id: number) => {
    setLoading(true)
    setError(null)
    try {
      return await notesApi.getBacklinks(id)
    } catch (err) {
      setError(err instanceof Error ? err : new Error('Failed to get backlinks'))
      throw err
    } finally {
      setLoading(false)
    }
  }, [])

  return {
    notes,
    loading,
    error,
    loadNotes,
    createNote,
    updateNote,
    deleteNote,
    getBacklinks,
  }
}
