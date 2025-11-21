import { useState, useCallback } from 'react';
import { hemisApi } from '../services/hemis-api';
import type { FileNode, FileContent } from '../types/hemis';

export function useFiles(projectPath?: string) {
  const [files, setFiles] = useState<FileNode[]>([]);
  const [currentFile, setCurrentFile] = useState<FileContent | null>(null);
  const [loading, setLoading] = useState(false);
  const [error, setError] = useState<string | null>(null);

  const loadFiles = useCallback(async (path?: string, recursive = false) => {
    const pathToUse = path || projectPath;
    if (!pathToUse) return;

    setLoading(true);
    setError(null);
    try {
      const response = await hemisApi.listFiles({
        projectPath: pathToUse,
        recursive,
      });
      setFiles(response.files || []);
    } catch (err) {
      setError(err instanceof Error ? err.message : 'Failed to load files');
      console.error('Error loading files:', err);
    } finally {
      setLoading(false);
    }
  }, [projectPath]);

  const loadFile = useCallback(async (filePath: string) => {
    setLoading(true);
    setError(null);
    try {
      const file = await hemisApi.readFile(filePath);
      setCurrentFile(file);
      return file;
    } catch (err) {
      setError(err instanceof Error ? err.message : 'Failed to load file');
      console.error('Error loading file:', err);
      return null;
    } finally {
      setLoading(false);
    }
  }, []);

  return {
    files,
    currentFile,
    loading,
    error,
    loadFiles,
    loadFile,
  };
}
