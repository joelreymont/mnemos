// Hook for managing project state

import { useState, useCallback } from 'react';
import type { HemisAPI } from '../services/api';
import type { ProjectInfo } from '../types/jsonrpc';

export function useProject(api: HemisAPI) {
  const [project, setProject] = useState<ProjectInfo | null>(null);
  const [isLoading, setIsLoading] = useState(false);
  const [error, setError] = useState<Error | null>(null);

  const openProject = useCallback(
    async (path: string) => {
      setIsLoading(true);
      setError(null);

      try {
        const projectInfo = await api.openProject(path);
        setProject(projectInfo);
      } catch (err) {
        setError(err as Error);
        console.error('Failed to open project:', err);
      } finally {
        setIsLoading(false);
      }
    },
    [api]
  );

  const refreshProject = useCallback(async () => {
    if (!project) return;

    setIsLoading(true);
    setError(null);

    try {
      const projectInfo = await api.getProjectInfo();
      setProject(projectInfo);
    } catch (err) {
      setError(err as Error);
      console.error('Failed to refresh project:', err);
    } finally {
      setIsLoading(false);
    }
  }, [api, project]);

  const closeProject = useCallback(() => {
    setProject(null);
  }, []);

  return {
    project,
    isLoading,
    error,
    openProject,
    refreshProject,
    closeProject,
  };
}
