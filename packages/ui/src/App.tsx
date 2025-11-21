import { useEffect, useState, useMemo, useCallback } from 'react';
import { hemisApi } from './services/hemis-api';
import { useNotes } from './hooks/useNotes';
import { useFiles } from './hooks/useFiles';
import { FileBrowser } from './components/FileBrowser';
import { CodeViewer } from './components/CodeViewer';
import { Note } from './components/Note';
import { NoteEditor } from './components/NoteEditor';
import { TagTree } from './components/TagTree';
import { SearchModal } from './components/SearchModal';
import { extractAllTags, countNotesByTag, buildTagTree, noteMatchesTagFilter } from './utils/tags';
import type { Note as NoteType, FileContent } from './types/hemis';

function App() {
  const [connected, setConnected] = useState(false);
  const [selectedFilePath, setSelectedFilePath] = useState<string | null>(null);
  const [currentFile, setCurrentFile] = useState<FileContent | null>(null);
  const [isNoteEditorOpen, setIsNoteEditorOpen] = useState(false);
  const [editingNote, setEditingNote] = useState<NoteType | null>(null);
  const [cursorPosition, setCursorPosition] = useState<{ line: number; column: number } | null>(null);
  const [selectedTag, setSelectedTag] = useState<string | null>(null);
  const [showTagTree, setShowTagTree] = useState(true);
  const [isSearchModalOpen, setIsSearchModalOpen] = useState(false);

  // Panel widths for resizable panels
  const [leftPanelWidth, setLeftPanelWidth] = useState(() => {
    const saved = localStorage.getItem('hemis-left-panel-width');
    return saved ? parseInt(saved, 10) : 256;
  });
  const [rightPanelWidth, setRightPanelWidth] = useState(() => {
    const saved = localStorage.getItem('hemis-right-panel-width');
    return saved ? parseInt(saved, 10) : 320;
  });
  const [isResizing, setIsResizing] = useState<'left' | 'right' | null>(null);

  const { notes, loading: notesLoading, error: notesError, loadNotes, createNote, updateNote, deleteNote, searchNotes } = useNotes();
  const { files, loading: filesLoading, error: filesError, loadFiles, loadFile } = useFiles();

  // Build tag tree from notes
  const tagTree = useMemo(() => {
    const allTags = extractAllTags(notes);
    const counts = countNotesByTag(notes);
    return buildTagTree(allTags, counts);
  }, [notes]);

  // Filter notes by selected file and tag
  const filteredNotes = useMemo(() => {
    let filtered = notes;

    // Filter by selected file
    if (selectedFilePath) {
      filtered = filtered.filter(note => note.filePath === selectedFilePath);
    }

    // Filter by selected tag
    if (selectedTag) {
      filtered = filtered.filter(note => noteMatchesTagFilter(note, selectedTag));
    }

    return filtered;
  }, [notes, selectedFilePath, selectedTag]);

  // Handle tag selection
  const handleTagSelect = (tag: string) => {
    setSelectedTag(selectedTag === tag ? null : tag);
  };

  // Handle search
  const handleSearch = useCallback(async (query: string) => {
    return await searchNotes(query);
  }, [searchNotes]);

  // Handle search result selection
  const handleSearchSelect = (note: NoteType) => {
    // Load the file if different
    if (note.filePath !== selectedFilePath) {
      handleFileSelect(note.filePath);
    }
    // Open note in editor
    handleNoteEdit(note);
  };

  // Keyboard shortcuts
  useEffect(() => {
    const handleKeyDown = (e: KeyboardEvent) => {
      // Cmd+K or Ctrl+K for search
      if ((e.metaKey || e.ctrlKey) && e.key === 'k') {
        e.preventDefault();
        setIsSearchModalOpen(true);
      }
      // Cmd+N or Ctrl+N for new note
      if ((e.metaKey || e.ctrlKey) && e.key === 'n' && selectedFilePath) {
        e.preventDefault();
        handleCreateNote();
      }
    };

    window.addEventListener('keydown', handleKeyDown);
    return () => window.removeEventListener('keydown', handleKeyDown);
  }, [selectedFilePath]);

  // Handle panel resizing
  useEffect(() => {
    if (!isResizing) return;

    const handleMouseMove = (e: MouseEvent) => {
      if (isResizing === 'left') {
        const newWidth = Math.max(200, Math.min(600, e.clientX));
        setLeftPanelWidth(newWidth);
      } else if (isResizing === 'right') {
        const newWidth = Math.max(200, Math.min(600, window.innerWidth - e.clientX));
        setRightPanelWidth(newWidth);
      }
    };

    const handleMouseUp = () => {
      setIsResizing(null);
      if (isResizing === 'left') {
        localStorage.setItem('hemis-left-panel-width', leftPanelWidth.toString());
      } else if (isResizing === 'right') {
        localStorage.setItem('hemis-right-panel-width', rightPanelWidth.toString());
      }
    };

    document.addEventListener('mousemove', handleMouseMove);
    document.addEventListener('mouseup', handleMouseUp);

    return () => {
      document.removeEventListener('mousemove', handleMouseMove);
      document.removeEventListener('mouseup', handleMouseUp);
    };
  }, [isResizing, leftPanelWidth, rightPanelWidth]);

  // Check connection on mount
  useEffect(() => {
    hemisApi.healthCheck().then(setConnected);
  }, []);

  // Load project files on connection
  useEffect(() => {
    if (connected) {
      // Load the backend source directory as the initial project
      loadFiles('/Users/joel/Work/hemis/packages/backend/src', false);
    }
  }, [connected, loadFiles]);

  // Load notes when file is selected
  useEffect(() => {
    if (selectedFilePath && connected) {
      loadNotes();
    }
  }, [selectedFilePath, connected, loadNotes]);

  // Handle file selection
  const handleFileSelect = async (path: string) => {
    setSelectedFilePath(path);
    const fileData = await loadFile(path);
    if (fileData) {
      setCurrentFile(fileData);
    }
  };

  // Handle AST node selection in code viewer
  const handleASTNodeSelect = (node: any) => {
    setCursorPosition({ line: node.line, column: node.column });
  };

  // Handle note creation
  const handleCreateNote = () => {
    setEditingNote(null);
    setIsNoteEditorOpen(true);
  };

  // Handle note save
  const handleNoteSave = async (noteData: Partial<NoteType>) => {
    try {
      if (editingNote) {
        await updateNote(editingNote.id, noteData);
      } else {
        await createNote({
          ...noteData,
          filePath: selectedFilePath || '/unknown',
          position: cursorPosition || undefined,
        } as any);
      }
      setIsNoteEditorOpen(false);
      setEditingNote(null);
    } catch (err) {
      console.error('Failed to save note:', err);
    }
  };

  // Handle note edit
  const handleNoteEdit = (note: NoteType) => {
    setEditingNote(note);
    setIsNoteEditorOpen(true);
  };

  // Handle note click from code viewer overlay
  const handleNoteClickFromOverlay = (noteId: number) => {
    const note = notes.find(n => n.id === noteId);
    if (note) {
      handleNoteEdit(note);
    }
  };

  // Handle note delete
  const handleNoteDelete = async (noteId: number) => {
    if (confirm('Delete this note?')) {
      await deleteNote(noteId);
    }
  };

  // Handle backlink click
  const handleBacklinkClick = (noteId: number) => {
    const note = notes.find(n => n.id === noteId);
    if (note) {
      handleNoteEdit(note);
    }
  };

  // Convert file tree for FileBrowser
  const convertToFileTree = (files: any[]): Array<{
    name: string;
    path: string;
    type: 'file' | 'directory';
    children?: Array<{
      name: string;
      path: string;
      type: 'file' | 'directory';
      children?: any;
    }>;
  }> => {
    return files.map(f => ({
      name: f.name || f.relativePath,
      path: f.path,
      type: f.isDirectory ? 'directory' as const : 'file' as const,
      children: f.children ? convertToFileTree(f.children) : undefined,
    }));
  };

  if (!connected) {
    return (
      <div className="h-screen w-screen flex items-center justify-center bg-gray-50">
        <div className="text-center">
          <div className="text-6xl mb-4">⚠️</div>
          <h1 className="text-2xl font-bold text-gray-800 mb-2">Backend Not Running</h1>
          <p className="text-gray-600 mb-4">Start the Hemis backend server to continue</p>
          <code className="bg-gray-800 text-green-400 px-4 py-2 rounded">./scripts/hemis-start.sh</code>
        </div>
      </div>
    );
  }

  return (
    <div className="h-screen w-screen flex flex-col bg-gray-50" style={{ cursor: isResizing ? 'col-resize' : 'default' }}>
      {/* Header */}
      <header className="bg-white border-b px-6 py-3 flex items-center justify-between">
        <div className="flex items-center gap-3">
          <h1 className="text-xl font-bold text-gray-800">Hemis</h1>
          <span className="text-sm text-gray-500">Second Brain for Code</span>
        </div>
        <div className="flex items-center gap-4">
          {/* Keyboard shortcuts hint */}
          <div className="hidden md:flex items-center gap-3 text-xs text-gray-500">
            <button
              onClick={() => setIsSearchModalOpen(true)}
              className="flex items-center gap-1 px-2 py-1 hover:bg-gray-100 rounded transition-colors"
            >
              <kbd className="px-1.5 py-0.5 bg-gray-100 border border-gray-300 rounded text-xs font-mono">⌘K</kbd>
              <span>Search</span>
            </button>
            {selectedFilePath && (
              <button
                onClick={handleCreateNote}
                className="flex items-center gap-1 px-2 py-1 hover:bg-gray-100 rounded transition-colors"
              >
                <kbd className="px-1.5 py-0.5 bg-gray-100 border border-gray-300 rounded text-xs font-mono">⌘N</kbd>
                <span>New Note</span>
              </button>
            )}
          </div>

          <div className="flex items-center gap-2">
            <div className="w-2 h-2 bg-green-500 rounded-full"></div>
            <span className="text-sm text-gray-600">Connected</span>
          </div>
        </div>
      </header>

      {/* Main Content - Three Panels */}
      <div className="flex-1 flex overflow-hidden">
        {/* Left Panel - File Browser */}
        <div className="bg-white border-r flex flex-col" style={{ width: `${leftPanelWidth}px` }}>
          <div className="px-4 py-3 border-b bg-gray-50">
            <h2 className="text-sm font-semibold text-gray-700">Files</h2>
          </div>
          <div className="flex-1 overflow-y-auto">
            {filesLoading ? (
              <div className="p-4 text-sm text-gray-500">Loading files...</div>
            ) : filesError ? (
              <div className="p-4 text-sm text-red-600">Error: {filesError}</div>
            ) : (
              <FileBrowser
                files={convertToFileTree(files)}
                onFileSelect={handleFileSelect}
                selectedFile={selectedFilePath || undefined}
              />
            )}
          </div>
        </div>

        {/* Left Resize Handle */}
        <div
          className="w-1 bg-gray-200 hover:bg-blue-400 cursor-col-resize transition-colors"
          onMouseDown={() => setIsResizing('left')}
        />

        {/* Center Panel - Code Viewer */}
        <div className="flex-1 bg-white flex flex-col">
          <CodeViewer
            file={currentFile || undefined}
            notes={selectedFilePath ? notes.filter(n => n.filePath === selectedFilePath) : []}
            onASTNodeSelect={handleASTNodeSelect}
            onNoteClick={handleNoteClickFromOverlay}
          />
        </div>

        {/* Right Resize Handle */}
        <div
          className="w-1 bg-gray-200 hover:bg-blue-400 cursor-col-resize transition-colors"
          onMouseDown={() => setIsResizing('right')}
        />

        {/* Right Panel - Notes */}
        <div className="bg-white border-l flex flex-col" style={{ width: `${rightPanelWidth}px` }}>
          <div className="px-4 py-3 border-b bg-gray-50 flex items-center justify-between">
            <h2 className="text-sm font-semibold text-gray-700">
              Notes {notes.length > 0 && `(${notes.length})`}
            </h2>
          </div>

          <div className="flex-1 overflow-y-auto">
            {/* Tags Section */}
            {tagTree.length > 0 && (
              <div className="border-b">
                <button
                  onClick={() => setShowTagTree(!showTagTree)}
                  className="w-full px-4 py-2 flex items-center justify-between text-sm font-medium text-gray-700 hover:bg-gray-50"
                >
                  <span>Tags</span>
                  <span className="text-xs">{showTagTree ? '▼' : '▶'}</span>
                </button>
                {showTagTree && (
                  <div className="px-2 py-2 max-h-48 overflow-y-auto">
                    <TagTree
                      nodes={tagTree}
                      selectedTag={selectedTag || undefined}
                      onTagSelect={handleTagSelect}
                    />
                  </div>
                )}
              </div>
            )}

            {/* Selected Tag Filter */}
            {selectedTag && (
              <div className="px-4 py-2 bg-blue-50 border-b flex items-center justify-between">
                <span className="text-sm text-blue-700">
                  🏷️ {selectedTag}
                </span>
                <button
                  onClick={() => setSelectedTag(null)}
                  className="text-xs text-blue-600 hover:text-blue-800"
                >
                  Clear
                </button>
              </div>
            )}

            {/* Notes List */}
            <div className="p-4">
              {notesLoading ? (
                <div className="text-sm text-gray-500">Loading notes...</div>
              ) : notesError ? (
                <div className="text-sm text-red-600">Error: {notesError}</div>
              ) : filteredNotes.length === 0 ? (
                <div className="text-sm text-gray-500 text-center py-8">
                  {selectedTag ? (
                    <span>No notes with tag "{selectedTag}"</span>
                  ) : (
                    <>
                      No notes yet.
                      {selectedFilePath && (
                        <div className="mt-2">
                          <button
                            onClick={handleCreateNote}
                            className="text-blue-500 hover:text-blue-600"
                          >
                            Create your first note
                          </button>
                        </div>
                      )}
                    </>
                  )}
                </div>
              ) : (
                <div className="space-y-3">
                  {filteredNotes.map(note => (
                    <Note
                      key={note.id}
                      note={note}
                      onEdit={() => handleNoteEdit(note)}
                      onDelete={() => handleNoteDelete(note.id)}
                      onBacklinkClick={handleBacklinkClick}
                      onNoteLinkClick={handleBacklinkClick}
                      defaultExpanded={false}
                    />
                  ))}
                </div>
              )}
            </div>
          </div>
        </div>
      </div>

      {/* Note Editor Dialog */}
      {isNoteEditorOpen && (
        <NoteEditor
          note={editingNote || undefined}
          onSave={handleNoteSave}
          onCancel={() => {
            setIsNoteEditorOpen(false);
            setEditingNote(null);
          }}
          suggestedPosition={cursorPosition || undefined}
          onSearchNotes={handleSearch}
        />
      )}

      {/* Search Modal */}
      <SearchModal
        isOpen={isSearchModalOpen}
        onClose={() => setIsSearchModalOpen(false)}
        onSearch={handleSearch}
        onSelectNote={handleSearchSelect}
      />
    </div>
  );
}

export default App;
