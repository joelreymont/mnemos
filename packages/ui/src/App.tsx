import { useEffect, useState, useMemo, useCallback, useRef } from 'react';
import { hemisApi } from './services/hemis-api';
import { useNotes } from './hooks/useNotes';
import { useFiles } from './hooks/useFiles';
import { FileBrowser } from './components/FileBrowser';
import { CodeViewer } from './components/CodeViewer';
import { Note } from './components/Note';
import { NoteEditor } from './components/NoteEditor';
import { TagTree } from './components/TagTree';
import { SearchModal } from './components/SearchModal';
import { LogPanel, LogEntry } from './components/LogPanel';
import { extractAllTags, countNotesByTag, buildTagTree, noteMatchesTagFilter } from './utils/tags';
import {
  Search,
  PanelLeftClose,
  PanelRightClose,
  Plus,
  StickyNote,
  Tag,
  ChevronDown,
  ChevronRight,
  Moon,
  Sun,
  Wifi,
  WifiOff,
  RefreshCw,
} from 'lucide-react';
import { cn } from './lib/utils';
import type { Note as NoteType, FileContent } from './types/hemis';

// Declare global Lauri interface
declare global {
  interface Window {
    HEMIS?: {
      callBackend: (payload: any) => Promise<any>;
      health: () => Promise<any>;
      backendUrl: string;
    };
    __LAURI__?: {
      invoke: (cmd: string, args: any) => Promise<any>;
      onMessage: (callback: (msg: any) => void) => void;
    };
    __HEMIS_LOG__?: (entry: { level: string; source: string; message: string }) => void;
  }
}

// VS Code color palette
const colors = {
  // Backgrounds
  editorBg: '#1E1E1E',
  sidebarBg: '#252526',
  activityBarBg: '#333333',
  titleBarBg: '#3C3C3C',
  panelBg: '#1E1E1E',
  inputBg: '#3C3C3C',

  // Borders
  border: '#3C3C3C',
  borderLight: '#454545',

  // Text
  textPrimary: '#CCCCCC',
  textSecondary: '#969696',
  textMuted: '#6E6E6E',

  // Accents
  accent: '#007ACC',
  accentHover: '#1177BB',

  // Status
  success: '#89D185',
  warning: '#CCA700',
  error: '#F14C4C',
};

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
  const [notesSearchQuery, setNotesSearchQuery] = useState('');
  const [showLeftPanel, setShowLeftPanel] = useState(true);
  const [showRightPanel, setShowRightPanel] = useState(true);

  // Log panel state
  const [logs, setLogs] = useState<LogEntry[]>([]);
  const [isLogPanelCollapsed, setIsLogPanelCollapsed] = useState(false);
  const [logPanelHeight, setLogPanelHeight] = useState(() => {
    const saved = localStorage.getItem('hemis-log-panel-height');
    return saved ? parseInt(saved, 10) : 200;
  });
  const logIdRef = useRef(0);

  // Panel widths for resizable panels
  const [leftPanelWidth, setLeftPanelWidth] = useState(() => {
    const saved = localStorage.getItem('hemis-left-panel-width');
    return saved ? parseInt(saved, 10) : 240;
  });
  const [rightPanelWidth, setRightPanelWidth] = useState(() => {
    const saved = localStorage.getItem('hemis-right-panel-width');
    return saved ? parseInt(saved, 10) : 300;
  });
  const [isResizing, setIsResizing] = useState<'left' | 'right' | null>(null);

  const { notes, loading: notesLoading, error: notesError, loadNotes, createNote, updateNote, deleteNote, searchNotes } = useNotes();
  const { files, loading: filesLoading, error: filesError, loadFiles, loadFile } = useFiles();

  // Logging function
  const addLog = useCallback((level: LogEntry['level'], source: string, message: string) => {
    setLogs(prev => [...prev, {
      id: ++logIdRef.current,
      timestamp: new Date(),
      level,
      source,
      message,
    }]);
  }, []);

  const clearLogs = useCallback(() => {
    setLogs([]);
  }, []);

  // Set up global log receiver for Lauri bridge
  useEffect(() => {
    window.__HEMIS_LOG__ = (entry) => {
      addLog(
        (entry.level as LogEntry['level']) || 'info',
        entry.source || 'system',
        entry.message
      );
    };

    addLog('info', 'ui', 'Hemis UI initialized');

    if (window.HEMIS) {
      addLog('info', 'ui', `Running in Lauri desktop app`);
    } else {
      addLog('info', 'ui', 'Running in browser mode');
    }

    return () => {
      delete window.__HEMIS_LOG__;
    };
  }, [addLog]);

  // Build tag tree from notes
  const tagTree = useMemo(() => {
    const allTags = extractAllTags(notes);
    const counts = countNotesByTag(notes);
    return buildTagTree(allTags, counts);
  }, [notes]);

  // Filter notes by selected file, tag, and search query
  const filteredNotes = useMemo(() => {
    let filtered = notes;

    if (selectedFilePath) {
      filtered = filtered.filter(note => note.filePath === selectedFilePath);
    }

    if (selectedTag) {
      filtered = filtered.filter(note => noteMatchesTagFilter(note, selectedTag));
    }

    if (notesSearchQuery.trim()) {
      const query = notesSearchQuery.toLowerCase();
      filtered = filtered.filter(note =>
        note.content.toLowerCase().includes(query) ||
        (note.tags && note.tags.some(tag => tag.toLowerCase().includes(query)))
      );
    }

    return filtered;
  }, [notes, selectedFilePath, selectedTag, notesSearchQuery]);

  const handleTagSelect = (tag: string) => {
    setSelectedTag(selectedTag === tag ? null : tag);
  };

  const handleSearch = useCallback(async (query: string) => {
    return await searchNotes(query);
  }, [searchNotes]);

  const handleSearchSelect = (note: NoteType) => {
    if (note.filePath !== selectedFilePath) {
      handleFileSelect(note.filePath);
    }
    handleNoteEdit(note);
  };

  // Keyboard shortcuts
  useEffect(() => {
    const handleKeyDown = (e: KeyboardEvent) => {
      if ((e.metaKey || e.ctrlKey) && e.key === 'k') {
        e.preventDefault();
        setIsSearchModalOpen(true);
      }
      if ((e.metaKey || e.ctrlKey) && e.key === 'n' && selectedFilePath) {
        e.preventDefault();
        handleCreateNote();
      }
      if ((e.metaKey || e.ctrlKey) && e.key === 'b') {
        e.preventDefault();
        setShowLeftPanel(!showLeftPanel);
      }
    };

    window.addEventListener('keydown', handleKeyDown);
    return () => window.removeEventListener('keydown', handleKeyDown);
  }, [selectedFilePath, showLeftPanel]);

  // Handle panel resizing
  useEffect(() => {
    if (!isResizing) return;

    const handleMouseMove = (e: MouseEvent) => {
      if (isResizing === 'left') {
        const newWidth = Math.max(180, Math.min(500, e.clientX));
        setLeftPanelWidth(newWidth);
      } else if (isResizing === 'right') {
        const newWidth = Math.max(200, Math.min(500, window.innerWidth - e.clientX));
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
    addLog('info', 'api', 'Checking backend connection...');
    hemisApi.healthCheck().then(isConnected => {
      setConnected(isConnected);
      if (isConnected) {
        addLog('info', 'api', 'Backend connected');
      } else {
        addLog('error', 'api', 'Backend not available');
      }
    });
  }, [addLog]);

  // Load project files on connection
  useEffect(() => {
    if (connected) {
      loadFiles('/Users/joel/Work/hemis/packages/backend/src', false);
    }
  }, [connected, loadFiles]);

  // Load notes when file is selected
  useEffect(() => {
    if (selectedFilePath && connected) {
      loadNotes();
    }
  }, [selectedFilePath, connected, loadNotes]);

  const handleFileSelect = async (path: string) => {
    setSelectedFilePath(path);
    const fileData = await loadFile(path);
    if (fileData) {
      setCurrentFile(fileData);
    }
  };

  const handleASTNodeSelect = (node: any) => {
    setCursorPosition({ line: node.line, column: node.column });
  };

  const handleCreateNote = () => {
    setEditingNote(null);
    setIsNoteEditorOpen(true);
  };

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

  const handleNoteEdit = (note: NoteType) => {
    setEditingNote(note);
    setIsNoteEditorOpen(true);
  };

  const handleNoteClickFromOverlay = (noteId: number) => {
    const note = notes.find(n => n.id === noteId);
    if (note) {
      handleNoteEdit(note);
    }
  };

  const handleNoteDelete = async (noteId: number) => {
    if (confirm('Delete this note?')) {
      await deleteNote(noteId);
    }
  };

  const handleBacklinkClick = (noteId: number) => {
    const note = notes.find(n => n.id === noteId);
    if (note) {
      handleNoteEdit(note);
    }
  };

  const convertToFileTree = (files: any[]): Array<{
    name: string;
    path: string;
    type: 'file' | 'directory';
    children?: any;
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
      <div
        className="h-screen w-screen flex items-center justify-center"
        style={{ backgroundColor: colors.editorBg }}
      >
        <div className="text-center">
          <WifiOff className="w-16 h-16 mx-auto mb-4" style={{ color: colors.textMuted }} />
          <h1 className="text-xl font-medium mb-2" style={{ color: colors.textPrimary }}>
            Backend Not Running
          </h1>
          <p className="text-sm mb-6" style={{ color: colors.textSecondary }}>
            Start the Hemis backend server to continue
          </p>
          <code
            className="px-4 py-2 rounded text-sm font-mono"
            style={{ backgroundColor: colors.inputBg, color: colors.success }}
          >
            ./scripts/hemis-start.sh
          </code>
        </div>
      </div>
    );
  }

  return (
    <div
      className="h-screen w-screen flex flex-col"
      style={{ backgroundColor: colors.editorBg, cursor: isResizing ? 'col-resize' : 'default' }}
    >
      {/* Title Bar - VS Code style */}
      <header
        className="flex items-center justify-between px-4 h-9 select-none"
        style={{ backgroundColor: colors.titleBarBg, borderBottom: `1px solid ${colors.border}` }}
      >
        <div className="flex items-center gap-3">
          <span className="text-sm font-medium" style={{ color: colors.textPrimary }}>Hemis</span>
          <span className="text-xs" style={{ color: colors.textMuted }}>— Second Brain for Code</span>
        </div>
        <div className="flex items-center gap-2">
          {/* Search button */}
          <button
            onClick={() => setIsSearchModalOpen(true)}
            className="flex items-center gap-2 px-2 py-1 rounded text-xs transition-colors hover:bg-white/10"
            style={{ color: colors.textSecondary }}
          >
            <Search className="w-3.5 h-3.5" />
            <span>Search</span>
            <kbd
              className="px-1.5 py-0.5 rounded text-xs"
              style={{ backgroundColor: colors.inputBg, color: colors.textMuted }}
            >
              ⌘K
            </kbd>
          </button>

          {/* Connection status */}
          <div className="flex items-center gap-1.5 px-2">
            <Wifi className="w-3.5 h-3.5" style={{ color: colors.success }} />
            <span className="text-xs" style={{ color: colors.textSecondary }}>Connected</span>
          </div>
        </div>
      </header>

      {/* Main Content Area */}
      <div className="flex-1 flex flex-col overflow-hidden">
        {/* Three Panel Layout */}
        <div className="flex-1 flex overflow-hidden">
          {/* Left Panel - Explorer */}
          {showLeftPanel && (
            <>
              <div
                className="flex flex-col"
                style={{
                  width: `${leftPanelWidth}px`,
                  backgroundColor: colors.sidebarBg,
                  borderRight: `1px solid ${colors.border}`,
                }}
              >
                {/* Explorer Header */}
                <div
                  className="flex items-center justify-between px-4 h-9"
                  style={{ borderBottom: `1px solid ${colors.border}` }}
                >
                  <span className="text-xs font-medium uppercase tracking-wider" style={{ color: colors.textSecondary }}>
                    Explorer
                  </span>
                  <button
                    onClick={() => setShowLeftPanel(false)}
                    className="p-1 rounded hover:bg-white/10 transition-colors"
                    style={{ color: colors.textMuted }}
                  >
                    <PanelLeftClose className="w-4 h-4" />
                  </button>
                </div>

                {/* File Tree */}
                <div className="flex-1 overflow-y-auto">
                  {filesLoading ? (
                    <div className="flex items-center justify-center p-4">
                      <RefreshCw className="w-4 h-4 animate-spin" style={{ color: colors.textMuted }} />
                    </div>
                  ) : filesError ? (
                    <div className="p-4 text-sm" style={{ color: colors.error }}>Error: {filesError}</div>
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
                className="w-1 cursor-col-resize hover:bg-blue-500/50 transition-colors"
                style={{ backgroundColor: colors.border }}
                onMouseDown={() => setIsResizing('left')}
              />
            </>
          )}

          {/* Toggle left panel button when hidden */}
          {!showLeftPanel && (
            <button
              onClick={() => setShowLeftPanel(true)}
              className="absolute left-2 top-14 p-1.5 rounded z-10 hover:bg-white/10 transition-colors"
              style={{ backgroundColor: colors.sidebarBg, color: colors.textSecondary }}
            >
              <PanelLeftClose className="w-4 h-4 rotate-180" />
            </button>
          )}

          {/* Center Panel - Code Viewer */}
          <div className="flex-1 flex flex-col min-w-0">
            <CodeViewer
              file={currentFile || undefined}
              notes={selectedFilePath ? notes.filter(n => n.filePath === selectedFilePath) : []}
              onASTNodeSelect={handleASTNodeSelect}
              onNoteClick={handleNoteClickFromOverlay}
              darkMode={true}
            />
          </div>

          {/* Right Resize Handle */}
          {showRightPanel && (
            <div
              className="w-1 cursor-col-resize hover:bg-blue-500/50 transition-colors"
              style={{ backgroundColor: colors.border }}
              onMouseDown={() => setIsResizing('right')}
            />
          )}

          {/* Right Panel - Notes */}
          {showRightPanel && (
            <div
              className="flex flex-col"
              style={{
                width: `${rightPanelWidth}px`,
                backgroundColor: colors.sidebarBg,
                borderLeft: `1px solid ${colors.border}`,
              }}
            >
              {/* Notes Header */}
              <div
                className="flex items-center justify-between px-4 h-9"
                style={{ borderBottom: `1px solid ${colors.border}` }}
              >
                <div className="flex items-center gap-2">
                  <StickyNote className="w-4 h-4" style={{ color: colors.textSecondary }} />
                  <span className="text-xs font-medium uppercase tracking-wider" style={{ color: colors.textSecondary }}>
                    Notes
                  </span>
                  {filteredNotes.length > 0 && (
                    <span
                      className="px-1.5 py-0.5 rounded-full text-xs"
                      style={{ backgroundColor: colors.accent, color: '#fff' }}
                    >
                      {filteredNotes.length}
                    </span>
                  )}
                </div>
                <div className="flex items-center gap-1">
                  {selectedFilePath && (
                    <button
                      onClick={handleCreateNote}
                      className="p-1 rounded hover:bg-white/10 transition-colors"
                      style={{ color: colors.textSecondary }}
                      title="New Note (⌘N)"
                    >
                      <Plus className="w-4 h-4" />
                    </button>
                  )}
                  <button
                    onClick={() => setShowRightPanel(false)}
                    className="p-1 rounded hover:bg-white/10 transition-colors"
                    style={{ color: colors.textMuted }}
                  >
                    <PanelRightClose className="w-4 h-4" />
                  </button>
                </div>
              </div>

              {/* Notes Search */}
              <div className="px-3 py-2" style={{ borderBottom: `1px solid ${colors.border}` }}>
                <div className="relative">
                  <Search
                    className="absolute left-2 top-1/2 -translate-y-1/2 w-3.5 h-3.5"
                    style={{ color: colors.textMuted }}
                  />
                  <input
                    type="text"
                    placeholder="Search notes..."
                    value={notesSearchQuery}
                    onChange={(e) => setNotesSearchQuery(e.target.value)}
                    className="w-full pl-7 pr-3 py-1.5 text-sm rounded border-none outline-none focus:ring-1"
                    style={{
                      backgroundColor: colors.inputBg,
                      color: colors.textPrimary,
                    }}
                  />
                </div>
              </div>

              <div className="flex-1 overflow-y-auto">
                {/* Tags Section */}
                {tagTree.length > 0 && (
                  <div style={{ borderBottom: `1px solid ${colors.border}` }}>
                    <button
                      onClick={() => setShowTagTree(!showTagTree)}
                      className="w-full px-3 py-2 flex items-center gap-2 text-sm hover:bg-white/5 transition-colors"
                      style={{ color: colors.textSecondary }}
                    >
                      {showTagTree ? (
                        <ChevronDown className="w-3.5 h-3.5" />
                      ) : (
                        <ChevronRight className="w-3.5 h-3.5" />
                      )}
                      <Tag className="w-3.5 h-3.5" />
                      <span className="text-xs uppercase tracking-wider">Tags</span>
                    </button>
                    {showTagTree && (
                      <div className="px-3 pb-2">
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
                  <div
                    className="px-3 py-2 flex items-center justify-between"
                    style={{ backgroundColor: `${colors.accent}20`, borderBottom: `1px solid ${colors.border}` }}
                  >
                    <span className="text-xs" style={{ color: colors.accent }}>
                      Filtering: {selectedTag}
                    </span>
                    <button
                      onClick={() => setSelectedTag(null)}
                      className="text-xs hover:underline"
                      style={{ color: colors.accent }}
                    >
                      Clear
                    </button>
                  </div>
                )}

                {/* Notes List */}
                <div className="p-3">
                  {notesLoading ? (
                    <div className="flex items-center justify-center py-8">
                      <RefreshCw className="w-4 h-4 animate-spin" style={{ color: colors.textMuted }} />
                    </div>
                  ) : notesError ? (
                    <div className="text-sm" style={{ color: colors.error }}>Error: {notesError}</div>
                  ) : filteredNotes.length === 0 ? (
                    <div className="text-sm text-center py-8" style={{ color: colors.textMuted }}>
                      {selectedTag ? (
                        <span>No notes with tag "{selectedTag}"</span>
                      ) : notesSearchQuery.trim() ? (
                        <span>No notes matching "{notesSearchQuery}"</span>
                      ) : (
                        <>
                          <StickyNote className="w-8 h-8 mx-auto mb-2 opacity-30" />
                          <p>No notes yet</p>
                          {selectedFilePath && (
                            <button
                              onClick={handleCreateNote}
                              className="mt-2 text-xs hover:underline"
                              style={{ color: colors.accent }}
                            >
                              Create your first note
                            </button>
                          )}
                        </>
                      )}
                    </div>
                  ) : (
                    <div className="space-y-2">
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
          )}

          {/* Toggle right panel button when hidden */}
          {!showRightPanel && (
            <button
              onClick={() => setShowRightPanel(true)}
              className="absolute right-2 top-14 p-1.5 rounded z-10 hover:bg-white/10 transition-colors"
              style={{ backgroundColor: colors.sidebarBg, color: colors.textSecondary }}
            >
              <PanelRightClose className="w-4 h-4 rotate-180" />
            </button>
          )}
        </div>

        {/* Log Panel */}
        <LogPanel
          logs={logs}
          isCollapsed={isLogPanelCollapsed}
          onToggleCollapse={() => setIsLogPanelCollapsed(!isLogPanelCollapsed)}
          onClear={clearLogs}
          height={logPanelHeight}
          onResize={(h) => {
            setLogPanelHeight(h);
            localStorage.setItem('hemis-log-panel-height', String(h));
          }}
        />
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
