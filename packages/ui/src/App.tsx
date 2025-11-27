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
import { TabBar, OpenFile } from './components/TabBar';
import { Breadcrumb } from './components/Breadcrumb';
import { StatusBar } from './components/StatusBar';
import { extractAllTags, countNotesByTag, buildTagTree, noteMatchesTagFilter } from './utils/tags';
import {
  Search,
  Files,
  GitBranch,
  Bug,
  Blocks,
  Settings,
  StickyNote,
  Plus,
  ChevronDown,
  ChevronRight,
  Tag,
  Wifi,
  WifiOff,
  RefreshCw,
  MessageSquare,
} from 'lucide-react';
import { cn } from './lib/utils';
import type { Note as NoteType, FileContent } from './types/hemis';
import { cursorColors } from './theme/cursor';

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

const colors = cursorColors;

// Activity bar items
type ActivityItem = 'explorer' | 'search' | 'git' | 'debug' | 'extensions' | 'notes';

function App() {
  const [connected, setConnected] = useState(false);
  const [selectedFilePath, setSelectedFilePath] = useState<string | null>(null);
  const [currentFile, setCurrentFile] = useState<FileContent | null>(null);
  const [isNoteEditorOpen, setIsNoteEditorOpen] = useState(false);
  const [editingNote, setEditingNote] = useState<NoteType | null>(null);
  const [cursorPosition, setCursorPosition] = useState<{ line: number; column: number } | null>(null);
  const [openFiles, setOpenFiles] = useState<OpenFile[]>([]);
  const [selectedTag, setSelectedTag] = useState<string | null>(null);
  const [showTagTree, setShowTagTree] = useState(true);
  const [isSearchModalOpen, setIsSearchModalOpen] = useState(false);
  const [notesSearchQuery, setNotesSearchQuery] = useState('');

  // Cursor-style layout state
  const [activeActivity, setActiveActivity] = useState<ActivityItem>('explorer');
  const [showPrimarySidebar, setShowPrimarySidebar] = useState(true);
  const [showSecondarySidebar, setShowSecondarySidebar] = useState(true);
  const [showPanel, setShowPanel] = useState(true);

  // Log panel state
  const [logs, setLogs] = useState<LogEntry[]>([]);
  const [isLogPanelCollapsed, setIsLogPanelCollapsed] = useState(false);
  const [logPanelHeight, setLogPanelHeight] = useState(() => {
    const saved = localStorage.getItem('hemis-log-panel-height');
    return saved ? parseInt(saved, 10) : 200;
  });
  const logIdRef = useRef(0);

  // Panel widths for resizable panels
  const [primarySidebarWidth, setPrimarySidebarWidth] = useState(() => {
    const saved = localStorage.getItem('hemis-primary-sidebar-width');
    return saved ? parseInt(saved, 10) : 260;
  });
  const [secondarySidebarWidth, setSecondarySidebarWidth] = useState(() => {
    const saved = localStorage.getItem('hemis-secondary-sidebar-width');
    return saved ? parseInt(saved, 10) : 300;
  });
  const [isResizing, setIsResizing] = useState<'primary' | 'secondary' | null>(null);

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
        setShowPrimarySidebar(!showPrimarySidebar);
      }
    };

    window.addEventListener('keydown', handleKeyDown);
    return () => window.removeEventListener('keydown', handleKeyDown);
  }, [selectedFilePath, showPrimarySidebar]);

  // Handle panel resizing
  useEffect(() => {
    if (!isResizing) return;

    const handleMouseMove = (e: MouseEvent) => {
      if (isResizing === 'primary') {
        const newWidth = Math.max(180, Math.min(500, e.clientX - 48)); // 48px activity bar
        setPrimarySidebarWidth(newWidth);
      } else if (isResizing === 'secondary') {
        const newWidth = Math.max(200, Math.min(500, window.innerWidth - e.clientX));
        setSecondarySidebarWidth(newWidth);
      }
    };

    const handleMouseUp = () => {
      setIsResizing(null);
      if (isResizing === 'primary') {
        localStorage.setItem('hemis-primary-sidebar-width', primarySidebarWidth.toString());
      } else if (isResizing === 'secondary') {
        localStorage.setItem('hemis-secondary-sidebar-width', secondarySidebarWidth.toString());
      }
    };

    document.addEventListener('mousemove', handleMouseMove);
    document.addEventListener('mouseup', handleMouseUp);

    return () => {
      document.removeEventListener('mousemove', handleMouseMove);
      document.removeEventListener('mouseup', handleMouseUp);
    };
  }, [isResizing, primarySidebarWidth, secondarySidebarWidth]);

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
      // Add to open files if not already open
      setOpenFiles(prev => {
        if (prev.some(f => f.path === path)) return prev;
        return [...prev, { path, name: path.split('/').pop() || path }];
      });
    }
  };

  const handleCloseFile = (path: string) => {
    setOpenFiles(prev => prev.filter(f => f.path !== path));
    if (selectedFilePath === path) {
      const remaining = openFiles.filter(f => f.path !== path);
      if (remaining.length > 0) {
        handleFileSelect(remaining[remaining.length - 1].path);
      } else {
        setSelectedFilePath(null);
        setCurrentFile(null);
      }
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

  // Activity bar button component
  const ActivityButton = ({ item, icon: Icon, label }: { item: ActivityItem; icon: any; label: string }) => (
    <button
      onClick={() => {
        if (activeActivity === item && showPrimarySidebar) {
          setShowPrimarySidebar(false);
        } else {
          setActiveActivity(item);
          setShowPrimarySidebar(true);
        }
      }}
      className="relative w-[48px] h-[48px] flex items-center justify-center transition-colors"
      style={{
        color: activeActivity === item && showPrimarySidebar
          ? colors.activityBarActiveForeground
          : colors.activityBarForeground,
      }}
      title={label}
    >
      <Icon className="w-[24px] h-[24px]" strokeWidth={1.5} />
      {activeActivity === item && showPrimarySidebar && (
        <div
          className="absolute left-0 top-0 bottom-0 w-[2px]"
          style={{ backgroundColor: colors.activityBarActiveForeground }}
        />
      )}
    </button>
  );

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
            style={{ backgroundColor: colors.sidebarBg, color: colors.success }}
          >
            ./scripts/hemis-start.sh
          </code>
        </div>
      </div>
    );
  }

  return (
    <div
      className="h-screen w-screen flex flex-col overflow-hidden"
      style={{ backgroundColor: colors.editorBg, cursor: isResizing ? 'col-resize' : 'default' }}
    >
      {/* =======================================================================
          TITLE BAR - macOS native title bar space with integrated toolbar
          Height: 35px
          ======================================================================= */}
      <header
        className="flex items-center h-[35px] select-none app-drag-region flex-shrink-0"
        style={{
          backgroundColor: colors.titleBarBg,
          borderBottom: `1px solid ${colors.border}`,
        }}
      >
        {/* Traffic light spacer */}
        <div className="w-[78px] flex-shrink-0" />

        {/* Title */}
        <div className="flex items-center gap-2 flex-1">
          <span className="text-[13px] font-medium" style={{ color: colors.textPrimary }}>Hemis</span>
          <span className="text-[11px]" style={{ color: colors.textMuted }}>- Second Brain for Code</span>
        </div>

        {/* Quick actions */}
        <div className="flex items-center gap-1 pr-3 app-no-drag">
          <button
            onClick={() => setIsSearchModalOpen(true)}
            className="flex items-center gap-1.5 px-2 py-1 rounded text-[11px] transition-colors"
            style={{ color: colors.textSecondary }}
            onMouseEnter={(e) => e.currentTarget.style.backgroundColor = colors.listHover}
            onMouseLeave={(e) => e.currentTarget.style.backgroundColor = 'transparent'}
          >
            <Search className="w-3.5 h-3.5" />
            <span className="hidden sm:inline">Search</span>
            <kbd
              className="px-1 py-0.5 rounded text-[10px] ml-1"
              style={{ backgroundColor: colors.listHover, color: colors.textMuted }}
            >
              Cmd+K
            </kbd>
          </button>

          <div className="flex items-center gap-1 px-2 py-1 rounded" style={{ backgroundColor: '#3FA26615' }}>
            <Wifi className="w-3 h-3" style={{ color: colors.success }} />
            <span className="text-[11px]" style={{ color: colors.success }}>Connected</span>
          </div>
        </div>
      </header>

      {/* =======================================================================
          MAIN CONTENT AREA - Activity bar + Sidebars + Editor + Panel
          ======================================================================= */}
      <div className="flex-1 flex overflow-hidden">
        {/* -----------------------------------------------------------------------
            ACTIVITY BAR - Left icon strip (48px wide)
            Icons: Explorer, Search, Git, Debug, Extensions, Notes
            ----------------------------------------------------------------------- */}
        <div
          className="flex flex-col flex-shrink-0"
          style={{
            width: '48px',
            backgroundColor: colors.activityBarBg,
            borderRight: `1px solid ${colors.border}`,
          }}
        >
          {/* Top icons */}
          <div className="flex flex-col">
            <ActivityButton item="explorer" icon={Files} label="Explorer (Cmd+Shift+E)" />
            <ActivityButton item="search" icon={Search} label="Search (Cmd+Shift+F)" />
            <ActivityButton item="git" icon={GitBranch} label="Source Control (Cmd+Shift+G)" />
            <ActivityButton item="debug" icon={Bug} label="Run and Debug (Cmd+Shift+D)" />
            <ActivityButton item="extensions" icon={Blocks} label="Extensions (Cmd+Shift+X)" />
          </div>

          {/* Spacer */}
          <div className="flex-1" />

          {/* Bottom icons */}
          <div className="flex flex-col pb-2">
            <ActivityButton item="notes" icon={StickyNote} label="Notes" />
            <button
              className="w-[48px] h-[48px] flex items-center justify-center transition-colors"
              style={{ color: colors.activityBarForeground }}
              title="Settings"
              onMouseEnter={(e) => e.currentTarget.style.color = colors.activityBarActiveForeground}
              onMouseLeave={(e) => e.currentTarget.style.color = colors.activityBarForeground}
            >
              <Settings className="w-[24px] h-[24px]" strokeWidth={1.5} />
            </button>
          </div>
        </div>

        {/* -----------------------------------------------------------------------
            PRIMARY SIDEBAR - Explorer / Search / etc based on activity
            ----------------------------------------------------------------------- */}
        {showPrimarySidebar && (
          <>
            <div
              className="flex flex-col flex-shrink-0 overflow-hidden"
              style={{
                width: `${primarySidebarWidth}px`,
                backgroundColor: colors.sidebarBg,
              }}
            >
              {/* Sidebar Header */}
              <div
                className="flex items-center h-[35px] px-5 flex-shrink-0"
                style={{ borderBottom: `1px solid ${colors.border}` }}
              >
                <span
                  className="text-[11px] font-medium uppercase tracking-wider"
                  style={{ color: colors.textMuted }}
                >
                  {activeActivity === 'explorer' ? 'Explorer' :
                   activeActivity === 'search' ? 'Search' :
                   activeActivity === 'git' ? 'Source Control' :
                   activeActivity === 'debug' ? 'Run and Debug' :
                   activeActivity === 'extensions' ? 'Extensions' :
                   'Notes'}
                </span>
              </div>

              {/* Sidebar Content */}
              <div className="flex-1 overflow-y-auto">
                {activeActivity === 'explorer' && (
                  <>
                    {filesLoading ? (
                      <div className="flex items-center justify-center p-4">
                        <RefreshCw className="w-4 h-4 animate-spin" style={{ color: colors.textMuted }} />
                      </div>
                    ) : filesError ? (
                      <div className="p-4 text-[13px]" style={{ color: colors.error }}>Error: {filesError}</div>
                    ) : (
                      <FileBrowser
                        files={convertToFileTree(files)}
                        onFileSelect={handleFileSelect}
                        selectedFile={selectedFilePath || undefined}
                      />
                    )}
                  </>
                )}

                {activeActivity === 'notes' && (
                  <div className="p-3">
                    {/* Notes search */}
                    <div className="relative mb-3">
                      <Search
                        className="absolute left-2.5 top-1/2 -translate-y-1/2 w-3.5 h-3.5"
                        style={{ color: colors.textMuted }}
                      />
                      <input
                        type="text"
                        placeholder="Search notes..."
                        value={notesSearchQuery}
                        onChange={(e) => setNotesSearchQuery(e.target.value)}
                        className="w-full pl-8 pr-3 py-1.5 text-[13px] rounded border outline-none"
                        style={{
                          backgroundColor: colors.inputBg,
                          color: colors.textPrimary,
                          borderColor: colors.border,
                        }}
                      />
                    </div>

                    {/* Tag tree */}
                    {tagTree.length > 0 && (
                      <div className="mb-3">
                        <button
                          onClick={() => setShowTagTree(!showTagTree)}
                          className="w-full flex items-center gap-2 text-[12px] py-1 transition-colors"
                          style={{ color: colors.textSecondary }}
                        >
                          {showTagTree ? (
                            <ChevronDown className="w-3.5 h-3.5" strokeWidth={1.5} />
                          ) : (
                            <ChevronRight className="w-3.5 h-3.5" strokeWidth={1.5} />
                          )}
                          <Tag className="w-3 h-3" />
                          <span className="uppercase tracking-wider">Tags</span>
                        </button>
                        {showTagTree && (
                          <div className="mt-1">
                            <TagTree
                              nodes={tagTree}
                              selectedTag={selectedTag || undefined}
                              onTagSelect={handleTagSelect}
                            />
                          </div>
                        )}
                      </div>
                    )}

                    {/* Notes list */}
                    {notesLoading ? (
                      <div className="flex items-center justify-center py-8">
                        <RefreshCw className="w-4 h-4 animate-spin" style={{ color: colors.textMuted }} />
                      </div>
                    ) : filteredNotes.length === 0 ? (
                      <div className="text-center py-8" style={{ color: colors.textMuted }}>
                        <StickyNote className="w-8 h-8 mx-auto mb-2 opacity-30" />
                        <p className="text-[12px]">No notes yet</p>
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
                )}

                {/* Placeholder for other activities */}
                {!['explorer', 'notes'].includes(activeActivity) && (
                  <div className="flex items-center justify-center h-full" style={{ color: colors.textMuted }}>
                    <p className="text-[12px]">{activeActivity} panel</p>
                  </div>
                )}
              </div>
            </div>

            {/* Primary sidebar resize handle */}
            <div
              className="w-[4px] cursor-col-resize flex-shrink-0 transition-colors hover:bg-[#007fd4]"
              style={{ backgroundColor: 'transparent' }}
              onMouseDown={() => setIsResizing('primary')}
            />
          </>
        )}

        {/* -----------------------------------------------------------------------
            EDITOR + PANEL AREA - Takes remaining space
            ----------------------------------------------------------------------- */}
        <div className="flex-1 flex flex-col min-w-0 overflow-hidden">
          {/* Editor Group */}
          <div className="flex-1 flex min-h-0 overflow-hidden">
            {/* Main Editor */}
            <div className="flex-1 min-w-0 overflow-hidden flex flex-col">
              {/* Tab Bar */}
              <TabBar
                openFiles={openFiles}
                activeFile={selectedFilePath}
                onSelectFile={handleFileSelect}
                onCloseFile={handleCloseFile}
              />

              {/* Breadcrumb */}
              {selectedFilePath && (
                <Breadcrumb path={selectedFilePath} />
              )}

              {/* Code Viewer */}
              <div className="flex-1 min-h-0">
                <CodeViewer
                  file={currentFile || undefined}
                  notes={selectedFilePath ? notes.filter(n => n.filePath === selectedFilePath) : []}
                  onASTNodeSelect={handleASTNodeSelect}
                  onNoteClick={handleNoteClickFromOverlay}
                  darkMode={true}
                />
              </div>
            </div>

            {/* Secondary sidebar resize handle */}
            {showSecondarySidebar && (
              <div
                className="w-[4px] cursor-col-resize flex-shrink-0 transition-colors hover:bg-[#007fd4]"
                style={{ backgroundColor: 'transparent' }}
                onMouseDown={() => setIsResizing('secondary')}
              />
            )}

            {/* -------------------------------------------------------------------
                SECONDARY SIDEBAR - Notes panel (right side)
                ------------------------------------------------------------------- */}
            {showSecondarySidebar && (
              <div
                className="flex flex-col flex-shrink-0 overflow-hidden"
                style={{
                  width: `${secondarySidebarWidth}px`,
                  backgroundColor: colors.sidebarBg,
                  borderLeft: `1px solid ${colors.border}`,
                }}
              >
                {/* Header with tabs */}
                <div
                  className="flex items-center h-[35px] px-3 flex-shrink-0"
                  style={{ borderBottom: `1px solid ${colors.border}` }}
                >
                  <div className="flex items-center gap-1">
                    <button
                      className="flex items-center gap-1.5 px-2 py-1 rounded text-[11px]"
                      style={{
                        backgroundColor: colors.listActive,
                        color: colors.textPrimary,
                      }}
                    >
                      <StickyNote className="w-3.5 h-3.5" />
                      Notes
                    </button>
                    <button
                      className="flex items-center gap-1.5 px-2 py-1 rounded text-[11px] transition-colors"
                      style={{ color: colors.textMuted }}
                      onMouseEnter={(e) => e.currentTarget.style.backgroundColor = colors.listHover}
                      onMouseLeave={(e) => e.currentTarget.style.backgroundColor = 'transparent'}
                    >
                      <MessageSquare className="w-3.5 h-3.5" />
                      Chat
                    </button>
                  </div>

                  <div className="flex-1" />

                  {selectedFilePath && (
                    <button
                      onClick={handleCreateNote}
                      className="p-1 rounded transition-colors"
                      style={{ color: colors.textMuted }}
                      onMouseEnter={(e) => {
                        e.currentTarget.style.backgroundColor = colors.listHover;
                        e.currentTarget.style.color = colors.textPrimary;
                      }}
                      onMouseLeave={(e) => {
                        e.currentTarget.style.backgroundColor = 'transparent';
                        e.currentTarget.style.color = colors.textMuted;
                      }}
                      title="New Note (Cmd+N)"
                    >
                      <Plus className="w-4 h-4" />
                    </button>
                  )}
                </div>

                {/* Notes content */}
                <div className="flex-1 overflow-y-auto p-3">
                  {/* Notes search */}
                  <div className="relative mb-3">
                    <Search
                      className="absolute left-2.5 top-1/2 -translate-y-1/2 w-3.5 h-3.5"
                      style={{ color: colors.textMuted }}
                    />
                    <input
                      type="text"
                      placeholder="Search notes..."
                      value={notesSearchQuery}
                      onChange={(e) => setNotesSearchQuery(e.target.value)}
                      className="w-full pl-8 pr-3 py-1.5 text-[13px] rounded border outline-none"
                      style={{
                        backgroundColor: colors.inputBg,
                        color: colors.textPrimary,
                        borderColor: colors.border,
                      }}
                    />
                  </div>

                  {/* Tags section */}
                  {tagTree.length > 0 && (
                    <div className="mb-3">
                      <button
                        onClick={() => setShowTagTree(!showTagTree)}
                        className="w-full flex items-center gap-2 text-[12px] py-1 transition-colors"
                        style={{ color: colors.textSecondary }}
                      >
                        {showTagTree ? (
                          <ChevronDown className="w-3.5 h-3.5" strokeWidth={1.5} />
                        ) : (
                          <ChevronRight className="w-3.5 h-3.5" strokeWidth={1.5} />
                        )}
                        <Tag className="w-3 h-3" />
                        <span className="uppercase tracking-wider">Tags</span>
                      </button>
                      {showTagTree && (
                        <div className="mt-1">
                          <TagTree
                            nodes={tagTree}
                            selectedTag={selectedTag || undefined}
                            onTagSelect={handleTagSelect}
                          />
                        </div>
                      )}
                    </div>
                  )}

                  {/* Selected tag filter */}
                  {selectedTag && (
                    <div
                      className="mb-3 px-2 py-1.5 flex items-center justify-between rounded"
                      style={{ backgroundColor: `${colors.accent}20` }}
                    >
                      <span className="text-[11px]" style={{ color: colors.accent }}>
                        Filtering: {selectedTag}
                      </span>
                      <button
                        onClick={() => setSelectedTag(null)}
                        className="text-[11px] hover:underline"
                        style={{ color: colors.accent }}
                      >
                        Clear
                      </button>
                    </div>
                  )}

                  {/* Notes list */}
                  {notesLoading ? (
                    <div className="flex items-center justify-center py-8">
                      <RefreshCw className="w-4 h-4 animate-spin" style={{ color: colors.textMuted }} />
                    </div>
                  ) : notesError ? (
                    <div className="text-[12px]" style={{ color: colors.error }}>Error: {notesError}</div>
                  ) : filteredNotes.length === 0 ? (
                    <div className="text-center py-8" style={{ color: colors.textMuted }}>
                      <StickyNote className="w-8 h-8 mx-auto mb-2 opacity-30" />
                      <p className="text-[12px]">
                        {selectedTag ? `No notes with tag "${selectedTag}"` :
                         notesSearchQuery.trim() ? `No notes matching "${notesSearchQuery}"` :
                         'No notes yet'}
                      </p>
                      {selectedFilePath && !selectedTag && !notesSearchQuery.trim() && (
                        <button
                          onClick={handleCreateNote}
                          className="mt-2 text-[11px] hover:underline"
                          style={{ color: colors.accent }}
                        >
                          Create your first note
                        </button>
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
            )}
          </div>

          {/* -----------------------------------------------------------------------
              PANEL - Bottom panel (Terminal/Output/Problems)
              ----------------------------------------------------------------------- */}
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
      </div>

      {/* =======================================================================
          STATUS BAR - Bottom bar
          Height: 22px
          ======================================================================= */}
      <StatusBar
        isConnected={connected}
        currentFile={selectedFilePath || undefined}
        line={cursorPosition?.line}
        column={cursorPosition?.column}
        gitBranch="main"
      />

      {/* =======================================================================
          MODALS AND OVERLAYS
          ======================================================================= */}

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
