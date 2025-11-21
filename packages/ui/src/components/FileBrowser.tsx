import React, { useState } from 'react';

interface FileNode {
  name: string;
  path: string;
  type: 'file' | 'directory';
  children?: FileNode[];
}

interface FileBrowserProps {
  files: FileNode[];
  onFileSelect: (path: string) => void;
  selectedFile?: string;
}

const FileTreeItem: React.FC<{
  node: FileNode;
  level: number;
  onSelect: (path: string) => void;
  selectedPath?: string;
}> = ({ node, level, onSelect, selectedPath }) => {
  const [isExpanded, setIsExpanded] = useState(level === 0);
  const isSelected = selectedPath === node.path;

  const handleClick = () => {
    if (node.type === 'directory') {
      setIsExpanded(!isExpanded);
    } else {
      onSelect(node.path);
    }
  };

  return (
    <div>
      <div
        className={`
          flex items-center px-2 py-1 cursor-pointer hover:bg-gray-100 text-sm
          ${isSelected ? 'bg-blue-50 text-blue-700' : 'text-gray-700'}
        `}
        style={{ paddingLeft: `${level * 12 + 8}px` }}
        onClick={handleClick}
      >
        {node.type === 'directory' && (
          <span className="mr-1 text-xs">{isExpanded ? '▼' : '▶'}</span>
        )}
        <span className="mr-2">{node.type === 'directory' ? '📁' : '📄'}</span>
        <span className="truncate">{node.name}</span>
      </div>
      {node.type === 'directory' && isExpanded && node.children && (
        <div>
          {node.children.map((child) => (
            <FileTreeItem
              key={child.path}
              node={child}
              level={level + 1}
              onSelect={onSelect}
              selectedPath={selectedPath}
            />
          ))}
        </div>
      )}
    </div>
  );
};

export const FileBrowser: React.FC<FileBrowserProps> = ({
  files,
  onFileSelect,
  selectedFile,
}) => {
  if (files.length === 0) {
    return (
      <div className="p-4 text-sm text-gray-500">
        No files found. Open a project to browse code.
      </div>
    );
  }

  return (
    <div className="h-full overflow-y-auto">
      {files.map((node) => (
        <FileTreeItem
          key={node.path}
          node={node}
          level={0}
          onSelect={onFileSelect}
          selectedPath={selectedFile}
        />
      ))}
    </div>
  );
};
