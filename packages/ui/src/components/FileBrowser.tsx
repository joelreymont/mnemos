import React, { useState } from 'react';
import {
  ChevronRight,
  ChevronDown,
  Folder,
  FolderOpen,
  File,
  FileCode,
  FileJson,
  FileText,
  FileType,
  Image,
  Settings,
  Package,
} from 'lucide-react';
import { cn } from '../lib/utils';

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

// Get icon based on file extension
const getFileIcon = (filename: string) => {
  const ext = filename.split('.').pop()?.toLowerCase();

  switch (ext) {
    case 'ts':
    case 'tsx':
    case 'js':
    case 'jsx':
    case 'lisp':
    case 'py':
    case 'rb':
    case 'go':
    case 'rs':
    case 'c':
    case 'cpp':
    case 'h':
    case 'java':
      return <FileCode className="w-4 h-4 text-blue-400" />;
    case 'json':
      return <FileJson className="w-4 h-4 text-yellow-400" />;
    case 'md':
    case 'mdx':
    case 'txt':
      return <FileText className="w-4 h-4 text-gray-400" />;
    case 'css':
    case 'scss':
    case 'less':
      return <FileType className="w-4 h-4 text-purple-400" />;
    case 'png':
    case 'jpg':
    case 'jpeg':
    case 'gif':
    case 'svg':
    case 'ico':
      return <Image className="w-4 h-4 text-green-400" />;
    case 'yaml':
    case 'yml':
    case 'toml':
    case 'ini':
    case 'env':
      return <Settings className="w-4 h-4 text-gray-400" />;
    case 'lock':
      return <Package className="w-4 h-4 text-orange-400" />;
    default:
      return <File className="w-4 h-4 text-gray-400" />;
  }
};

const FileTreeItem: React.FC<{
  node: FileNode;
  level: number;
  onSelect: (path: string) => void;
  selectedPath?: string;
}> = ({ node, level, onSelect, selectedPath }) => {
  const [isExpanded, setIsExpanded] = useState(level === 0);
  const isSelected = selectedPath === node.path;
  const isDirectory = node.type === 'directory';

  const handleClick = () => {
    if (isDirectory) {
      setIsExpanded(!isExpanded);
    } else {
      onSelect(node.path);
    }
  };

  return (
    <div>
      <div
        className={cn(
          'flex items-center py-1 cursor-pointer transition-colors text-sm',
          'hover:bg-gray-100 dark:hover:bg-gray-700/50',
          isSelected && 'bg-blue-50 dark:bg-blue-900/30 text-blue-700 dark:text-blue-300',
          !isSelected && 'text-gray-700 dark:text-gray-300'
        )}
        style={{ paddingLeft: `${level * 12 + 8}px`, paddingRight: '8px' }}
        onClick={handleClick}
      >
        {/* Expand/collapse indicator */}
        <span className="w-4 h-4 flex items-center justify-center flex-shrink-0">
          {isDirectory && (
            isExpanded
              ? <ChevronDown className="w-3.5 h-3.5 text-gray-400" />
              : <ChevronRight className="w-3.5 h-3.5 text-gray-400" />
          )}
        </span>

        {/* Icon */}
        <span className="mr-2 flex-shrink-0">
          {isDirectory
            ? (isExpanded
                ? <FolderOpen className="w-4 h-4 text-amber-400" />
                : <Folder className="w-4 h-4 text-amber-400" />)
            : getFileIcon(node.name)
          }
        </span>

        {/* Name */}
        <span className="truncate">{node.name}</span>
      </div>

      {/* Children */}
      {isDirectory && isExpanded && node.children && (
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
      <div className="p-4 text-sm text-gray-500 dark:text-gray-400 text-center">
        <Folder className="w-8 h-8 mx-auto mb-2 text-gray-400" />
        <p>No files found</p>
        <p className="text-xs mt-1">Open a project to browse code</p>
      </div>
    );
  }

  return (
    <div className="h-full overflow-y-auto py-1">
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
