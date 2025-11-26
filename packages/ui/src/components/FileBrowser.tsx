import React, { useState } from 'react';
import { Icon } from '@iconify/react';
import { ChevronRight, ChevronDown, Folder } from 'lucide-react';
import { cn } from '../lib/utils';
import { cursorColors } from '../theme/cursor';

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

// Get VS Code icon name based on file extension
const getVSCodeIcon = (filename: string, isDirectory: boolean, isOpen: boolean = false): string => {
  if (isDirectory) {
    return isOpen ? 'vscode-icons:default-folder-opened' : 'vscode-icons:default-folder';
  }

  const ext = filename.split('.').pop()?.toLowerCase();
  const basename = filename.toLowerCase();

  // Check special filenames first
  if (basename === 'package.json') return 'vscode-icons:file-type-npm';
  if (basename === 'tsconfig.json') return 'vscode-icons:file-type-tsconfig';
  if (basename === '.gitignore') return 'vscode-icons:file-type-git';
  if (basename === 'dockerfile') return 'vscode-icons:file-type-docker';
  if (basename === 'readme.md') return 'vscode-icons:file-type-readme';
  if (basename === 'license' || basename === 'license.md') return 'vscode-icons:file-type-license';
  if (basename === '.env') return 'vscode-icons:file-type-dotenv';
  if (basename === 'cargo.toml') return 'vscode-icons:file-type-cargo';
  if (basename === 'cargo.lock') return 'vscode-icons:file-type-cargo';

  // By extension
  switch (ext) {
    case 'ts':
      return 'vscode-icons:file-type-typescript';
    case 'tsx':
      return 'vscode-icons:file-type-reactts';
    case 'js':
      return 'vscode-icons:file-type-js';
    case 'jsx':
      return 'vscode-icons:file-type-reactjs';
    case 'lisp':
    case 'cl':
    case 'lsp':
      return 'vscode-icons:file-type-lisp';
    case 'asd':
      return 'vscode-icons:file-type-lisp';
    case 'py':
      return 'vscode-icons:file-type-python';
    case 'rb':
      return 'vscode-icons:file-type-ruby';
    case 'go':
      return 'vscode-icons:file-type-go';
    case 'rs':
      return 'vscode-icons:file-type-rust';
    case 'c':
      return 'vscode-icons:file-type-c';
    case 'cpp':
    case 'cc':
    case 'cxx':
      return 'vscode-icons:file-type-cpp';
    case 'h':
    case 'hpp':
      return 'vscode-icons:file-type-cheader';
    case 'java':
      return 'vscode-icons:file-type-java';
    case 'json':
      return 'vscode-icons:file-type-json';
    case 'yaml':
    case 'yml':
      return 'vscode-icons:file-type-yaml';
    case 'toml':
      return 'vscode-icons:file-type-toml';
    case 'md':
    case 'mdx':
      return 'vscode-icons:file-type-markdown';
    case 'txt':
      return 'vscode-icons:file-type-text';
    case 'html':
    case 'htm':
      return 'vscode-icons:file-type-html';
    case 'css':
      return 'vscode-icons:file-type-css';
    case 'scss':
      return 'vscode-icons:file-type-scss';
    case 'less':
      return 'vscode-icons:file-type-less';
    case 'svg':
      return 'vscode-icons:file-type-svg';
    case 'png':
    case 'jpg':
    case 'jpeg':
    case 'gif':
    case 'webp':
    case 'ico':
      return 'vscode-icons:file-type-image';
    case 'sh':
    case 'bash':
    case 'zsh':
      return 'vscode-icons:file-type-shell';
    case 'sql':
      return 'vscode-icons:file-type-sql';
    case 'xml':
      return 'vscode-icons:file-type-xml';
    case 'lock':
      return 'vscode-icons:file-type-lock';
    case 'log':
      return 'vscode-icons:file-type-log';
    case 'env':
      return 'vscode-icons:file-type-dotenv';
    case 'ini':
    case 'conf':
    case 'config':
      return 'vscode-icons:file-type-config';
    default:
      return 'vscode-icons:default-file';
  }
};

const FileTreeItem: React.FC<{
  node: FileNode;
  level: number;
  onSelect: (path: string) => void;
  selectedPath?: string;
}> = ({ node, level, onSelect, selectedPath }) => {
  const [isExpanded, setIsExpanded] = useState(level === 0);
  const [isHovered, setIsHovered] = useState(false);
  const isSelected = selectedPath === node.path;
  const isDirectory = node.type === 'directory';

  const handleClick = () => {
    if (isDirectory) {
      setIsExpanded(!isExpanded);
    } else {
      onSelect(node.path);
    }
  };

  // VS Code uses 8px indent per level, with twisty taking 16px
  const indent = level * 8;
  const rowBackground = isSelected ? cursorColors.listActive : (isHovered ? cursorColors.listHover : 'transparent');
  const rowColor = isSelected ? cursorColors.textPrimary : cursorColors.textSecondary;

  return (
    <div>
      <div
        className={cn(
          'flex items-center h-[22px] cursor-pointer select-none rounded-sm transition-colors'
        )}
        style={{
          paddingLeft: `${indent + 4}px`,
          paddingRight: '8px',
          backgroundColor: rowBackground,
          color: rowColor,
        }}
        onClick={handleClick}
        onMouseEnter={() => setIsHovered(true)}
        onMouseLeave={() => setIsHovered(false)}
      >
        {/* Twisty/expand collapse indicator - VS Code style */}
        <span className="w-[16px] h-[22px] flex items-center justify-center flex-shrink-0">
          {isDirectory && (
            isExpanded
              ? <ChevronDown className="w-[16px] h-[16px]" strokeWidth={1} color={cursorColors.textMuted} />
              : <ChevronRight className="w-[16px] h-[16px]" strokeWidth={1} color={cursorColors.textMuted} />
          )}
        </span>

        {/* File/folder icon */}
        <Icon
          icon={getVSCodeIcon(node.name, isDirectory, isExpanded)}
          className="w-[16px] h-[16px] mr-[6px] flex-shrink-0"
          color={isSelected ? cursorColors.textPrimary : cursorColors.textMuted}
        />

        {/* Name - VS Code uses system font at 13px */}
        <span className="truncate text-[13px] leading-[22px]">{node.name}</span>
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
      <div className="p-4 text-sm text-center" style={{ color: cursorColors.textMuted }}>
        <Folder className="w-8 h-8 mx-auto mb-2" style={{ color: cursorColors.textMuted }} />
        <p>No files found</p>
        <p className="text-xs mt-1" style={{ color: cursorColors.textSecondary }}>Open a project to browse code</p>
      </div>
    );
  }

  return (
    <div
      className="h-full overflow-y-auto py-1"
      style={{ color: cursorColors.textPrimary }}
    >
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
