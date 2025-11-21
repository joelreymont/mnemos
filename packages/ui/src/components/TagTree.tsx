import React, { useState } from 'react';
import type { TagNode } from '../utils/tags';

interface TagTreeProps {
  nodes: TagNode[];
  selectedTag?: string;
  onTagSelect: (tag: string) => void;
}

interface TagTreeItemProps {
  node: TagNode;
  level: number;
  selectedTag?: string;
  onTagSelect: (tag: string) => void;
}

const TagTreeItem: React.FC<TagTreeItemProps> = ({ node, level, selectedTag, onTagSelect }) => {
  const [isExpanded, setIsExpanded] = useState(level === 0);
  const hasChildren = node.children.length > 0;
  const isSelected = selectedTag === node.fullPath;

  const handleClick = () => {
    if (hasChildren) {
      setIsExpanded(!isExpanded);
    }
    onTagSelect(node.fullPath);
  };

  return (
    <div>
      <div
        className={`
          flex items-center px-2 py-1 cursor-pointer hover:bg-gray-100 text-sm rounded
          ${isSelected ? 'bg-blue-50 text-blue-700 font-medium' : 'text-gray-700'}
        `}
        style={{ paddingLeft: `${level * 12 + 8}px` }}
        onClick={handleClick}
      >
        {hasChildren && (
          <span className="mr-1 text-xs">{isExpanded ? '▼' : '▶'}</span>
        )}
        <span className="mr-2 text-xs">🏷️</span>
        <span className="flex-1 truncate">
          {node.name}
        </span>
        {node.noteCount > 0 && (
          <span className="text-xs text-gray-500 ml-2">
            {node.noteCount}
          </span>
        )}
      </div>
      {hasChildren && isExpanded && (
        <div>
          {node.children.map(child => (
            <TagTreeItem
              key={child.fullPath}
              node={child}
              level={level + 1}
              selectedTag={selectedTag}
              onTagSelect={onTagSelect}
            />
          ))}
        </div>
      )}
    </div>
  );
};

export const TagTree: React.FC<TagTreeProps> = ({ nodes, selectedTag, onTagSelect }) => {
  if (nodes.length === 0) {
    return (
      <div className="text-sm text-gray-500 text-center py-4">
        No tags yet
      </div>
    );
  }

  return (
    <div className="space-y-1">
      {nodes.map(node => (
        <TagTreeItem
          key={node.fullPath}
          node={node}
          level={0}
          selectedTag={selectedTag}
          onTagSelect={onTagSelect}
        />
      ))}
    </div>
  );
};
