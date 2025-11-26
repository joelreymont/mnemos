import React, { useState } from 'react';
import type { TagNode } from '../utils/tags';
import { ChevronDown, ChevronRight, Tag as TagIcon } from 'lucide-react';
import { cursorColors } from '../theme/cursor';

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
  const [isHovered, setIsHovered] = useState(false);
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
        className="flex items-center px-2 py-1 cursor-pointer text-sm rounded-sm select-none transition-colors"
        style={{
          paddingLeft: `${level * 12 + 8}px`,
          backgroundColor: isSelected ? cursorColors.listActive : (isHovered ? cursorColors.listHover : 'transparent'),
          color: isSelected ? cursorColors.textPrimary : cursorColors.textSecondary,
        }}
        onClick={handleClick}
        onMouseEnter={() => setIsHovered(true)}
        onMouseLeave={() => setIsHovered(false)}
      >
        {hasChildren && (
          <span className="mr-1">
            {isExpanded ? (
              <ChevronDown className="w-3 h-3" strokeWidth={1.5} />
            ) : (
              <ChevronRight className="w-3 h-3" strokeWidth={1.5} />
            )}
          </span>
        )}
        {!hasChildren && <span className="mr-1 w-3" />}
        <TagIcon className="w-3 h-3 mr-2" strokeWidth={1.5} style={{ color: cursorColors.textMuted }} />
        <span className="flex-1 truncate">
          {node.name}
        </span>
        {node.noteCount > 0 && (
          <span className="text-xs ml-2" style={{ color: cursorColors.textMuted }}>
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
      <div className="text-sm text-center py-4" style={{ color: cursorColors.textMuted }}>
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
