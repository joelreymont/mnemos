// Utility functions for working with hierarchical tags

export interface TagNode {
  name: string;
  fullPath: string;
  children: TagNode[];
  noteCount: number;
}

/**
 * Parse a hierarchical tag string into parts
 * Example: "project/backend/api" => ["project", "backend", "api"]
 */
export function parseTag(tag: string): string[] {
  return tag.split('/').filter(part => part.length > 0);
}

/**
 * Build a hierarchical tag tree from a flat list of tags
 * @param tags Array of tag strings (e.g., ["project", "project/backend", "ui/components"])
 * @param noteCountByTag Map of tag paths to note counts
 * @returns Root tag nodes
 */
export function buildTagTree(
  tags: string[],
  noteCountByTag: Map<string, number> = new Map()
): TagNode[] {
  const rootNodes: TagNode[] = [];
  const nodeMap = new Map<string, TagNode>();

  // Sort tags to ensure parents come before children
  const sortedTags = [...tags].sort();

  for (const tag of sortedTags) {
    const parts = parseTag(tag);
    let currentPath = '';

    for (let i = 0; i < parts.length; i++) {
      const part = parts[i];
      const parentPath = currentPath;
      currentPath = currentPath ? `${currentPath}/${part}` : part;

      // Skip if already processed
      if (nodeMap.has(currentPath)) continue;

      // Create node
      const node: TagNode = {
        name: part,
        fullPath: currentPath,
        children: [],
        noteCount: noteCountByTag.get(currentPath) || 0,
      };

      nodeMap.set(currentPath, node);

      // Add to parent or root
      if (parentPath) {
        const parent = nodeMap.get(parentPath);
        if (parent) {
          parent.children.push(node);
        }
      } else {
        rootNodes.push(node);
      }
    }
  }

  return rootNodes;
}

/**
 * Get all tags from notes (flattened)
 */
export function extractAllTags(notes: Array<{ tags?: string[] }>): string[] {
  const tagSet = new Set<string>();

  notes.forEach(note => {
    note.tags?.forEach(tag => {
      // Add the tag itself
      tagSet.add(tag);

      // Also add all parent tags
      const parts = parseTag(tag);
      let path = '';
      for (const part of parts) {
        path = path ? `${path}/${part}` : part;
        tagSet.add(path);
      }
    });
  });

  return Array.from(tagSet).sort();
}

/**
 * Count notes for each tag (including children)
 */
export function countNotesByTag(notes: Array<{ tags?: string[] }>): Map<string, number> {
  const counts = new Map<string, number>();

  notes.forEach(note => {
    const processedTags = new Set<string>();

    note.tags?.forEach(tag => {
      // Count for this tag and all parents
      const parts = parseTag(tag);
      let path = '';

      for (const part of parts) {
        path = path ? `${path}/${part}` : part;
        if (!processedTags.has(path)) {
          counts.set(path, (counts.get(path) || 0) + 1);
          processedTags.add(path);
        }
      }
    });
  });

  return counts;
}

/**
 * Check if a note matches a tag filter (includes children)
 */
export function noteMatchesTagFilter(
  note: { tags?: string[] },
  filterTag: string
): boolean {
  if (!note.tags || note.tags.length === 0) return false;

  return note.tags.some(tag => {
    // Exact match or child of filter tag
    return tag === filterTag || tag.startsWith(`${filterTag}/`);
  });
}
