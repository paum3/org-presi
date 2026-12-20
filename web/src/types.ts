export interface Media {
  kind: 'image' | 'video' | 'youtube' | 'vimeo';
  src: string;
}

/** One Org heading, as sent by Emacs. Coordinates are relative to the parent. */
export interface PNode {
  id: string;
  parent: string | null;
  level: number;
  order: number;
  title: string;
  tags: string[];
  x: number | null;
  y: number | null;
  scale: number | null;
  rot: number | null;
  w: number | null;
  h: number | null;
  type: string;
  media: Media | null;
  html: string;
  /** Exact Org text of the heading body (for the editor). */
  body: string;
  notes: string;
  links: string[];
  noedge: string[];
  edgeStyle: string | null;
  line: number;
}

export interface State {
  type: 'state';
  version: number;
  file: string;
  title: string;
  /** client id -> last operation sequence number Emacs has applied */
  acks: Record<string, number>;
  nodes: PNode[];
}

export interface FocusMsg {
  type: 'focus';
  id: string;
}
