export interface Media {
  kind: 'image' | 'video' | 'youtube' | 'vimeo' | 'pdf' | 'web';
  /** For web: URL of the page screenshot once it exists. */
  thumb?: string | null;
  /** For pdf in the static export: script with the PDF bytes. */
  data?: string | null;
  /** For web: screenshot state. */
  status?: 'ready' | 'loading' | 'failed';
  /** For pdf: file URL, optionally with #page=N (start page). */
  src: string;
}

/** One Org heading, as sent by Emacs. Coordinates are relative to the parent. */
export interface PNode {
  id: string;
  parent: string | null;
  level: number;
  order: number;
  /** Exact Org text of the heading (for the editor). */
  title: string;
  /** The heading exported to HTML (emphasis, links, LaTeX). */
  titleHtml?: string;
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
  /** Custom background / text colour (PS_BG / PS_FG), any CSS colour. */
  bg?: string | null;
  fg?: string | null;
  line: number;
  /** Embedded content of another file (written back to that file). */
  ext?: boolean;
  /** For type "embed": where the content comes from, or why it failed. */
  embed?: { src: string; error: string | null } | null;
}

export interface State {
  type: 'state';
  version: number;
  file: string;
  title: string;
  /** The #+TITLE keyword, or null when the file has none. */
  docTitle?: string | null;
  /** Presentation-wide PS_* settings (#+PROPERTY: PS_BG #123456). */
  settings?: Record<string, string>;
  /** client id -> last operation sequence number Emacs has applied */
  acks: Record<string, number>;
  nodes: PNode[];
}

export interface FocusMsg {
  type: 'focus';
  id: string;
}

/** The blank board covering the presentation (M-x org-presi-board). */
export interface BoardMsg {
  type: 'board';
  on: boolean;
  text: string;
  /** Cursor position in characters (code points). */
  caret: number;
  /** Blink period of the cursor in seconds; 0 = steady. */
  blink?: number;
}
