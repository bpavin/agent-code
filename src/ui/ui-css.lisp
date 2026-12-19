(defpackage :agent-code/src/ui/ui-css
  (:use :cl)
  (:nicknames :ui-css)
  (:export #:*chat-css*))

(in-package :agent-code/src/ui/ui-css)

(defparameter *chat-css*
  "
/* Reset & Base */
*, *::before, *::after { box-sizing: border-box; margin: 0; padding: 0; }
html, body { height: 100%; overflow: hidden; }

body {
  font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Oxygen, Ubuntu, Cantarell, sans-serif;
  background: #1e1e2e;
  color: #cdd6f4;
  display: flex;
  height: 100vh;
}

.app-container {
  display: flex;
  width: 100%;
  height: 100%;
}

/* ── Session Sidebar ───────────────────────────── */

.session-sidebar {
  width: 200px;
  min-width: 200px;
  background: #181825;
  border-right: 1px solid #313244;
  display: flex;
  flex-direction: column;
  padding: 8px;
  gap: 4px;
  overflow-y: auto;
}

.session-sidebar h3 {
  color: #a6adc8;
  font-size: 12px;
  text-transform: uppercase;
  letter-spacing: 1px;
  padding: 8px 8px 4px;
  margin: 0;
}

.session-button {
  background: #313244;
  color: #cdd6f4;
  border: 1px solid #45475a;
  border-radius: 6px;
  padding: 8px 12px;
  cursor: pointer;
  font-size: 13px;
  text-align: left;
  transition: background 0.2s, border-color 0.2s;
  width: 100%;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}

.session-button:hover {
  background: #45475a;
  border-color: #585b70;
}

.session-button.active {
  background: #45475a;
  border-color: #89b4fa;
  color: #89b4fa;
}

.new-session-button {
  background: #a6e3a1;
  color: #1e1e2e;
  border: none;
  border-radius: 6px;
  padding: 8px 12px;
  cursor: pointer;
  font-size: 13px;
  font-weight: 600;
  margin-top: auto;
  transition: background 0.2s;
}

.new-session-button:hover {
  background: #94e2d5;
}

/* ── Chat Container ────────────────────────────── */

.chat-container {
  flex: 1;
  display: flex;
  flex-direction: column;
  height: 100%;
  max-width: calc(100% - 200px);
}

/* ── Header ────────────────────────────────────── */

.header {
  background: #181825;
  padding: 16px 24px;
  border-bottom: 1px solid #313244;
  flex-shrink: 0;
}

.header h1 {
  font-size: 18px;
  font-weight: 600;
  color: #cdd6f4;
  margin: 0;
}

.header .session-name {
  font-size: 13px;
  color: #a6adc8;
  margin-top: 4px;
}

/* ── Message Area ──────────────────────────────── */

.message-area {
  flex: 1;
  overflow-y: auto;
  padding: 16px 24px;
  display: flex;
  flex-direction: column;
  gap: 8px;
  scroll-behavior: smooth;
}

.message-area.instant-scroll {
  scroll-behavior: auto;
}


.message-area::-webkit-scrollbar {
  width: 8px;
}

.message-area::-webkit-scrollbar-track {
  background: transparent;
}

.message-area::-webkit-scrollbar-thumb {
  background: #45475a;
  border-radius: 4px;
}

.message-area::-webkit-scrollbar-thumb:hover {
  background: #585b70;
}

/* ── Messages ──────────────────────────────────── */

.message {
  max-width: 80%;
  padding: 10px 16px;
  border-radius: 12px;
  font-size: 14px;
  line-height: 1.5;
  word-wrap: break-word;
  position: relative;
  animation: fadeIn 0.3s ease;
}

@keyframes fadeIn {
  from { opacity: 0; transform: translateY(4px); }
  to { opacity: 1; transform: translateY(0); }
}

.message.user {
  align-self: flex-end;
  background: #89b4fa;
  color: #1e1e2e;
  border-bottom-right-radius: 4px;
}

.message.agent {
  align-self: flex-start;
  background: #313244;
  color: #cdd6f4;
  border-bottom-left-radius: 4px;
}

.message.system {
  align-self: center;
  background: #45475a;
  color: #a6adc8;
  font-size: 13px;
  padding: 6px 16px;
  border-radius: 20px;
}

.message.condition {
  align-self: flex-start;
  background: transparent;
  color: #a6adc8;
  font-size: 12px;
  font-family: 'SFMono-Regular', Consolas, 'Liberation Mono', Menlo, monospace;
  padding: 4px 8px;
  border-radius: 6px;
}

.message.condition:hover {
  background: rgba(69, 71, 90, 0.3);
}

/* Lazy history loading: older messages stay in the DOM but are hidden */

.message-hidden {
  display: none;
}


/* ── Fork Button ───────────────────────────────── */

.fork-button {
  background: transparent;
  color: #89b4fa;
  border: 1px solid #89b4fa;
  border-radius: 4px;
  padding: 2px 8px;
  font-size: 11px;
  cursor: pointer;
  transition: background 0.2s, color 0.2s;
  opacity: 0.7;
  margin-left: 4px;
  flex-shrink: 0;
}

.fork-button:hover {
  background: #89b4fa;
  color: #1e1e2e;
  opacity: 1;
}

/* ── Condition Details ─────────────────────────── */

.condition-details {
  display: inline;
}

.condition-details summary {
  cursor: pointer;
  color: #89b4fa;
  font-size: 11px;
  display: inline;
}

.condition-details-content {
  background: #181825;
  color: #cdd6f4;
  padding: 8px;
  border-radius: 6px;
  font-size: 12px;
  max-height: 300px;
  overflow: auto;
  white-space: pre-wrap;
  word-break: break-all;
  margin-top: 4px;
  border: 1px solid #313244;
}

/* ── Typing Indicator ──────────────────────────── */

.typing-indicator {
  align-self: flex-start;
  display: flex;
  align-items: center;
  gap: 4px;
  padding: 10px 16px;
  background: #313244;
  border-radius: 12px;
  border-bottom-left-radius: 4px;
  visibility: hidden;
}

.typing-indicator.visible {
  visibility: visible;
}

.typing-dot {
  width: 8px;
  height: 8px;
  background: #a6adc8;
  border-radius: 50%;
  animation: bounce 1.4s infinite ease-in-out both;
}

.typing-dot:nth-child(1) { animation-delay: -0.32s; }
.typing-dot:nth-child(2) { animation-delay: -0.16s; }
.typing-dot:nth-child(3) { animation-delay: 0s; }

@keyframes bounce {
  0%, 80%, 100% { transform: scale(0); }
  40% { transform: scale(1); }
}

/* ── Input Area ────────────────────────────────── */

.input-area {
  display: flex;
  gap: 8px;
  padding: 16px 24px;
  background: #181825;
  border-top: 1px solid #313244;
  flex-shrink: 0;
}

.chat-input {
  flex: 1;
  padding: 12px 16px;
  border: 1px solid #45475a;
  border-radius: 8px;
  background: #313244;
  color: #cdd6f4;
  font-size: 14px;
  font-family: inherit;
  resize: none;
  outline: none;
  transition: border-color 0.2s;
  min-height: 44px;
  max-height: 120px;
}

.chat-input:focus {
  border-color: #89b4fa;
}

.chat-input:disabled {
  opacity: 0.5;
  cursor: not-allowed;
}

.chat-input::placeholder {
  color: #6c7086;
}

.send-button {
  padding: 8px 20px;
  background: #89b4fa;
  color: #1e1e2e;
  border: none;
  border-radius: 8px;
  cursor: pointer;
  font-size: 14px;
  font-weight: 600;
  transition: background 0.2s;
  align-self: flex-end;
  height: 44px;
}

.send-button:hover {
  background: #74c7ec;
}
.send-button:disabled {
  opacity: 0.5;
  cursor: not-allowed;
}

/* ── Project Path Input ────────────────────────── */

.project-path-section {
  padding: 8px;
  border-bottom: 1px solid #313244;
  margin-bottom: 4px;
}

.project-path-label {
  color: #a6adc8;
  font-size: 11px;
  text-transform: uppercase;
  letter-spacing: 1px;
  padding: 4px 0;
  margin-bottom: 4px;
}

.project-path-input-row {
  display: flex;
  gap: 4px;
}

.project-path-input {
  flex: 1;
  padding: 6px 8px;
  border: 1px solid #45475a;
  border-radius: 4px;
  background: #313244;
  color: #cdd6f4;
  font-size: 12px;
  font-family: inherit;
  outline: none;
  transition: border-color 0.2s;
  min-width: 0;
}

.project-path-input:focus {
  border-color: #89b4fa;
}

.project-path-input::placeholder {
  color: #6c7086;
}

.project-path-set-btn {
  padding: 6px 10px;
  background: #a6e3a1;
  color: #1e1e2e;
  border: none;
  border-radius: 4px;
  cursor: pointer;
  font-size: 11px;
  font-weight: 600;
  transition: background 0.2s;
  white-space: nowrap;
}

.project-path-set-btn:hover {
  background: #94e2d5;
}

.project-path-current {
  color: #6c7086;
  font-size: 10px;
  padding: 4px 0;
  word-break: break-all;
  overflow: hidden;
  text-overflow: ellipsis;
  white-space: nowrap;
}
")