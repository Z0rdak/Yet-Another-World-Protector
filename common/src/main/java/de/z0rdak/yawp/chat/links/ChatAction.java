package de.z0rdak.yawp.chat.links;

/**
 * Represents an action that can be performed when a chat link is clicked.
 *
 * <p>Depending on the action, clicking a link can execute a command, suggest a
 * command in the chat input, open a URL, or copy text to the clipboard.</p>
 */
public sealed interface ChatAction {

    record RunCommand(String command) implements ChatAction {}

    record SuggestCommand(String command) implements ChatAction {}

    record OpenUrl(String url) implements ChatAction {}

    record CopyToClipboard(String value) implements ChatAction {}
}