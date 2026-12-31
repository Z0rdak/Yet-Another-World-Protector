package de.z0rdak.yawp.chat.links;

import net.minecraft.network.chat.Component;

/**
 * Represents a clickable chat component with its display text, optional hover
 * text, and associated action.
 *
 * <p>A chat link separates the information needed to display a link from the
 * action performed when the link is clicked. This allows links to be created
 * independently of how they are rendered.</p>
 */
public record ChatLink(Component text, Component hoverText, ChatAction action, ChatLinkColor color) {

    public static ChatLink create(Component text, Component hover, ChatAction.RunCommand action) {
        return new ChatLink(text, hover, action, ChatLinkColor.CREATE);
    }

    public static ChatLink delete(Component text, Component hover, ChatAction.RunCommand action) {
        return new ChatLink(text, hover, action, ChatLinkColor.DELETE);
    }

    public static ChatLink deleteSuggestion(Component text, Component hover, ChatAction.SuggestCommand action) {
        return new ChatLink(text, hover, action, ChatLinkColor.DELETE);
    }

    public static ChatLink modify(Component text, Component hover, ChatAction.RunCommand action) {
        return new ChatLink(text, hover, action, ChatLinkColor.MODIFY);
    }

    public static ChatLink simple(Component text, Component hover, ChatAction.RunCommand action) {
        return new ChatLink(text, hover, action, ChatLinkColor.ACTION);
    }

    public static ChatLink url(Component text, Component hover, ChatAction.OpenUrl action) {
        return new ChatLink(text, hover, action, ChatLinkColor.EXTERNAL);
    }

    public static ChatLink suggest(Component text, Component hover, ChatAction.SuggestCommand action) {
        return new ChatLink(text, hover, action, ChatLinkColor.SUGGEST);
    }

    public static ChatLink copy(Component text, Component hover, ChatAction.SuggestCommand action) {
        return new ChatLink(text, hover, action, ChatLinkColor.COPY_TO_CLIPBOARD);
    }


}

