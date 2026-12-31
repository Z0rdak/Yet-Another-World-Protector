package de.z0rdak.yawp.chat.links;

import net.minecraft.network.chat.*;

import java.net.URI;

/**
 * Renders {@link ChatLink} instances as Minecraft chat components.
 *
 * <p>The renderer applies the link's display properties, hover text, and click
 * action to create an interactive chat component.</p>
 *
 * <p>It is responsible for presentation and interaction handling, while the
 * construction of commands and other action data belongs to the respective
 * command or link-building classes.</p>
 */
public final class ChatLinkRenderer {

    private ChatLinkRenderer() {}

    /**
     * Converts a {@link ChatLink} into an interactive Minecraft chat component.
     *
     * <p>Applies the link's text and color, and optionally adds hover text and a
     * click event based on the associated {@link ChatAction}.</p>
     *
     * @param link the chat link to render
     * @return the resulting styled chat component
     */
    public static Component render(ChatLink link) {
        MutableComponent component = Component.empty().append(link.text());
        Style style = Style.EMPTY.withColor(link.color().formatting());
        if (link.hoverText() != null) {
            style = style.withHoverEvent(new HoverEvent.ShowText(link.hoverText()));
        }
        if (link.action() != null) {
            style = style.withClickEvent(toClickEvent(link.action()));
        }
        return component.withStyle(style);
    }

    /**
     * Converts a {@link ChatAction} into the corresponding Minecraft click event.
     *
     * <p>Supports command execution, command suggestions, opening URLs, and
     * copying text to the clipboard.</p>
     *
     * @param action the action to convert
     * @return the corresponding Minecraft click event
     */
    private static ClickEvent toClickEvent(ChatAction action) {
        return switch (action) {
            case ChatAction.RunCommand run -> new ClickEvent.RunCommand(run.command());
            case ChatAction.SuggestCommand suggest -> new ClickEvent.SuggestCommand(suggest.command());
            case ChatAction.OpenUrl open -> new ClickEvent.OpenUrl(URI.create(open.url()));
            case ChatAction.CopyToClipboard copy -> new ClickEvent.CopyToClipboard(copy.value());
        };
    }
}