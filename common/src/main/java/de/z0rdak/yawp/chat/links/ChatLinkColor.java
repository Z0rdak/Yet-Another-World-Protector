package de.z0rdak.yawp.chat.links;

import net.minecraft.ChatFormatting;

public enum ChatLinkColor {

    CREATE(ChatFormatting.GREEN),
    DELETE(ChatFormatting.RED),
    MODIFY(ChatFormatting.GOLD),

    ACTION(ChatFormatting.AQUA),
    SUGGEST(ChatFormatting.YELLOW),

    EXTERNAL(ChatFormatting.BLUE),
    COPY_TO_CLIPBOARD(ChatFormatting.DARK_GREEN);

    private final ChatFormatting formatting;

    ChatLinkColor(ChatFormatting formatting) {
        this.formatting = formatting;
    }

    public ChatFormatting formatting() {
        return formatting;
    }
}