package de.z0rdak.yawp.chat.links;

import de.z0rdak.yawp.chat.commands.builder.RegionCommands;
import de.z0rdak.yawp.core.region.IProtectedRegion;
import net.minecraft.network.chat.Component;
import net.minecraft.network.chat.ComponentUtils;

public final class RegionChatLinks {

    private RegionChatLinks() {}

    public static ChatLink info(IProtectedRegion region) {
        return info(region,
                Component.literal(region.getName()),
                Component.translatableWithFallback(
                        "cli.msg.info.region.link.hover",
                        "Show region info for %s",
                        region.getName())
        );
    }

    public static ChatLink info(IProtectedRegion region, Component linkText, Component hoverText) {
        return ChatLink.simple(
                ComponentUtils.wrapInSquareBrackets(linkText),
                hoverText,
                new ChatAction.RunCommand(RegionCommands.info(region))
        );
    }

    public static ChatLink info(IProtectedRegion region, Component hoverText) {
        return info(region, Component.literal(region.getName()), hoverText);
    }





}
