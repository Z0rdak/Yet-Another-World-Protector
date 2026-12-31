package de.z0rdak.yawp.chat.components.pagination;

import de.z0rdak.yawp.chat.links.ChatLinkRenderer;
import de.z0rdak.yawp.chat.links.RegionChatLinks;
import de.z0rdak.yawp.core.region.IProtectedRegion;
import de.z0rdak.yawp.chat.components.ChatLinkBuilder;
import net.minecraft.network.chat.Component;

import java.util.List;

import static de.z0rdak.yawp.api.commands.Commands.buildListChildRegionCommand;
import static de.z0rdak.yawp.chat.components.ChatComponentBuilder.buildHeader;
import static de.z0rdak.yawp.chat.components.ChatComponentBuilder.buildRemoveRegionEntries;


public class ChildRegionPagination extends BasePaginationMessage<IProtectedRegion> {

    private final IProtectedRegion region;

    public ChildRegionPagination(IProtectedRegion region, List<IProtectedRegion> entries, int pageNumber, int pageSize) throws InvalidPageNumberException {
        super(entries, buildListChildRegionCommand(region), pageNumber, pageSize);
        this.region = region;
    }

    @Override
    public List<Component> buildEntries() {
        return buildRemoveRegionEntries(region, this.pageContent);
    }

    @Override
    public Component noContentMsg() {
        return Component.translatableWithFallback("cli.msg.info.region.children.empty", "No children defined in region %s", ChatLinkRenderer.render(RegionChatLinks.info(region)));
    }

    @Override
    public Component header() {
        return buildHeader(Component.translatableWithFallback("cli.msg.info.header.in", "== %s in %s ==", ChatLinkBuilder.buildRegionListChildrenLink(region), ChatLinkRenderer.render(RegionChatLinks.info(region))));
    }

    @Override
    public Component emptyEntry() {
        return Component.translatable(" - %s", ChatLinkBuilder.buildRegionAddChildrenLink(region));
    }
}
