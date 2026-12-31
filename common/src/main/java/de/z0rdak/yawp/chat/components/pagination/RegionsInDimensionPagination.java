package de.z0rdak.yawp.chat.components.pagination;

import de.z0rdak.yawp.api.commands.Commands;
import de.z0rdak.yawp.chat.links.ChatLinkRenderer;
import de.z0rdak.yawp.chat.links.RegionChatLinks;
import de.z0rdak.yawp.core.region.IProtectedRegion;
import de.z0rdak.yawp.data.region.LevelData;
import de.z0rdak.yawp.chat.components.ChatLinkBuilder;
import de.z0rdak.yawp.chat.components.Components;
import net.minecraft.network.chat.Component;

import java.util.List;

import static de.z0rdak.yawp.chat.components.ChatComponentBuilder.buildHeader;
import static de.z0rdak.yawp.chat.components.ChatComponentBuilder.buildRemoveRegionEntries;

public class RegionsInDimensionPagination extends BasePaginationMessage<IProtectedRegion> {

    private final IProtectedRegion region;
    private final LevelData levelData;

    public RegionsInDimensionPagination(LevelData levelData, List<IProtectedRegion> entries, int pageNumber, int pageSize) throws InvalidPageNumberException {
        super(entries, Commands.buildListLocalRegionCommand(levelData.getId()), pageNumber, pageSize);
        this.region = levelData.getDim();
        this.levelData = levelData;
    }

    @Override
    public List<Component> buildEntries() {
        return buildRemoveRegionEntries(region, this.pageContent);
    }

    @Override
    public Component noContentMsg() {
        return Component.translatableWithFallback("cli.msg.dim.info.regions.empty", "No regions defined in %s", ChatLinkRenderer.render(RegionChatLinks.info(this.levelData.getDim())));
    }

    @Override
    public Component header() {
        return buildHeader(Component.translatableWithFallback("cli.msg.info.header.in", "== %s in %s ==", ChatLinkBuilder.buildDimRegionsLink(this.levelData), ChatLinkRenderer.render(RegionChatLinks.info(this.levelData.getDim()))));
    }

    @Override
    public Component emptyEntry() {
        return Components.substitutable(" - %s", ChatLinkBuilder.buildDimCreateRegionLink(this.levelData.getDim()));
    }
}
