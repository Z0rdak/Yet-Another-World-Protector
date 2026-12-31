package de.z0rdak.yawp.chat.components.multiline;

import de.z0rdak.yawp.chat.links.ChatLinkRenderer;
import de.z0rdak.yawp.chat.links.RegionChatLinks;
import de.z0rdak.yawp.core.area.IMarkableArea;
import de.z0rdak.yawp.core.region.IMarkableRegion;
import net.minecraft.network.chat.Component;
import net.minecraft.network.chat.MutableComponent;

import java.util.ArrayList;
import java.util.List;

import static de.z0rdak.yawp.chat.components.ChatComponentBuilder.*;
import static de.z0rdak.yawp.chat.components.ChatLinkBuilder.*;

public class AreaInfoMessage implements MultiLineMessage<IMarkableArea> {

    private final IMarkableRegion region;
    private final IMarkableArea area;
    private final List<Component> regionInfoLines;

    public AreaInfoMessage(IMarkableRegion region) {
        this.region = region;
        this.area = region.getArea();
        this.regionInfoLines = new ArrayList<>();
    }

    @Override
    public IMarkableArea getContent() {
        return this.area;
    }

    /**
     * Prompt region area properties like teleport location and area.
     */
    @Override
    public List<Component> getLines() {
        // == Area for [<region>]  ==
        // AreaType: Cuboid, Size: X=69, Y=10, Z=42
        // Marked Blocks: [X,Y,Z], ..., [X,Y,Z]
        // Display: [Settings]
        // Actions: [set area] [show area] [<=expand=>] [<=max=>]
        regionInfoLines.clear();
        MutableComponent header = buildHeader(Component.translatableWithFallback("cli.msg.info.header.of", "== %s of %s ==", buildRegionAreaLink(region), ChatLinkRenderer.render(RegionChatLinks.info(region))));
        MutableComponent area = buildInfoComponent("cli.msg.info.region.area.area", "Area", buildRegionAreaDetailComponent(region));
        MutableComponent blocks = buildInfoComponent("cli.msg.info.region.area.marked", "Marked Blocks", buildAreaMarkedBlocksTpLinks(region));
        MutableComponent display = buildInfoComponent("cli.msg.info.region.display", "Display", buildDisplaySettingsLink(region));
        MutableComponent actions = buildInfoComponent("cli.msg.info.region.area.actions", "Actions", buildRegionAreaActionLinks(region));
        regionInfoLines.add(header);
        regionInfoLines.add(area);
        regionInfoLines.add(blocks);
        regionInfoLines.add(display);
        regionInfoLines.add(actions);
        return regionInfoLines;
    }

}
