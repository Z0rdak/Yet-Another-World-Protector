package de.z0rdak.yawp.chat.components.multiline;

import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.mojang.serialization.DataResult;
import com.mojang.serialization.JsonOps;
import de.z0rdak.yawp.chat.links.ChatLinkRenderer;
import de.z0rdak.yawp.chat.links.RegionChatLinks;
import de.z0rdak.yawp.core.region.*;
import de.z0rdak.yawp.data.region.LevelData;
import de.z0rdak.yawp.data.region.RegionDataManager;
import de.z0rdak.yawp.chat.components.Components;
import net.minecraft.network.chat.ClickEvent;
import net.minecraft.network.chat.Component;
import net.minecraft.network.chat.MutableComponent;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

import static de.z0rdak.yawp.chat.components.ChatComponentBuilder.*;
import static de.z0rdak.yawp.chat.components.ChatLinkBuilder.*;

import static de.z0rdak.yawp.chat.components.multiline.RegionStateMessage.buildRegionStateLink;
import static de.z0rdak.yawp.chat.components.pagination.TeleportAnchorPagination.buildRegionTeleportAnchorListLink;
import static net.minecraft.ChatFormatting.GOLD;

public class RegionInfoMessage implements MultiLineMessage<IProtectedRegion> {

    private final IProtectedRegion region;
    private final List<Component> regionInfoLines;

    public RegionInfoMessage(IProtectedRegion region) {
        this.region = region;
        this.regionInfoLines = new ArrayList<>();
    }

    // approximation to the real maximum value
    private final static int MAX_ENCODER_LIMIT = 30000;

    private static Optional<JsonObject> regionJson(IProtectedRegion region) {
        switch (region.getRegionType()) {
            case GLOBAL -> {
                GlobalRegion global = (GlobalRegion) region;
                var json = new JsonObject();
                DataResult<JsonElement> jsonResult = GlobalRegion.CODEC.encode(global, JsonOps.INSTANCE, json);
                if (jsonResult.isSuccess()) {
                    JsonElement orThrow = jsonResult.getOrThrow();
                    return Optional.ofNullable(orThrow.getAsJsonObject());
                }
                return Optional.of(json);
            }
            case DIMENSION -> {
                DimensionalRegion dim = (DimensionalRegion) region;
                var json = new JsonObject();
                DataResult<JsonElement> jsonResult = DimensionalRegion.CODEC.encode(dim, JsonOps.INSTANCE, json);
                if (jsonResult.isSuccess()) {
                    JsonElement orThrow = jsonResult.getOrThrow();
                    return Optional.ofNullable(orThrow.getAsJsonObject());
                }
                return Optional.of(json);
            }
            case LOCAL -> {
                MarkedRegion local = (MarkedRegion) region;
                var json = new JsonObject();
                DataResult<JsonElement> jsonResult = MarkedRegion.CODEC.encode(local, JsonOps.INSTANCE, json);
                if (jsonResult.isSuccess()) {
                    JsonElement orThrow = jsonResult.getOrThrow();
                    return Optional.ofNullable(orThrow.getAsJsonObject());
                }
                return Optional.of(json);
            }
        }
        return Optional.empty();
    }

    public static MutableComponent buildRegionOverviewHeader(IProtectedRegion region) {
        Optional<JsonObject> jsonObject = regionJson(region);
        String clipBoardText = "";
        if (jsonObject.isPresent()) {
            JsonObject regionJson = jsonObject.get();
            var jsonStr = regionJson.toString();
            clipBoardText = jsonStr.getBytes(StandardCharsets.UTF_8).length > MAX_ENCODER_LIMIT
                    ? "Region data to big to send to client, sorry"
                    : regionJson.toString();
        }
        switch (region.getRegionType()) {
            case GLOBAL: {
                GlobalRegion global = (GlobalRegion) region;
                var json = new JsonObject();
                DataResult<JsonElement> jsonResult = GlobalRegion.CODEC.encode(global, JsonOps.INSTANCE, json);
                if (jsonResult.isSuccess()) {
                    JsonElement orThrow = jsonResult.getOrThrow();
                    int length = orThrow.toString().getBytes(StandardCharsets.UTF_8).length;
                    MutableComponent dumpLinkText = Component.translatableWithFallback("cli.msg.global.overview.header.dump.link.text", "Global overview");
                    MutableComponent dumpLinkHover = Component.translatableWithFallback("cli.msg.global.overview.header.dump.link.hover", "Copy Global Region NBT to clipboard");
                    MutableComponent clipBoardDumpLink = buildExecuteCmdComponent(dumpLinkText, dumpLinkHover, clipBoardText, ClickEvent.Action.COPY_TO_CLIPBOARD, GOLD);
                    return buildHeader(Component.translatableWithFallback("cli.msg.info.header.for", "== %s for %s ==", clipBoardDumpLink, ChatLinkRenderer.render(RegionChatLinks.info(region))));
                }
            }
            case DIMENSION: {
                MutableComponent dumpLinkText = Component.translatableWithFallback("cli.msg.dim.overview.header.dump.link.text", "Dimension overview");
                MutableComponent dumpLinkHover = Component.translatableWithFallback("cli.msg.dim.overview.header.dump.link.hover", "Copy Dimensional Region NBT to clipboard");
                MutableComponent clipBoardDumpLink = buildExecuteCmdComponent(dumpLinkText, dumpLinkHover,  clipBoardText, ClickEvent.Action.COPY_TO_CLIPBOARD, GOLD);
                return buildHeader(Component.translatableWithFallback("cli.msg.info.header.for", "== %s for %s ==", clipBoardDumpLink, ChatLinkRenderer.render(RegionChatLinks.info(region))));
            }
            case LOCAL: {
                MutableComponent dumpLinkText = Component.translatableWithFallback("cli.msg.local.overview.header.dump.link.text", "Region overview");
                MutableComponent dumpLinkHover = Component.translatableWithFallback("cli.msg.local.overview.header.dump.link.hover", "Copy Local Region NBT to clipboard");
                MutableComponent clipBoardDumpLink = buildExecuteCmdComponent(dumpLinkText, dumpLinkHover, clipBoardText, ClickEvent.Action.COPY_TO_CLIPBOARD, GOLD);
                return buildHeader(Component.translatableWithFallback("cli.msg.info.header.for", "== %s for %s ==", clipBoardDumpLink, ChatLinkRenderer.render(RegionChatLinks.info(region))));
            }
            default:
                throw new IllegalStateException("Unexpected value: " + region.getRegionType());
        }
    }

    public static MutableComponent buildFlagsListLink(IProtectedRegion region) {
        if (region.getRegionType() == RegionType.GLOBAL) {
            return buildRegionFlagListLink(region);
        }
        return Components.substitutable("%s | %s", buildResponsibleFlagListLink(region), buildRegionFlagListLink(region));
    }

    public static MutableComponent buildGroupLinks(IProtectedRegion region) {
        return getGroupsForRegion(region).stream()
                .map(group -> buildGroupLink(region, group, getGroupSize(region, group)))
                .reduce(Component.literal(""), (link1, link2) -> link1.append(" ").append(link2));
    }

    private static MutableComponent buildRegionHierarchyComponent(IProtectedRegion region) {
        MutableComponent listChildrenLink = buildRegionListChildrenLink(region);
        switch (region.getRegionType()) {
            case GLOBAL: {
                // Dimensions: [n dimensions(s)]
                return buildInfoComponent("cli.msg.info.dimensions", "Dimensions", listChildrenLink);
            }
            case DIMENSION: {
                // Parent: [global], [n children], [n regions] [+]
                Component globalRegionLink = ChatLinkRenderer.render(RegionChatLinks.info(region.getParent(), Component.translatableWithFallback("cli.msg.info.region.global.link.hover", "Show global region info")));
                // Note: optional.get is fine here since we already got a valid region
                LevelData levelData = RegionDataManager.getLevelRegionData(region.getDim()).get();
                MutableComponent hierarchyLinks = Components.substitutable("%s, %s, %s", globalRegionLink, buildDimRegionsLink(levelData), listChildrenLink);
                return buildInfoComponent("cli.msg.info.region.hierarchy", "Hierarchy", hierarchyLinks);
            }
            case LOCAL: {
                // Parent: [parent] [x], [n children] [+]
                MutableComponent parentRemoveThisChildLink = buildRegionRemoveChildLink(region.getParent(), region);
                MutableComponent hierarchyLinks = Component.literal("");
                if (region.getParent().getRegionType() == RegionType.DIMENSION) {
                    // don't show removal link, since it's not possible to remove the parent
                    hierarchyLinks = Components.substitutable("%s, %s", ChatLinkRenderer.render(RegionChatLinks.info(region.getParent())), listChildrenLink);
                }
                if (region.getParent().getRegionType() == RegionType.LOCAL) {
                    hierarchyLinks = Components.substitutable("%s %s, %s", ChatLinkRenderer.render(RegionChatLinks.info(region.getParent())), parentRemoveThisChildLink, listChildrenLink);
                }
                return buildInfoComponent("cli.msg.info.region.parent", "Parent", hierarchyLinks);
            }
            default:
                throw new IllegalStateException("Unexpected value: " + region.getRegionType());
        }
    }

    @Override
    public IProtectedRegion getContent() {
        return this.region;
    }

    @Override
    public List<Component> getLines() {
        // == Region [<name>] overview ==
        MutableComponent header = buildRegionOverviewHeader(region);
        regionInfoLines.add(header);

        // Flags: [n] responsible flag(s) | [m] flag(s)] [+]
        MutableComponent flagsText = buildInfoComponent("cli.msg.info.region.flag", "Flags", buildFlagsListLink(region));
        regionInfoLines.add(flagsText);

        if (region.getRegionType() == RegionType.LOCAL) {
            var local = (IMarkableRegion) region;
            // Area: [Area]
            MutableComponent areaText = buildInfoComponent("cli.msg.info.region.area", "Area", buildRegionAreaLink(local));
            regionInfoLines.add(areaText);

            // Visualization: [Visualization] | [Settings]
            var subject = Component.translatableWithFallback("cli.msg.info.region.visualization", "Visualization");
            var actions = Components.substitutable("%s | %s", buildRegionVisualizationLink(local), buildDisplaySettingsLink(local));
            var visualization = buildInfoComponent(subject, actions);
            regionInfoLines.add(visualization);

            // Teleport Anchors: [m] teleport anchor(s) [+]
            var tpAnchorSubject = Component.translatableWithFallback("cli.msg.info.region.tp-anchor", "Teleport Anchors");
            var tpAnchor = buildInfoComponent(tpAnchorSubject, buildRegionTeleportAnchorListLink(local));
            regionInfoLines.add(tpAnchor);
        }

        // Groups: [owners], [members], [<listGroups>]
        MutableComponent groupsText = buildInfoComponent("cli.msg.info.region.group", "Groups", buildGroupLinks(region));
        regionInfoLines.add(groupsText);

        // Regions: [global], [n children], [n regions][+],
        // Dimensions: [n dimensions(s)]
        // Parent: [parent][x], [n children][+]
        MutableComponent hierarchy = buildRegionHierarchyComponent(region);
        regionInfoLines.add(hierarchy);

        // State: [State]
        MutableComponent state = buildInfoComponent("cli.msg.info.region.state", "State", buildRegionStateLink(region));
        regionInfoLines.add(state);

        return regionInfoLines;
    }
}
