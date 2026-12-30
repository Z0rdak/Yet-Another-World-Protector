package de.z0rdak.yawp.chat.commands.suggestions.level;


import com.mojang.brigadier.context.CommandContext;
import com.mojang.brigadier.suggestion.SuggestionProvider;
import com.mojang.brigadier.suggestion.Suggestions;
import com.mojang.brigadier.suggestion.SuggestionsBuilder;
import de.z0rdak.yawp.api.core.RegionManager;
import de.z0rdak.yawp.core.region.IMarkableRegion;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.server.level.ServerLevel;

import java.util.concurrent.CompletableFuture;

public class CurrentLevelRegionSuggestionProvider implements SuggestionProvider<CommandSourceStack> {

    @Override
    public CompletableFuture<Suggestions> getSuggestions(CommandContext<CommandSourceStack> ctx, SuggestionsBuilder builder) {
        ServerLevel level = ctx.getSource().getLevel();

        var levelData = RegionManager.get()
                .getLevelRegionData(level.dimension());

        if (levelData.isEmpty()) {
            return Suggestions.empty();
        }

        levelData.get().getLocalList().stream()
                .map(IMarkableRegion::getName)
                .forEach(builder::suggest);

        return builder.buildFuture();
    }

    public static CompletableFuture<Suggestions> suggest(CommandContext<CommandSourceStack> ctx, SuggestionsBuilder builder) {
        return new CurrentLevelRegionSuggestionProvider().getSuggestions(ctx, builder);
    }
}