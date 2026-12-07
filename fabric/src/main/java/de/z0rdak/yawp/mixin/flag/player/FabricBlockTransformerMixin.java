package de.z0rdak.yawp.mixin.flag.player;

import de.z0rdak.yawp.api.FlagEvaluator;
import de.z0rdak.yawp.api.MessageSender;
import de.z0rdak.yawp.api.events.flag.FlagCheckRequest;
import de.z0rdak.yawp.core.flag.FlagState;
import de.z0rdak.yawp.core.flag.RegionFlag;
import de.z0rdak.yawp.platform.Services;
import net.fabricmc.fabric.api.client.networking.v1.ServerboundPlayChannelEvents;
import net.minecraft.core.Holder;
import net.minecraft.core.component.BlockTransformer;
import net.minecraft.core.component.DataComponents;
import net.minecraft.resources.ResourceKey;
import net.minecraft.server.ReloadableServerRegistries;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.InteractionResult;
import net.minecraft.world.item.context.UseOnContext;
import org.spongepowered.asm.mixin.Mixin;
import org.spongepowered.asm.mixin.injection.At;
import org.spongepowered.asm.mixin.injection.Inject;
import org.spongepowered.asm.mixin.injection.callback.CallbackInfoReturnable;

import static de.z0rdak.yawp.core.flag.RegionFlag.TOOL_SECONDARY_USE;
import static de.z0rdak.yawp.handler.HandlerUtil.getDimKey;
import static de.z0rdak.yawp.handler.HandlerUtil.isServerSide;

@Mixin(BlockTransformer.class)
public class FabricBlockTransformerMixin {
    @Inject(method = "transformBlock", at = @At(value = "INVOKE", target = "Lnet/minecraft/world/item/context/UseOnContext;getClickedPos()Lnet/minecraft/core/BlockPos;"), cancellable = true, allow = 1)
    public void transformBlock(UseOnContext context, CallbackInfoReturnable<InteractionResult> cir) {
        if (!isServerSide(context.getLevel())) {
            return;
        }
        if (!(context.getPlayer() instanceof ServerPlayer player)) {
            return;
        }
        Holder<BlockTransformer> transformer = context.getItemInHand().get(DataComponents.BLOCK_TRANSFORMER);
        if (transformer == null) {
            return;
        }
        var transformerName = transformer.getRegisteredName();
        var flag = switch (transformerName) {
            case "minecraft:shovel" -> RegionFlag.SHOVEL_PATH;
            case "minecraft:axe" -> RegionFlag.AXE_STRIP;
            case "minecraft:hoe" -> RegionFlag.HOE_TILL;
            default -> RegionFlag.TOOL_SECONDARY_USE;
        };
        FlagCheckRequest checkEvent = new FlagCheckRequest(
                context.getClickedPos(),
                flag,
                getDimKey(context.getLevel()),
                player
        );
        if (Services.FLAG_EVENT_DISPATCHER.post(checkEvent)) {
            return;
        }
        FlagEvaluator.process(checkEvent)
                .onDenyWithMsg(result -> cir.setReturnValue(InteractionResult.FAIL));
    }

}
