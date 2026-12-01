package de.z0rdak.yawp.mixin.flag.player;

import de.z0rdak.yawp.api.FlagEvaluator;
import de.z0rdak.yawp.api.MessageSender;
import de.z0rdak.yawp.api.events.flag.FlagCheckRequest;
import de.z0rdak.yawp.core.flag.FlagState;
import de.z0rdak.yawp.platform.Services;
import net.minecraft.core.Holder;
import net.minecraft.core.component.BlockTransformer;
import net.minecraft.core.component.DataComponents;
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
public class BlockTransformerMixin {
    @Inject(method = "transformBlock(Lnet/minecraft/world/item/context/UseOnContext;)Lnet/minecraft/world/InteractionResult;", at = @At(value = "INVOKE", target = "Lnet/minecraft/world/item/context/UseOnContext;getClickedPos()Lnet/minecraft/core/BlockPos;"), cancellable = true, allow = 1)
    public void transformBlock(UseOnContext context, CallbackInfoReturnable<InteractionResult> cir) {
        if (isServerSide(context.getLevel())) {
            var level = context.getLevel();
            var transformer = (Holder)context.getItemInHand().get(DataComponents.BLOCK_TRANSFORMER);
            if (context.getPlayer() instanceof ServerPlayer player) {
                var clickedPos = context.getClickedPos();
                FlagCheckRequest checkEvent = new FlagCheckRequest(clickedPos, TOOL_SECONDARY_USE, getDimKey(level), player);
                if (Services.FLAG_EVENT_DISPATCHER.post(checkEvent)) {
                    return;
                }
                var res = FlagEvaluator.processCheck(checkEvent, MessageSender::sendFlagMsg);
                if (res == FlagState.DENIED) {
                    cir.setReturnValue(InteractionResult.FAIL);
                    return;
                }
                var transformerName = transformer.getRegisteredName();
                switch (transformerName) {
                    case "minecraft:shovel":
                        MessageSender.message(context.getPlayer(), "Shovel");
                        break;
                    case "minecraft:axe":
                        MessageSender.message(context.getPlayer(), "Axe");
                        break;
                    case "minecraft:hoe":
                        MessageSender.message(context.getPlayer(), "Hoe");
                        break;
                }
            }

        }

    }
}
