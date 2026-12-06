package net.p3pp3rf1y.sophisticatedbackpacks.network;

import io.netty.buffer.ByteBuf;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.network.codec.StreamCodec;
import net.minecraft.network.protocol.common.custom.CustomPacketPayload;
import net.minecraft.world.InteractionHand;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.component.SwingAnimation;
import net.minecraft.world.phys.BlockHitResult;
import net.minecraft.world.phys.HitResult;
import net.neoforged.neoforge.network.handling.IPayloadContext;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackPickupSlot;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackLinkedStorageResolver;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagService;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.util.InventoryInteractionHelper;
import net.p3pp3rf1y.sophisticatedbackpacks.util.PlayerInventoryProvider;
import org.jspecify.annotations.Nullable;

public record InventoryInteractionPayload(BlockPos pos, Direction face) implements CustomPacketPayload {
	public static final Type<InventoryInteractionPayload> TYPE = new Type<>(SophisticatedBackpacks.getIdentifier("inventory_interaction"));
	public static final StreamCodec<ByteBuf, InventoryInteractionPayload> STREAM_CODEC = StreamCodec.composite(BlockPos.STREAM_CODEC,
			InventoryInteractionPayload::pos, Direction.STREAM_CODEC, InventoryInteractionPayload::face, InventoryInteractionPayload::new);

	@Override
	public Type<? extends CustomPacketPayload> type() {
		return TYPE;
	}

	public static void handlePayload(InventoryInteractionPayload payload, IPayloadContext context) {
		Player player = context.player();
		if (!player.level().hasChunkAt(payload.pos) || !player.isWithinBlockInteractionRange(payload.pos, 0)) {
			return;
		}
		boolean foundCarriedBackpack = PlayerInventoryProvider.get().runOnBackpacks(player, (backpack, inventoryName, identifier, slot) -> {
			if (InventoryInteractionHelper.tryInventoryInteraction(payload.pos, player.level(), backpack, payload.face, player)
					|| payload.tryPlaceOrPackSleepingBag(player, new BackpackPickupSlot(player.getUUID(), inventoryName, identifier, slot))) {
				player.swing(InteractionHand.MAIN_HAND, SwingAnimation.DEFAULT, true);
			}
			return true;
		});
		if (!foundCarriedBackpack && payload.tryPlaceOrPackSleepingBag(player, null)) {
			player.swing(InteractionHand.MAIN_HAND, SwingAnimation.DEFAULT, true);
		}
	}

	private boolean tryPlaceOrPackSleepingBag(Player player, @Nullable BackpackPickupSlot source) {
		HitResult target = player.pick(player.blockInteractionRange(), 1, false);
		if (!(target instanceof BlockHitResult hit) || target.getType() != HitResult.Type.BLOCK || !hit.getBlockPos().equals(pos)
				|| hit.getDirection() != face) {
			return false;
		}
		if (SleepingBagService.tryPackDeploymentAt(player, pos)) {
			return true;
		}
		if (source == null || !SleepingBagService.isSimpleTerrain(player.level(), pos)) {
			return false;
		}
		ItemStack backpack = source.getStack(player);
		return !backpack.isEmpty() && SleepingBagService.getUpgrade(BackpackLinkedStorageResolver.resolveForGlobalUpgradeProcessing(player.level(), backpack))
				.filter(SleepingUpgradeWrapper::isKeyInteractionEnabled).isPresent() && SleepingBagService.deployCarried(player, source, hit);
	}
}
