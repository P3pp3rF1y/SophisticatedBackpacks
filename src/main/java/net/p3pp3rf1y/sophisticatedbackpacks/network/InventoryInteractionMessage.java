package net.p3pp3rf1y.sophisticatedbackpacks.network;

import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.network.FriendlyByteBuf;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.InteractionHand;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.phys.BlockHitResult;
import net.minecraft.world.phys.HitResult;
import net.minecraftforge.network.NetworkEvent;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackPickupSlot;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackLinkedStorageResolver;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagService;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.util.InventoryInteractionHelper;
import net.p3pp3rf1y.sophisticatedbackpacks.util.PlayerInventoryProvider;

import javax.annotation.Nullable;

import java.util.function.Supplier;

public class InventoryInteractionMessage {
	private final BlockPos pos;
	private final Direction face;

	public InventoryInteractionMessage(BlockPos pos, Direction face) {
		this.pos = pos;
		this.face = face;
	}

	public static void encode(InventoryInteractionMessage msg, FriendlyByteBuf packetBuffer) {
		packetBuffer.writeLong(msg.pos.asLong());
		packetBuffer.writeEnum(msg.face);
	}

	public static InventoryInteractionMessage decode(FriendlyByteBuf packetBuffer) {
		return new InventoryInteractionMessage(BlockPos.of(packetBuffer.readLong()), packetBuffer.readEnum(Direction.class));
	}

	static void onMessage(InventoryInteractionMessage msg, Supplier<NetworkEvent.Context> contextSupplier) {
		NetworkEvent.Context context = contextSupplier.get();
		context.enqueueWork(() -> handleMessage(msg, context.getSender()));
		context.setPacketHandled(true);
	}

	private static void handleMessage(InventoryInteractionMessage msg, @Nullable ServerPlayer sender) {
		if (sender == null || !sender.level().hasChunkAt(msg.pos) || !sender.canReach(msg.pos, 0)) {
			return;
		}
		boolean foundCarriedBackpack = PlayerInventoryProvider.get().runUntilBackpackHandled(sender, (backpack, inventoryName, identifier, slot) -> {
			if (InventoryInteractionHelper.tryInventoryInteraction(msg.pos, sender.level(), backpack, msg.face, sender)
					|| msg.tryPlaceOrPackSleepingBag(sender, new BackpackPickupSlot(sender.getUUID(), inventoryName, identifier, slot))) {
				sender.swing(InteractionHand.MAIN_HAND, true);
			}
			return true;
		}, false);
		if (!foundCarriedBackpack && msg.tryPlaceOrPackSleepingBag(sender, null)) {
			sender.swing(InteractionHand.MAIN_HAND, true);
		}
	}

	private boolean tryPlaceOrPackSleepingBag(ServerPlayer player, @Nullable BackpackPickupSlot source) {
		HitResult target = player.pick(player.getBlockReach(), 1, false);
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
