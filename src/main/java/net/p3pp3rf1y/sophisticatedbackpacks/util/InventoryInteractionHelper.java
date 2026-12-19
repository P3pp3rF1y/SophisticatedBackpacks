package net.p3pp3rf1y.sophisticatedbackpacks.util;

import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.InteractionHand;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.context.UseOnContext;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.block.entity.BaseContainerBlockEntity;
import net.minecraftforge.common.capabilities.ForgeCapabilities;
import net.minecraftforge.common.util.FakePlayer;
import net.minecraftforge.items.IItemHandler;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.api.CapabilityBackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.api.IItemHandlerInteractionUpgrade;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.util.WorldHelper;

import java.util.List;

public class InventoryInteractionHelper {
	private InventoryInteractionHelper() {
	}

	public static boolean tryInventoryInteraction(UseOnContext context) {
		Player player = context.getPlayer();
		if (player == null) {
			return false;
		}
		return tryInventoryInteraction(context.getClickedPos(), context.getLevel(), context.getItemInHand(), context.getClickedFace(), player);
	}

	public static boolean tryInventoryInteraction(BlockPos pos, Level world, ItemStack backpack, Direction face, Player player) {
		if (!canInteract(pos, world, player)) {
			return false;
		}

		return WorldHelper
				.getLoadedBlockEntity(world, pos).map(
						te -> te.getCapability(ForgeCapabilities.ITEM_HANDLER, face)
								.map(itemHandler -> player.level().isClientSide || backpack.getCapability(CapabilityBackpackWrapper.getCapabilityInstance())
										.map(wrapper -> tryRunningInteractionWrappers(itemHandler, wrapper, player)).orElse(false))
								.orElse(false))
				.orElse(false);
	}

	/**
	 * Runs the held backpack's interaction upgrades against a player-specific inventory.
	 * Call during an allowed block use with the handler for this player and position.
	 * The caller must honor event cancellation and any opening rules beyond the container lock.
	 * Returns true if upgrades ran, even when no items moved.
	 */
	public static boolean tryHeldBackpackInteraction(ServerPlayer player, InteractionHand hand, BlockPos pos, IItemHandler handler) {
		if (player instanceof FakePlayer || player.isSpectator() || !player.isShiftKeyDown() || !canInteract(pos, player.level(), player)) {
			return false;
		}

		if (!(player.level().getBlockEntity(pos) instanceof BaseContainerBlockEntity container) || !container.canOpen(player)) {
			return false;
		}

		return player.getItemInHand(hand).getCapability(CapabilityBackpackWrapper.getCapabilityInstance())
				.map(wrapper -> tryRunningInteractionWrappers(handler, wrapper, player)).orElse(false);
	}

	private static boolean canInteract(BlockPos pos, Level world, Player player) {
		return world == player.level() && world.hasChunkAt(pos) && player.canReach(pos, 0) && WorldHelper.playerMayInteract(player, pos)
				&& !Config.SERVER.noInteractionBlocks.isBlockInteractionDisallowed(world.getBlockState(pos).getBlock());
	}

	private static boolean tryRunningInteractionWrappers(IItemHandler itemHandler, IStorageWrapper wrapper, Player player) {
		List<IItemHandlerInteractionUpgrade> wrappers = wrapper.getUpgradeHandler().getWrappersThatImplement(IItemHandlerInteractionUpgrade.class);
		if (wrappers.isEmpty()) {
			return false;
		}
		wrappers.forEach(upgrade -> upgrade.onHandlerInteract(itemHandler, player));
		return true;
	}
}
