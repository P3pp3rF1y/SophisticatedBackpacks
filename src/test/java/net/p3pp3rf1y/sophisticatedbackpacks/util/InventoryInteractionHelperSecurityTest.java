package net.p3pp3rf1y.sophisticatedbackpacks.util;

import com.electronwill.nightconfig.core.CommentedConfig;
import net.minecraft.SharedConstants;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.server.Bootstrap;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.InteractionHand;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.block.Blocks;
import net.minecraft.world.level.block.entity.BaseContainerBlockEntity;
import net.minecraft.world.phys.Vec3;
import net.minecraftforge.items.IItemHandler;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.mockito.Mockito.*;

class InventoryInteractionHelperSecurityTest {
	@BeforeAll
	static void bootstrap() {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
	}

	@Test
	void heldInteractionRejectsSpectatorsBeforeReadingInventory() {
		ServerPlayer player = mock(ServerPlayer.class);
		when(player.isSpectator()).thenReturn(true);
		when(player.isShiftKeyDown()).thenReturn(true);
		IItemHandler handler = mock(IItemHandler.class);

		assertFalse(InventoryInteractionHelper.tryHeldBackpackInteraction(player, InteractionHand.MAIN_HAND, BlockPos.ZERO, handler));

		verify(player, never()).getItemInHand(any());
		verifyNoInteractions(handler);
	}

	@Test
	void heldInteractionRejectsUnloadedTargetsBeforeReadingInventory() {
		ServerPlayer player = mock(ServerPlayer.class);
		Level level = mock(Level.class);
		when(player.level()).thenReturn(level);
		when(player.isShiftKeyDown()).thenReturn(true);
		IItemHandler handler = mock(IItemHandler.class);

		assertFalse(InventoryInteractionHelper.tryHeldBackpackInteraction(player, InteractionHand.OFF_HAND, BlockPos.ZERO, handler));

		verify(level).hasChunkAt(BlockPos.ZERO);
		verify(level, never()).getBlockState(any());
		verify(player, never()).getItemInHand(any());
		verifyNoInteractions(handler);
	}

	@Test
	void heldInteractionHonorsContainerLockBeforeRunningUpgrades() {
		if (!Config.SERVER_SPEC.isLoaded()) {
			CommentedConfig config = CommentedConfig.inMemory();
			Config.SERVER_SPEC.correct(config);
			Config.SERVER_SPEC.acceptConfig(config);
		}
		ServerPlayer player = mock(ServerPlayer.class);
		Level level = mock(Level.class);
		BlockPos pos = BlockPos.ZERO;
		BaseContainerBlockEntity chest = mock(BaseContainerBlockEntity.class);
		IItemHandler handler = mock(IItemHandler.class);
		when(player.level()).thenReturn(level);
		when(player.isShiftKeyDown()).thenReturn(true);
		when(level.hasChunkAt(pos)).thenReturn(true);
		when(player.canReach(pos, 0)).thenReturn(true);
		when(player.mayInteract(level, pos)).thenReturn(true);
		when(level.getBlockState(pos)).thenReturn(Blocks.CHEST.defaultBlockState());
		when(level.getBlockEntity(pos)).thenReturn(chest);
		when(chest.canOpen(player)).thenReturn(false);

		assertFalse(InventoryInteractionHelper.tryHeldBackpackInteraction(player, InteractionHand.MAIN_HAND, pos, handler));

		verify(chest).canOpen(player);
		verify(player, never()).getItemInHand(any());
		verifyNoInteractions(handler);
	}

	@Test
	void tryInventoryInteractionRejectsUnloadedTargetBeforeReadingBlock() {
		Level level = mock(Level.class);
		Player player = mock(Player.class);
		BlockPos pos = new BlockPos(1, 64, 1);
		when(player.level()).thenReturn(level);

		boolean interacted = InventoryInteractionHelper.tryInventoryInteraction(pos, level, ItemStack.EMPTY, Direction.UP, player);

		assertFalse(interacted);
		verify(level, never()).getBlockState(any());
		verify(player, never()).canReach(any(BlockPos.class), anyDouble());
	}

	@Test
	void tryInventoryInteractionRejectsDistantTargetBeforeReadingBlock() {
		Level level = mock(Level.class);
		Player player = mock(Player.class);
		BlockPos pos = new BlockPos(1, 64, 1);
		when(player.level()).thenReturn(level);
		when(level.hasChunkAt(pos)).thenReturn(true);
		when(player.canReach(pos, 0)).thenReturn(false);

		boolean interacted = InventoryInteractionHelper.tryInventoryInteraction(pos, level, ItemStack.EMPTY, Direction.UP, player);

		assertFalse(interacted);
		verify(level, never()).getBlockState(any());
		verify(player, never()).mayInteract(any(), any());
	}

	@Test
	void tryInventoryInteractionChecksPermissionsForTargetWithinExtendedReach() {
		Level level = mock(Level.class);
		Player player = mock(Player.class);
		BlockPos pos = new BlockPos(8, 64, 1);
		when(player.level()).thenReturn(level);
		when(level.hasChunkAt(pos)).thenReturn(true);
		when(player.canReach(pos, 0)).thenReturn(true);
		when(player.distanceToSqr(Vec3.atCenterOf(pos))).thenReturn(100D);

		boolean interacted = InventoryInteractionHelper.tryInventoryInteraction(pos, level, ItemStack.EMPTY, Direction.UP, player);

		assertFalse(interacted);
		verify(player).mayInteract(level, pos);
		verify(level, never()).getBlockState(any());
	}
}
