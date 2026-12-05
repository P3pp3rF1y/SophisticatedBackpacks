package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import io.netty.buffer.ByteBuf;
import io.netty.buffer.Unpooled;
import io.netty.handler.codec.DecoderException;
import net.minecraft.SharedConstants;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.GlobalPos;
import net.minecraft.core.component.DataComponentMap;
import net.minecraft.core.component.DataComponents;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.NbtOps;
import net.minecraft.nbt.Tag;
import net.minecraft.server.Bootstrap;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.entity.EntityTypes;
import net.minecraft.world.entity.LivingEntity;
import net.minecraft.world.entity.Pose;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.level.ChunkPos;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.block.BedBlock;
import net.minecraft.world.level.block.Block;
import net.minecraft.world.level.block.Blocks;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.level.block.state.properties.BedPart;
import net.minecraft.world.level.border.WorldBorder;
import net.minecraft.world.level.levelgen.Heightmap;
import net.minecraft.world.phys.BlockHitResult;
import net.minecraft.world.phys.Vec3;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackPickupSlot;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagService.Layout;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointData;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageGroupManager;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageGroupsSavedData;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.DynamicTest;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.TestFactory;
import org.mockito.InOrder;
import org.mockito.MockedStatic;

import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.UUID;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.*;
import static org.junit.jupiter.api.DynamicTest.dynamicTest;
import static org.mockito.Mockito.*;

class SleepingBagServiceTest {
	@BeforeAll
	static void bootstrap() {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
		ModItems.BACKPACK.get().builtInRegistryHolder().bindComponents(DataComponentMap.builder().set(DataComponents.MAX_STACK_SIZE, 1).build());
	}

	@Test
	void layoutsOfferStraightAndTurnedFallbacksWithPillowNextToBackpack() {
		BlockPos backpack = new BlockPos(10, 64, 10);
		BlockPos northHead = backpack.north();
		BlockPos eastHead = backpack.east();

		List<Layout> layouts = SleepingBagService.layouts(backpack, Direction.NORTH);

		assertEquals(new Layout(northHead.north(), northHead, Direction.SOUTH), layouts.getFirst());
		assertTrue(layouts.contains(new Layout(northHead.west(), northHead, Direction.EAST)));
		assertTrue(layouts.contains(new Layout(eastHead.east(), eastHead, Direction.WEST)));
		assertEquals(12, layouts.stream().distinct().count());
		assertEquals(12, layouts.size());
		assertTrue(layouts.stream().allMatch(layout -> layout.head().equals(layout.foot().relative(layout.facing())) && layout.head().getY() == backpack.getY()
				&& layout.head().distManhattan(backpack) == 1 && layout.foot().distManhattan(backpack) == 2));
	}

	@Test
	void preferredPlacementDirectionUsesOppositeOfHorizontalClickRatherThanPlayerFacing() {
		Direction preferred = SleepingBagService.preferredPlacementDirection(Direction.EAST, Direction.SOUTH);

		assertEquals(Direction.WEST, preferred);
	}

	@Test
	void preferredPlacementDirectionKeepsFallbackForVerticalClicksAndGuiActions() {
		Direction up = SleepingBagService.preferredPlacementDirection(Direction.UP, Direction.WEST);
		Direction down = SleepingBagService.preferredPlacementDirection(Direction.DOWN, Direction.WEST);
		Direction gui = SleepingBagService.preferredPlacementDirection(null, Direction.WEST);

		assertEquals(Direction.WEST, up);
		assertEquals(Direction.WEST, down);
		assertEquals(Direction.WEST, gui);
	}

	@Test
	void parsePreservesDeploymentDimensionTokenAndBothHalves() {
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, new BlockPos(1, 64, 2)), new BlockPos(2, 64, 3),
				Direction.EAST, UUID.randomUUID());

		Tag encoded = SleepingBagDeployment.CODEC.encodeStart(NbtOps.INSTANCE, deployment).getOrThrow();
		SleepingBagDeployment decoded = SleepingBagDeployment.CODEC.parse(NbtOps.INSTANCE, encoded).getOrThrow();

		assertEquals(deployment, decoded);
		assertEquals(new BlockPos(1, 64, 3), decoded.foot());
	}

	@TestFactory
	Stream<DynamicTest> parseAndDecodeRejectInvalidDeployments() {
		BlockPos head = new BlockPos(10, 64, 10);
		SleepingBagDeployment valid = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, head.north(2)), head, Direction.SOUTH, UUID.randomUUID());
		Map<String, SleepingBagDeployment> invalidDeployments = Map.of("vertical facing",
				new SleepingBagDeployment(valid.backpack(), head, Direction.UP, valid.id()), "backpack at head", deploymentWithBackpackAt(valid, head),
				"backpack at foot", deploymentWithBackpackAt(valid, valid.foot()), "backpack too far away", deploymentWithBackpackAt(valid, head.north(3)),
				"backpack on another level", deploymentWithBackpackAt(valid, head.north().below()));

		return invalidDeployments.entrySet().stream().map(entry -> dynamicTest(entry.getKey(), () -> assertInvalidDeployment(valid, entry.getValue())));
	}

	private static SleepingBagDeployment deploymentWithBackpackAt(SleepingBagDeployment deployment, BlockPos backpack) {
		return new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, backpack), deployment.head(), deployment.facing(), deployment.id());
	}

	private static void assertInvalidDeployment(SleepingBagDeployment valid, SleepingBagDeployment invalid) {
		CompoundTag validTag = (CompoundTag) SleepingBagDeployment.CODEC.encodeStart(NbtOps.INSTANCE, valid).getOrThrow();
		validTag.put("backpack", GlobalPos.CODEC.encodeStart(NbtOps.INSTANCE, invalid.backpack()).getOrThrow());
		validTag.put("facing", Direction.CODEC.encodeStart(NbtOps.INSTANCE, invalid.facing()).getOrThrow());
		ByteBuf buffer = Unpooled.buffer();
		try {
			SleepingBagDeployment.STREAM_CODEC.encode(buffer, invalid);

			assertTrue(SleepingBagDeployment.CODEC.parse(NbtOps.INSTANCE, validTag).error().isPresent());
			assertThrows(DecoderException.class, () -> SleepingBagDeployment.STREAM_CODEC.decode(buffer));
		} finally {
			buffer.release();
		}
	}

	@Test
	void togglePlacedRejectsUnloadedOrOutOfReachBackpackBeforeReadingEntity() {
		ServerLevel level = mock(ServerLevel.class);
		Player player = mock(Player.class);
		BlockPos pos = new BlockPos(1, 64, 1);
		when(player.level()).thenReturn(level);
		when(player.isAlive()).thenReturn(true);

		boolean unloaded = SleepingBagService.togglePlaced(player, pos, null);

		assertFalse(unloaded);
		verify(level, never()).getBlockEntity(any());

		when(level.hasChunkAt(pos)).thenReturn(true);

		boolean outOfReach = SleepingBagService.togglePlaced(player, pos, null);

		assertFalse(outOfReach);
		verify(level, never()).getBlockEntity(any());
	}

	@Test
	void reconcileBagWaitsForBackpackChunkAndPacksIfBackpackIsMissingOnLoad() {
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, new BlockPos(15, 64, 12)), new BlockPos(17, 64, 12),
				Direction.EAST, UUID.randomUUID());
		ChunkPos ownerChunk = ChunkPos.containing(deployment.backpack().pos());
		ServerLevel level = mock(ServerLevel.class);
		SleepingBagBlockEntity bag = mock(SleepingBagBlockEntity.class);
		when(level.dimension()).thenReturn(Level.OVERWORLD);
		when(level.getBlockEntity(deployment.foot())).thenReturn(bag);
		when(bag.getDeployment()).thenReturn(Optional.of(deployment));
		when(bag.consumeLoadCheck()).thenReturn(true);
		when(level.hasChunkAt(deployment.foot())).thenReturn(true);
		when(level.hasChunkAt(deployment.head())).thenReturn(true);
		when(level.getBlockEntity(deployment.head())).thenReturn(bag);
		BlockState footState = ModBlocks.SLEEPING_BAG.get().defaultBlockState().setValue(BedBlock.FACING, deployment.facing()).setValue(BedBlock.PART,
				BedPart.FOOT);
		when(level.getBlockState(deployment.foot())).thenReturn(footState);
		when(level.getBlockState(deployment.head())).thenReturn(footState.setValue(BedBlock.PART, BedPart.HEAD));
		when(level.getBlockState(deployment.foot().below())).thenReturn(Blocks.STONE.defaultBlockState());

		SleepingBagService.reconcileBag(level, deployment.foot());

		verify(level, never()).removeBlock(any(), anyBoolean());
		verify(level, never()).getBlockState(deployment.head().below());
		verify(level, never()).scheduleTick(eq(deployment.foot()), any(Block.class), anyInt());
		verify(level, never()).getBlockEntity(deployment.backpack().pos());

		when(level.hasChunk(ownerChunk.x(), ownerChunk.z())).thenReturn(true);
		when(level.hasChunkAt(deployment.backpack().pos())).thenReturn(true);

		SleepingBagService.reconcileLoadedChunk(level, ownerChunk);

		verify(level).getBlockState(deployment.foot().below());
		verify(level).removeBlock(deployment.foot(), false);
		verify(level).removeBlock(deployment.head(), false);
	}

	@Test
	void reconcileBagAfterPartnerUpdateRemovesOnlyTheMatchingDeployment() {
		BlockPos head = new BlockPos(12, 64, 12);
		BlockPos foot = head.north();
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, foot.north()), head, Direction.SOUTH, UUID.randomUUID());
		SleepingBagDeployment foreignDeployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, head.east()), head, Direction.SOUTH,
				UUID.randomUUID());
		ServerLevel level = mock(ServerLevel.class);
		SleepingBagBlockEntity ownFoot = mock(SleepingBagBlockEntity.class);
		SleepingBagBlockEntity foreignHead = mock(SleepingBagBlockEntity.class);
		BlockState state = ModBlocks.SLEEPING_BAG.get().defaultBlockState().setValue(BedBlock.FACING, Direction.SOUTH);
		when(level.dimension()).thenReturn(Level.OVERWORLD);
		when(level.hasChunkAt(foot)).thenReturn(true);
		when(level.hasChunkAt(head)).thenReturn(true);
		when(level.getBlockEntity(foot)).thenReturn(ownFoot);
		when(level.getBlockEntity(head)).thenReturn(foreignHead);
		when(ownFoot.getDeployment()).thenReturn(Optional.of(deployment));
		when(foreignHead.getDeployment()).thenReturn(Optional.of(foreignDeployment));
		when(level.getBlockState(foot)).thenReturn(state.setValue(BedBlock.PART, BedPart.FOOT));
		when(level.getBlockState(head)).thenReturn(state.setValue(BedBlock.PART, BedPart.HEAD));
		when(level.getBlockState(foot.below())).thenReturn(Blocks.STONE.defaultBlockState());

		SleepingBagService.reconcileBag(level, foot);

		verify(level).removeBlock(foot, false);
		verify(level, never()).removeBlock(eq(head), anyBoolean());
		verify(level, never()).getEntitiesOfClass(eq(LivingEntity.class), any(), any());
	}

	@Test
	void removeDeploymentWakesOnceAndUsesLoadedSurfaceWhenNearbyStandingRoomIsBlocked() {
		BlockPos head = new BlockPos(12, 64, 12);
		BlockPos surface = head.atY(80);
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, head.north(2)), head, Direction.SOUTH, UUID.randomUUID());
		Level level = mock(Level.class);
		LivingEntity sleeper = mock(LivingEntity.class);
		SleepingBagBlockEntity bag = mock(SleepingBagBlockEntity.class);
		when(level.dimension()).thenReturn(Level.OVERWORLD);
		when(level.getMaxY()).thenReturn(319);
		when(level.getWorldBorder()).thenReturn(new WorldBorder());
		when(level.hasChunkAt(any())).thenAnswer(invocation -> !deployment.backpack().pos().equals(invocation.getArgument(0)));
		when(level.hasChunksAt(any(BlockPos.class), any(BlockPos.class))).thenReturn(true);
		when(level.getHeightmapPos(Heightmap.Types.MOTION_BLOCKING_NO_LEAVES, head)).thenReturn(surface);
		when(level.getBlockState(any())).thenReturn(Blocks.AIR.defaultBlockState());
		when(level.getBlockCollisions(isNull(), any())).thenReturn(List.of());
		when(level.noCollision(eq(sleeper), argThat(box -> box.minY == surface.getY()))).thenReturn(true);
		when(level.getEntitiesOfClass(eq(LivingEntity.class), any(), any())).thenReturn(List.of(sleeper));
		when(sleeper.getType()).thenAnswer(invocation -> EntityTypes.PLAYER);
		when(sleeper.getDimensions(Pose.STANDING)).thenReturn(EntityTypes.PLAYER.getDimensions());
		when(sleeper.position()).thenReturn(Vec3.atBottomCenterOf(head));
		when(level.getBlockEntity(head)).thenReturn(bag);
		when(bag.getDeployment()).thenReturn(Optional.of(deployment));

		SleepingBagService.removeDeployment(level, deployment, true);

		InOrder teardown = inOrder(sleeper, level);
		teardown.verify(sleeper).stopSleeping();
		teardown.verify(sleeper).teleportTo(surface.getX() + 0.5, surface.getY(), surface.getZ() + 0.5);
		teardown.verify(level).removeBlock(head, false);
		verify(sleeper, times(1)).stopSleeping();
	}

	@Test
	void checkWakeExitMovesAwakePlayerOutOfBlockedVanillaExit() {
		BlockPos head = new BlockPos(12, 64, 12);
		BlockPos surface = head.atY(80);
		ServerLevel level = mock(ServerLevel.class);
		ServerPlayer player = mock(ServerPlayer.class);
		when(player.level()).thenReturn(level);
		when(player.isAlive()).thenReturn(true);
		when(player.position()).thenReturn(Vec3.atBottomCenterOf(head.above()));
		when(player.getType()).thenAnswer(invocation -> EntityTypes.PLAYER);
		when(player.getDimensions(Pose.STANDING)).thenReturn(EntityTypes.PLAYER.getDimensions());
		when(level.getMaxY()).thenReturn(319);
		when(level.getWorldBorder()).thenReturn(new WorldBorder());
		when(level.hasChunkAt(any())).thenReturn(true);
		when(level.hasChunksAt(any(BlockPos.class), any(BlockPos.class))).thenReturn(true);
		when(level.getHeightmapPos(Heightmap.Types.MOTION_BLOCKING_NO_LEAVES, head)).thenReturn(surface);
		when(level.getBlockState(any())).thenReturn(Blocks.AIR.defaultBlockState());
		when(level.getBlockCollisions(isNull(), any())).thenReturn(List.of());
		when(level.noCollision(eq(player), argThat(box -> box.minY == surface.getY()))).thenReturn(true);

		SleepingBagService.checkWakeExit(level, player, head);

		verify(player, never()).stopSleeping();
		verify(player).teleportTo(surface.getX() + 0.5, surface.getY(), surface.getZ() + 0.5);
	}

	@Test
	void canDeployFromAllowsPrimaryButNotSecondaryOrCreativeLinkedCopy() {
		ServerLevel level = mock(ServerLevel.class);
		LinkedStorageGroupsSavedData savedData = mock(LinkedStorageGroupsSavedData.class);
		LinkedStorageGroupManager manager = mock(LinkedStorageGroupManager.class);
		LinkedStorageEndpointData primary = new LinkedStorageEndpointData(UUID.randomUUID(), UUID.randomUUID());
		LinkedStorageEndpointData secondary = new LinkedStorageEndpointData(primary.groupId(), UUID.randomUUID());
		ItemStack primaryStack = new ItemStack(ModItems.BACKPACK.get());
		primaryStack.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, primary);
		ItemStack secondaryStack = new ItemStack(ModItems.BACKPACK.get());
		secondaryStack.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, secondary);
		ItemStack ordinaryStack = new ItemStack(ModItems.BACKPACK.get());
		when(savedData.manager()).thenReturn(manager);
		when(manager.isPrimaryEndpoint(primary.groupId(), primary.endpointId())).thenReturn(true);
		try (MockedStatic<LinkedStorageGroupsSavedData> groups = mockStatic(LinkedStorageGroupsSavedData.class)) {
			groups.when(() -> LinkedStorageGroupsSavedData.get(level)).thenReturn(savedData);

			boolean primaryAllowed = SleepingBagService.canDeployFrom(level, primaryStack, false);
			boolean secondaryAllowed = SleepingBagService.canDeployFrom(level, secondaryStack, false);
			boolean creativeLinkedAllowed = SleepingBagService.canDeployFrom(level, primaryStack, true);
			boolean creativeOrdinaryAllowed = SleepingBagService.canDeployFrom(level, ordinaryStack, true);

			assertTrue(primaryAllowed);
			assertFalse(secondaryAllowed);
			assertFalse(creativeLinkedAllowed);
			assertTrue(creativeOrdinaryAllowed);
		}
	}

	@Test
	void deployCarriedRejectsClientWithoutChangingInventory() {
		Player player = mock(Player.class);
		when(player.level()).thenReturn(mock(Level.class));
		BackpackPickupSlot source = mock(BackpackPickupSlot.class);
		BlockHitResult hit = new BlockHitResult(Vec3.ZERO, Direction.UP, BlockPos.ZERO, false);

		boolean deployed = SleepingBagService.deployCarried(player, source, hit);

		assertFalse(deployed);
		verifyNoInteractions(source);
	}
}
