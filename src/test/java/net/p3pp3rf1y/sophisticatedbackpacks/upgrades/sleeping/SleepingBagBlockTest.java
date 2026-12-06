package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.SharedConstants;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.GlobalPos;
import net.minecraft.server.Bootstrap;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.util.RandomSource;
import net.minecraft.world.attribute.BedRule;
import net.minecraft.world.attribute.EnvironmentAttributeSystem;
import net.minecraft.world.attribute.EnvironmentAttributes;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.level.BlockGetter;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.block.Blocks;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.level.block.state.properties.BedPart;
import net.minecraft.world.phys.AABB;
import net.minecraft.world.phys.BlockHitResult;
import net.minecraft.world.phys.Vec3;
import net.minecraft.world.phys.shapes.CollisionContext;
import net.p3pp3rf1y.sophisticatedbackpacks.client.gui.BackpackTranslationHelper;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.util.Optional;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class SleepingBagBlockTest {
	@BeforeAll
	static void bootstrap() {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
	}

	@Test
	void updateShapeSchedulesSupportCheckWithoutRemovingFootImmediately() {
		SleepingBagBlock block = ModBlocks.SLEEPING_BAG.get();
		ServerLevel level = mock(ServerLevel.class);
		BlockPos pos = new BlockPos(10, 64, 10);
		BlockState state = block.defaultBlockState().setValue(SleepingBagBlock.PART, BedPart.FOOT);

		BlockState updated = block.updateShape(state, level, level, pos, Direction.DOWN, pos.below(), Blocks.AIR.defaultBlockState(), RandomSource.create());

		assertEquals(state, updated);
		verify(level).scheduleTick(pos, block, 1);
		verify(level, never()).removeBlock(any(), anyBoolean());
	}

	@Test
	void updateShapeIgnoresOccupancyFromADifferentDeployment() {
		SleepingBagBlock block = ModBlocks.SLEEPING_BAG.get();
		ServerLevel level = mock(ServerLevel.class);
		BlockPos head = new BlockPos(10, 64, 10);
		BlockPos foot = head.south();
		BlockState footState = block.defaultBlockState().setValue(SleepingBagBlock.FACING, Direction.NORTH).setValue(SleepingBagBlock.PART, BedPart.FOOT);
		BlockState headState = footState.setValue(SleepingBagBlock.PART, BedPart.HEAD).setValue(SleepingBagBlock.OCCUPIED, true);
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, foot.south()), head, Direction.NORTH, UUID.randomUUID());
		SleepingBagDeployment otherDeployment = new SleepingBagDeployment(deployment.backpack(), head, Direction.NORTH, UUID.randomUUID());
		SleepingBagBlockEntity ownFoot = mock(SleepingBagBlockEntity.class);
		SleepingBagBlockEntity neighborHead = mock(SleepingBagBlockEntity.class);
		when(level.dimension()).thenReturn(Level.OVERWORLD);
		when(level.getBlockEntity(foot)).thenReturn(ownFoot);
		when(level.getBlockEntity(head)).thenReturn(neighborHead);
		when(ownFoot.getDeployment()).thenReturn(Optional.of(deployment));
		when(neighborHead.getDeployment()).thenReturn(Optional.of(otherDeployment));

		BlockState updated = block.updateShape(footState, level, level, foot, Direction.NORTH, head, headState, RandomSource.create());

		assertEquals(footState, updated);
	}

	@Test
	void useWithoutItemAndPlayerWillDestroyIgnoreAnotherSleepingBagWhenFootIsMisoriented() {
		SleepingBagBlock block = ModBlocks.SLEEPING_BAG.get();
		Level level = mock(Level.class);
		Player player = mock(Player.class);
		BlockPos foreignHead = new BlockPos(10, 64, 10);
		BlockPos foot = foreignHead.south();
		BlockState footState = block.defaultBlockState().setValue(SleepingBagBlock.FACING, Direction.NORTH).setValue(SleepingBagBlock.PART, BedPart.FOOT);
		BlockState headState = footState.setValue(SleepingBagBlock.PART, BedPart.HEAD);
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, foot.west()), foot.east(), Direction.EAST,
				UUID.randomUUID());
		SleepingBagBlockEntity bag = mock(SleepingBagBlockEntity.class);
		when(player.isCreative()).thenReturn(true);
		when(level.dimension()).thenReturn(Level.OVERWORLD);
		when(level.getBlockEntity(foot)).thenReturn(bag);
		when(bag.getDeployment()).thenReturn(Optional.of(deployment));
		when(level.getBlockState(foreignHead)).thenReturn(headState);
		EnvironmentAttributeSystem environment = mock(EnvironmentAttributeSystem.class);
		when(level.environmentAttributes()).thenReturn(environment);
		when(environment.getValue(EnvironmentAttributes.BED_RULE, foreignHead)).thenReturn(BedRule.CAN_SLEEP_WHEN_DARK);

		block.useWithoutItem(footState, level, foot, player, new BlockHitResult(Vec3.atCenterOf(foot), Direction.UP, foot, false));
		block.playerWillDestroy(level, foot, footState, player);

		verify(player, never()).startSleepInBed(any(), any(), any(), any());
		verify(level, never()).getBlockEntity(foreignHead);
		verify(level, never()).setBlock(eq(foreignHead), any(), anyInt());
	}

	@Test
	void useWithoutItemRejectsANonExplodingNeverSleepRuleAtTheHead() {
		SleepingBagBlock block = ModBlocks.SLEEPING_BAG.get();
		Level level = mock(Level.class);
		Player player = mock(Player.class);
		EnvironmentAttributeSystem environment = mock(EnvironmentAttributeSystem.class);
		BlockPos foot = new BlockPos(10, 64, 10);
		BlockState state = block.defaultBlockState().setValue(SleepingBagBlock.FACING, Direction.NORTH).setValue(SleepingBagBlock.PART, BedPart.FOOT);
		when(level.environmentAttributes()).thenReturn(environment);
		when(environment.getValue(EnvironmentAttributes.BED_RULE, foot.north()))
				.thenReturn(new BedRule(BedRule.Rule.NEVER, BedRule.Rule.ALWAYS, false, false, Optional.empty()));

		block.useWithoutItem(state, level, foot, player, new BlockHitResult(Vec3.atCenterOf(foot), Direction.UP, foot, false));

		verify(player).sendOverlayMessage(BackpackTranslationHelper.INSTANCE.translStatusMessage("sleeping_bag_unsafe_dimension"));
		verify(player, never()).startSleepInBed(any(), any(), any(), any());
	}

	@Test
	void getShapeAndCollisionFillBlockWidthAtNorthFacingHead() {
		assertFullWidthShape(Direction.NORTH, BedPart.HEAD);
	}

	@Test
	void getShapeAndCollisionFillBlockWidthAtEastFacingFoot() {
		assertFullWidthShape(Direction.EAST, BedPart.FOOT);
	}

	private static void assertFullWidthShape(Direction facing, BedPart part) {
		SleepingBagBlock block = ModBlocks.SLEEPING_BAG.get();
		BlockGetter level = mock(BlockGetter.class);
		CollisionContext context = CollisionContext.empty();
		AABB expected = new AABB(0, 0, 0, 1, 2.0 / 16, 1);
		BlockState state = block.defaultBlockState().setValue(SleepingBagBlock.FACING, facing).setValue(SleepingBagBlock.PART, part);

		AABB outline = block.getShape(state, level, BlockPos.ZERO, context).bounds();
		AABB collision = state.getCollisionShape(level, BlockPos.ZERO, context).bounds();

		assertEquals(expected, outline);
		assertEquals(expected, collision);
	}
}
