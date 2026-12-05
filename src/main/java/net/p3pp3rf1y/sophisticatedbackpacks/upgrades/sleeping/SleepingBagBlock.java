package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import com.mojang.serialization.MapCodec;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.tags.BlockTags;
import net.minecraft.util.RandomSource;
import net.minecraft.world.InteractionResult;
import net.minecraft.world.attribute.BedRule;
import net.minecraft.world.attribute.EnvironmentAttributes;
import net.minecraft.world.entity.monster.piglin.PiglinAi;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.level.BlockGetter;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.LevelReader;
import net.minecraft.world.level.ScheduledTickAccess;
import net.minecraft.world.level.block.BedBlock;
import net.minecraft.world.level.block.EntityBlock;
import net.minecraft.world.level.block.RenderShape;
import net.minecraft.world.level.block.entity.BlockEntity;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.level.block.state.properties.BedPart;
import net.minecraft.world.level.gameevent.GameEvent;
import net.minecraft.world.phys.BlockHitResult;
import net.minecraft.world.phys.shapes.CollisionContext;
import net.minecraft.world.phys.shapes.VoxelShape;

import java.util.Optional;

public class SleepingBagBlock extends BedBlock implements EntityBlock {
	public static final MapCodec<BedBlock> CODEC = simpleCodec(SleepingBagBlock::new);
	private static final VoxelShape SHAPE = box(0, 0, 0, 16, 2, 16);

	public SleepingBagBlock(Properties properties) {
		super(DyeColor.LIGHT_BLUE, properties);
	}

	@Override
	public MapCodec<BedBlock> codec() {
		return CODEC;
	}

	@Override
	public RenderShape getRenderShape(BlockState state) {
		return RenderShape.MODEL;
	}

	@Override
	public VoxelShape getShape(BlockState state, BlockGetter level, BlockPos pos, CollisionContext context) {
		return SHAPE;
	}

	@Override
	public BlockEntity newBlockEntity(BlockPos pos, BlockState state) {
		return new SleepingBagBlockEntity(pos, state);
	}

	@Override
	public InteractionResult useWithoutItem(BlockState state, Level level, BlockPos pos, Player player, BlockHitResult hit) {
		if (!level.isClientSide()) {
			trySleep(state, level, pos, player);
		}
		return level.isClientSide() ? InteractionResult.SUCCESS : InteractionResult.SUCCESS_SERVER;
	}

	private void trySleep(BlockState state, Level level, BlockPos pos, Player player) {
		BlockPos head = state.getValue(PART) == BedPart.HEAD ? pos : pos.relative(state.getValue(FACING));
		BedRule rule = level.environmentAttributes().getValue(EnvironmentAttributes.BED_RULE, head);
		if (rule.explodes() || rule.canSleep() == BedRule.Rule.NEVER) {
			SleepingBagService.message(player, SleepingBagService.Message.UNSAFE_DIMENSION);
			return;
		}

		Optional<SleepingBagDeployment> deployment = SleepingBagService.deploymentAtHalf(level, pos, state)
				.filter(value -> SleepingBagService.hasValidDeployment(level, value));
		if (deployment.isEmpty()) {
			SleepingBagService.message(player, SleepingBagService.Message.UNSAFE_SPACE);
			return;
		}
		SleepingBagDeployment value = deployment.get();
		if (SleepingBagService.isOccupied(level, value)) {
			SleepingBagService.message(player, SleepingBagService.Message.OCCUPIED);
		} else if (!SleepingBagService.canSleepHere(player, value.head(), value.facing())) {
			SleepingBagService.message(player, SleepingBagService.Message.UNSAFE_SPACE);
		} else {
			SleepingBagService.startSleeping(player, value.head());
		}
	}

	@Override
	protected BlockState updateShape(BlockState state, LevelReader level, ScheduledTickAccess ticks, BlockPos pos, Direction direction, BlockPos neighborPos,
			BlockState neighbor, RandomSource random) {
		if (level instanceof ServerLevel world) {
			Direction facing = state.getValue(FACING);
			Direction partner = state.getValue(PART) == BedPart.FOOT ? facing : facing.getOpposite();
			if (direction == partner) {
				Optional<SleepingBagDeployment> deployment = SleepingBagService.deploymentAtHalf(world, pos, state);
				if (deployment.isPresent() && deployment.equals(SleepingBagService.deploymentAtHalf(world, neighborPos, neighbor))) {
					return state.setValue(OCCUPIED, neighbor.getValue(OCCUPIED));
				}
				ticks.scheduleTick(pos, this, 1);
			} else if (direction == Direction.DOWN && !neighbor.isFaceSturdy(level, neighborPos, Direction.UP)) {
				ticks.scheduleTick(pos, this, 1);
			}
		}
		return state;
	}

	@Override
	public BlockState playerWillDestroy(Level level, BlockPos pos, BlockState state, Player player) {
		spawnDestroyParticles(level, player, pos, state);
		if (level instanceof ServerLevel serverLevel && state.is(BlockTags.GUARDED_BY_PIGLINS)) {
			PiglinAi.angerNearbyPiglins(serverLevel, player, false);
		}
		level.gameEvent(GameEvent.BLOCK_DESTROY, pos, GameEvent.Context.of(player, state));
		return state;
	}

	@Override
	public void tick(BlockState state, ServerLevel level, BlockPos pos, RandomSource random) {
		SleepingBagService.reconcileBag(level, pos);
	}
}
