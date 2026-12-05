package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import com.mojang.serialization.MapCodec;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.tags.BlockTags;
import net.minecraft.util.RandomSource;
import net.minecraft.world.InteractionResult;
import net.minecraft.world.entity.monster.piglin.PiglinAi;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.level.BlockGetter;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.LevelAccessor;
import net.minecraft.world.level.block.BedBlock;
import net.minecraft.world.level.block.Block;
import net.minecraft.world.level.block.RenderShape;
import net.minecraft.world.level.block.SoundType;
import net.minecraft.world.level.block.entity.BlockEntity;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.level.block.state.properties.BedPart;
import net.minecraft.world.level.gameevent.GameEvent;
import net.minecraft.world.level.material.PushReaction;
import net.minecraft.world.phys.BlockHitResult;
import net.minecraft.world.phys.shapes.CollisionContext;
import net.minecraft.world.phys.shapes.VoxelShape;

import java.util.Optional;

public class SleepingBagBlock extends BedBlock {
	public static final MapCodec<BedBlock> CODEC = simpleCodec(SleepingBagBlock::new);
	private static final VoxelShape SHAPE = box(0, 0, 0, 16, 2, 16);

	public SleepingBagBlock() {
		this(Properties.of().strength(0.2F).sound(SoundType.WOOL).noOcclusion().noLootTable().pushReaction(PushReaction.DESTROY));
	}

	private SleepingBagBlock(Properties properties) {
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
		if (!level.isClientSide) {
			trySleep(state, level, pos, player);
		}
		return InteractionResult.sidedSuccess(level.isClientSide);
	}

	private void trySleep(BlockState state, Level level, BlockPos pos, Player player) {
		if (!level.dimensionType().bedWorks() || !level.dimensionType().natural()) {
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
	public void neighborChanged(BlockState state, Level level, BlockPos pos, Block neighborBlock, BlockPos neighborPos, boolean movedByPiston) {
		if (!level.isClientSide() && neighborPos.equals(pos.below())) {
			SleepingBagService.checkSupport(level, pos);
		}
	}

	@Override
	protected BlockState updateShape(BlockState state, Direction direction, BlockState neighbor, LevelAccessor level, BlockPos pos, BlockPos neighborPos) {
		if (!level.isClientSide()) {
			Direction facing = state.getValue(FACING);
			Direction partner = state.getValue(PART) == BedPart.FOOT ? facing : facing.getOpposite();
			if (direction == partner && level instanceof Level world) {
				Optional<SleepingBagDeployment> deployment = SleepingBagService.deploymentAtHalf(world, pos, state);
				if (deployment.isPresent() && deployment.equals(SleepingBagService.deploymentAtHalf(world, neighborPos, neighbor))) {
					return state.setValue(OCCUPIED, neighbor.getValue(OCCUPIED));
				}
				level.scheduleTick(pos, this, 1);
			} else if (direction == Direction.DOWN && !neighbor.isFaceSturdy(level, neighborPos, Direction.UP)) {
				level.scheduleTick(pos, this, 1);
			}
		}
		return state;
	}

	@Override
	public BlockState playerWillDestroy(Level level, BlockPos pos, BlockState state, Player player) {
		spawnDestroyParticles(level, player, pos, state);
		if (state.is(BlockTags.GUARDED_BY_PIGLINS)) {
			PiglinAi.angerNearbyPiglins(player, false);
		}
		level.gameEvent(GameEvent.BLOCK_DESTROY, pos, GameEvent.Context.of(player, state));
		return state;
	}

	@Override
	public void onRemove(BlockState state, Level level, BlockPos pos, BlockState replacement, boolean moving) {
		if (!state.is(replacement.getBlock()) && !level.isClientSide) {
			SleepingBagService.deploymentAt(level, pos).ifPresent(deployment -> SleepingBagService.removeDeployment(level, deployment, true));
		}
		super.onRemove(state, level, pos, replacement, moving);
	}

	@Override
	public void tick(BlockState state, ServerLevel level, BlockPos pos, RandomSource random) {
		SleepingBagService.reconcileBag(level, pos);
	}
}
