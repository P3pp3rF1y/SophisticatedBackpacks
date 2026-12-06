package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.GlobalPos;
import net.minecraft.server.MinecraftServer;
import net.minecraft.server.TickTask;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.sounds.SoundEvents;
import net.minecraft.sounds.SoundSource;
import net.minecraft.world.attribute.BedRule;
import net.minecraft.world.entity.LivingEntity;
import net.minecraft.world.entity.Pose;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.entity.vehicle.DismountHelper;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.ItemStackTemplate;
import net.minecraft.world.level.ChunkPos;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.block.BedBlock;
import net.minecraft.world.level.block.Block;
import net.minecraft.world.level.block.GrassBlock;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.level.block.state.properties.BedPart;
import net.minecraft.world.level.levelgen.Heightmap;
import net.minecraft.world.phys.AABB;
import net.minecraft.world.phys.BlockHitResult;
import net.minecraft.world.phys.HitResult;
import net.minecraft.world.phys.Vec3;
import net.minecraft.world.phys.shapes.CollisionContext;
import net.neoforged.bus.api.EventPriority;
import net.neoforged.neoforge.capabilities.Capabilities;
import net.neoforged.neoforge.common.NeoForge;
import net.neoforged.neoforge.common.util.BlockSnapshot;
import net.neoforged.neoforge.event.EventHooks;
import net.neoforged.neoforge.event.entity.player.CanContinueSleepingEvent;
import net.neoforged.neoforge.event.entity.player.PlayerSetSpawnEvent;
import net.neoforged.neoforge.event.entity.player.PlayerWakeUpEvent;
import net.neoforged.neoforge.event.level.ChunkEvent;
import net.neoforged.neoforge.event.level.LevelEvent;
import net.neoforged.neoforge.event.level.block.BreakBlockEvent;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackBlock;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackBlockEntity;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackPickupSlot;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackLinkedStorageResolver;
import net.p3pp3rf1y.sophisticatedbackpacks.client.gui.BackpackTranslationHelper;
import net.p3pp3rf1y.sophisticatedbackpacks.common.gui.BackpackContainer;
import net.p3pp3rf1y.sophisticatedbackpacks.common.gui.BackpackContext;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointData;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointStackState;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageGroupsSavedData;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageStackLifecycle;
import net.p3pp3rf1y.sophisticatedcore.renderdata.RenderData;
import net.p3pp3rf1y.sophisticatedcore.util.WorldHelper;
import org.jspecify.annotations.Nullable;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.UUID;

public final class SleepingBagService {
	private static final int STAGING_FLAGS = Block.UPDATE_KNOWN_SHAPE;
	private static final Set<UUID> REMOVING = new HashSet<>();
	private static final Set<UUID> CHECKING_BREAKS = new HashSet<>();
	private static final Map<ServerLevel, Map<ChunkPos, Map<SleepingBagDeployment, PendingDeploymentAction>>> PENDING_DEPLOYMENTS = new HashMap<>();
	@Nullable
	private static SleepAttempt activeSleepAttempt;

	private SleepingBagService() {
	}

	public static void registerEvents() {
		NeoForge.EVENT_BUS.addListener(SleepingBagService::preventSpawnChange);
		NeoForge.EVENT_BUS.addListener(SleepingBagService::checkSleepingSafety);
		NeoForge.EVENT_BUS.addListener(SleepingBagService::onPlayerWakeUp);
		NeoForge.EVENT_BUS.addListener(SleepingBagService::onChunkLoad);
		NeoForge.EVENT_BUS.addListener(SleepingBagService::onLevelUnload);
		NeoForge.EVENT_BUS.addListener(EventPriority.LOWEST, SleepingBagService::preventOccupiedBreak);
	}

	private static void onPlayerWakeUp(PlayerWakeUpEvent event) {
		if (!(event.getEntity() instanceof ServerPlayer player)) {
			return;
		}
		ServerLevel level = player.level();
		player.getSleepingPos().filter(head -> level.hasChunkAt(head) && level.getBlockState(head).getBlock() instanceof SleepingBagBlock)
				.filter(head -> deploymentAt(level, head).filter(value -> REMOVING.contains(value.id())).isEmpty())
				.ifPresent(head -> afterCurrentTask(level, () -> checkWakeExit(level, player, head)));
	}

	static void checkWakeExit(ServerLevel level, ServerPlayer player, BlockPos head) {
		if (player.level() == level && player.isAlive() && !player.isSleeping() && player.position().distanceToSqr(Vec3.atCenterOf(head)) <= 16
				&& !isSafeStandingPosition(level, player, player.position())) {
			findNearbyWakeExit(level, player, head).ifPresent(position -> player.teleportTo(position.x, position.y, position.z));
		}
	}

	private static void afterCurrentTask(ServerLevel level, Runnable task) {
		MinecraftServer server = level.getServer();
		server.schedule(new TickTask(server.getTickCount(), task));
	}

	private static void checkSleepingSafety(CanContinueSleepingEvent event) {
		if (!(event.getEntity() instanceof Player player) || !event.mayContinueSleeping() || player.tickCount % 20 != 0) {
			return;
		}
		player.getSleepingPos().flatMap(head -> deploymentAt(player.level(), head)).ifPresent(deployment -> {
			if (!hasValidDeployment(player.level(), deployment) || !hasSafeSleepingSpace(player, deployment.head(), deployment.facing())) {
				event.setContinueSleeping(false);
			}
		});
	}

	private static void preventSpawnChange(PlayerSetSpawnEvent event) {
		SleepAttempt attempt = activeSleepAttempt;
		if (attempt != null && attempt.player() == event.getEntity() && attempt.head().dimension().equals(event.getSpawnLevel())
				&& attempt.head().pos().equals(event.getNewSpawn()) && !event.isForced()) {
			event.setCanceled(true);
		}
	}

	static void startSleeping(Player player, SleepingBagBlock block, BlockState headState, BedRule rule, BlockPos head) {
		SleepAttempt previous = activeSleepAttempt;
		activeSleepAttempt = new SleepAttempt(player, GlobalPos.of(player.level().dimension(), head));
		Optional<Player.BedSleepingProblem> sleepProblem = player.startSleepInBed(block, headState, rule, head).left();
		activeSleepAttempt = previous;

		sleepProblem.ifPresent(problem -> {
			if (problem.message() != null) {
				player.sendOverlayMessage(problem.message());
			}
		});
	}

	private static void preventOccupiedBreak(BreakBlockEvent event) {
		if (!(event.getLevel() instanceof Level level)) {
			return;
		}
		Optional<SleepingBagDeployment> deployment = deploymentAt(level, event.getPos());
		if (deployment.isEmpty() || CHECKING_BREAKS.contains(deployment.get().id())) {
			return;
		}
		if (isOccupied(level, deployment.get())) {
			message(event.getPlayer(), Message.OCCUPIED);
			event.setCanceled(true);
		} else if (!mayPack(event.getPlayer(), deployment.get(), Optional.of(event.getPos()))) {
			event.setCanceled(true);
		}
	}

	static Optional<SleepingBagDeployment> deploymentAt(Level level, BlockPos pos) {
		if (level.getBlockEntity(pos) instanceof SleepingBagBlockEntity bag) {
			return bag.getDeployment().filter(value -> value.isValid() && value.backpack().dimension().equals(level.dimension())
					&& (pos.equals(value.head()) || pos.equals(value.foot())));
		}
		if (level.getBlockEntity(pos) instanceof BackpackBlockEntity backpack) {
			return getUpgrade(backpack.getStorageWrapper()).flatMap(SleepingUpgradeWrapper::getDeployment)
					.filter(value -> value.backpack().equals(GlobalPos.of(level.dimension(), pos)));
		}
		return Optional.empty();
	}

	public static Optional<SleepingUpgradeWrapper> getUpgrade(IStorageWrapper wrapper) {
		return wrapper.getUpgradeHandler().getTypeWrappers(SleepingUpgradeItem.TYPE).stream().findFirst();
	}

	public static Optional<ItemStackTemplate> getRenderUpgrade(RenderData data) {
		return data.getUpgradeItemTemplates().stream().flatMap(Optional::stream).filter(stack -> stack.item().value() instanceof SleepingUpgradeItem)
				.findFirst();
	}

	public static boolean hasRolledBag(RenderData data) {
		return getRenderUpgrade(data).filter(stack -> stack.get(ModDataComponents.SLEEPING_BAG_DEPLOYMENT.get()) == null).isPresent();
	}

	public static int getRenderColor(RenderData data) {
		return getRenderUpgrade(data).map(stack -> stack.get(ModDataComponents.SLEEPING_BAG_COLOR.get())).orElse(SleepingUpgradeItem.DEFAULT_COLOR);
	}

	public static void message(Player player, Message message) {
		player.sendOverlayMessage(BackpackTranslationHelper.INSTANCE.translStatusMessage(message.statusKey));
	}

	static boolean isOccupied(Level level, SleepingBagDeployment deployment) {
		BlockPos head = deployment.head();
		if (!level.hasChunkAt(head) || deploymentAt(level, head).filter(deployment::equals).isEmpty()) {
			return false;
		}
		BlockState state = level.getBlockState(head);
		return state.getBlock() instanceof SleepingBagBlock && state.getValue(BedBlock.OCCUPIED) || !sleepers(level, head).isEmpty();
	}

	private static List<LivingEntity> sleepers(Level level, BlockPos head) {
		return level.getEntitiesOfClass(LivingEntity.class, new AABB(head).inflate(3), entity -> entity.getSleepingPos().filter(head::equals).isPresent());
	}

	public static boolean canSleepHere(Player player, BlockPos head, Direction facing) {
		Level level = player.level();
		BlockPos foot = head.relative(facing.getOpposite());
		if (!level.hasChunkAt(head) || !level.hasChunkAt(foot) || !level.getBlockState(head).is(ModBlocks.SLEEPING_BAG.get())
				|| !level.getBlockState(foot).is(ModBlocks.SLEEPING_BAG.get())
				|| !level.getBlockState(head.below()).isFaceSturdy(level, head.below(), Direction.UP)
				|| !level.getBlockState(foot.below()).isFaceSturdy(level, foot.below(), Direction.UP)) {
			return false;
		}
		return hasSafeSleepingSpace(player, head, facing);
	}

	private static boolean hasSafeSleepingSpace(Player player, BlockPos head, Direction facing) {
		Level level = player.level();
		Vec3 sleeping = Vec3.upFromBottomCenterOf(head, 0.6875);
		return level.noCollision(player, player.getDimensions(Pose.SLEEPING).makeBoundingBox(sleeping))
				&& level.noCollision(player, player.getDimensions(Pose.SLEEPING).makeBoundingBox(sleeping.add(0, -7.0 / 16, 0)))
				&& BedBlock.findStandUpPosition(player.getType(), level, head, facing, player.getYRot())
						.filter(position -> isSafeStandingPosition(level, player, position)).isPresent();
	}

	static Optional<SleepingBagDeployment> deploymentAtHalf(Level level, BlockPos pos, BlockState state) {
		if (!(state.getBlock() instanceof SleepingBagBlock)) {
			return Optional.empty();
		}
		return deploymentAt(level, pos).filter(value -> state.getValue(BedBlock.FACING) == value.facing()
				&& (state.getValue(BedBlock.PART) == BedPart.HEAD ? pos.equals(value.head()) : pos.equals(value.foot())));
	}

	static boolean hasValidDeployment(Level level, SleepingBagDeployment deployment) {
		return deployment.backpack().dimension().equals(level.dimension()) && level.hasChunkAt(deployment.backpack().pos())
				&& level.hasChunkAt(deployment.head()) && level.hasChunkAt(deployment.foot()) && !missingHalf(level, deployment.head(), deployment)
				&& !missingHalf(level, deployment.foot(), deployment) && hasMatchingBackpack(level, deployment);
	}

	private static boolean hasMatchingBackpack(Level level, SleepingBagDeployment deployment) {
		return level.getBlockEntity(deployment.backpack().pos()) instanceof BackpackBlockEntity backpack
				&& getUpgrade(backpack.getStorageWrapper()).flatMap(SleepingUpgradeWrapper::getDeployment).filter(deployment::equals).isPresent();
	}

	public static void handleGuiAction(Player player, SleepingUpgradeWrapper upgrade) {
		Optional<BackpackContext> liveContext = getLiveMenuContext(player, upgrade);
		if (liveContext.isEmpty()) {
			return;
		}
		BackpackContext context = liveContext.get();
		if (context.getType() == BackpackContext.ContextType.BLOCK_BACKPACK) {
			togglePlaced(player, context.getBackpackPosition(player), null);
		} else if (context.getType() == BackpackContext.ContextType.ITEM_BACKPACK && context instanceof BackpackContext.Item itemContext
				&& !upgrade.isDeployed()) {
			HitResult hit = player.pick(player.blockInteractionRange(), 1, false);
			if (hit instanceof BlockHitResult blockHit && hit.getType() == HitResult.Type.BLOCK) {
				if (deployCarried(player, itemContext.getPickupSlot(player), blockHit)) {
					context.saveBackpackStack();
					player.closeContainer();
				}
			} else {
				message(player, Message.LOOK_AT_GROUND);
			}
		} else {
			message(player, Message.PHYSICAL_BACKPACK_REQUIRED);
		}
	}

	static Optional<BackpackContext> getLiveMenuContext(Player player, SleepingUpgradeWrapper upgrade) {
		if (!(player instanceof ServerPlayer) || !player.isAlive() || player.isSpectator() || !(player.containerMenu instanceof BackpackContainer menu)) {
			return Optional.empty();
		}
		BackpackContext context = menu.getBackpackContext();
		return context.canInteractWith(player) && getUpgrade(menu.getStorageWrapper()).filter(value -> value == upgrade).isPresent()
				&& getUpgrade(context.getBackpackWrapper(player)).filter(value -> value == upgrade).isPresent() ? Optional.of(context) : Optional.empty();
	}

	public static boolean togglePlaced(Player player, BlockPos backpackPos, @Nullable Direction clickedFace) {
		if (!(player.level() instanceof ServerLevel level) || !player.isAlive() || player.isSpectator() || !level.hasChunkAt(backpackPos)
				|| !player.isWithinBlockInteractionRange(backpackPos, 0) || !WorldHelper.playerMayInteract(player, backpackPos)
				|| !(level.getBlockEntity(backpackPos) instanceof BackpackBlockEntity backpack)) {
			return false;
		}
		Optional<SleepingUpgradeWrapper> optional = getUpgrade(backpack.getStorageWrapper());
		if (optional.isEmpty()) {
			return false;
		}
		if (!canDeployFrom(level, backpack.getBackpackWrapper().getBackpack(), false)) {
			message(player, Message.PRIMARY_BACKPACK_REQUIRED);
			return false;
		}
		SleepingUpgradeWrapper upgrade = optional.get();
		if (upgrade.isDeployed()) {
			return packBackpack(player, backpackPos);
		}
		for (Layout layout : orderedLayouts(level, backpackPos, preferredPlacementDirection(clickedFace, player.getDirection()))) {
			if (tryDeploy(player, backpackPos, null, layout)) {
				return true;
			}
		}
		message(player, Message.NO_SPACE);
		return false;
	}

	static Direction preferredPlacementDirection(@Nullable Direction clickedFace, Direction fallback) {
		return clickedFace != null && clickedFace.getAxis().isHorizontal() ? clickedFace.getOpposite() : fallback;
	}

	public static boolean deployCarried(Player player, BackpackPickupSlot source, BlockHitResult hit) {
		if (!(player.level() instanceof ServerLevel level) || !player.isAlive() || player.isSpectator()
				|| !player.isWithinBlockInteractionRange(hit.getBlockPos(), 0)) {
			return false;
		}
		ItemStack backpack = source.getStack(player);
		if (!(backpack.getItem() instanceof BackpackItem item)) {
			return false;
		}
		if (!canDeployFrom(level, backpack, player.isCreative())) {
			message(player, Message.PRIMARY_BACKPACK_REQUIRED);
			return false;
		}
		IStorageWrapper wrapper = BackpackLinkedStorageResolver.resolveForGlobalUpgradeProcessing(player.level(), backpack);
		if (getUpgrade(wrapper).filter(value -> !value.isDeployed()).isEmpty()) {
			return false;
		}
		BlockState backpackState = BackpackBlock.withTankAndBatteryState(
				item.getBackpackBlock().defaultBlockState().setValue(BackpackBlock.FACING, player.getDirection().getOpposite()),
				wrapper.getRenderDataHandler().getData());
		CarriedPlacement carried = new CarriedPlacement(backpack, item, backpackState, source);
		BlockPos origin = player.level().getBlockState(hit.getBlockPos()).canBeReplaced() ? hit.getBlockPos() : hit.getBlockPos().relative(hit.getDirection());
		List<BlockPos> positions = new ArrayList<>();
		positions.add(origin);
		for (Direction direction : Direction.Plane.HORIZONTAL) {
			positions.add(origin.relative(direction));
		}
		if (tryCarriedLayouts(player, carried, positions, true) || tryCarriedLayouts(player, carried, positions, false)) {
			return true;
		}
		message(player, Message.NO_SPACE);
		return false;
	}

	private static boolean tryCarriedLayouts(Player player, CarriedPlacement carried, List<BlockPos> positions, boolean clearSpaceAbove) {
		for (BlockPos pos : positions) {
			for (Layout layout : orderedLayouts(player.level(), pos, player.getDirection())) {
				if (hasClearSpaceAbove(player.level(), layout) == clearSpaceAbove && tryDeploy(player, pos, carried, layout)) {
					return true;
				}
			}
		}
		return false;
	}

	static boolean canDeployFrom(ServerLevel level, ItemStack backpack, boolean copiesBackpack) {
		if (LinkedStorageStackLifecycle.classifyEndpoint(backpack) != LinkedStorageEndpointStackState.ENDPOINT) {
			return true;
		}
		// Creative placement would create a secondary endpoint, not move the primary.
		LinkedStorageEndpointData endpoint = backpack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
		return !copiesBackpack && LinkedStorageGroupsSavedData.get(level).manager().isPrimaryEndpoint(endpoint.groupId(), endpoint.endpointId());
	}

	private static List<Layout> orderedLayouts(Level level, BlockPos backpack, Direction direction) {
		List<Layout> result = layouts(backpack, direction);
		result.sort(Comparator.comparing(layout -> !hasClearSpaceAbove(level, layout)));
		return result;
	}

	static List<Layout> layouts(BlockPos backpack, Direction preferred) {
		List<Layout> result = new ArrayList<>();
		List<Direction> directions = new ArrayList<>();
		directions.add(preferred);
		for (Direction direction : Direction.Plane.HORIZONTAL) {
			if (direction != preferred) {
				directions.add(direction);
			}
		}
		for (Direction adjacent : directions) {
			BlockPos head = backpack.relative(adjacent);
			for (Direction outward : directions) {
				BlockPos foot = head.relative(outward);
				if (!foot.equals(backpack)) {
					result.add(new Layout(foot, head, outward.getOpposite()));
				}
			}
		}
		return result;
	}

	private static boolean clearAbove(Level level, BlockPos pos) {
		return level.hasChunkAt(pos) && level.isEmptyBlock(pos.above()) && level.isEmptyBlock(pos.above(2));
	}

	private static boolean hasClearSpaceAbove(Level level, Layout layout) {
		return clearAbove(level, layout.head()) && clearAbove(level, layout.foot());
	}

	private static boolean replaceable(Player player, BlockPos pos) {
		Level level = player.level();
		return level.hasChunkAt(pos) && level.getWorldBorder().isWithinBounds(pos) && !level.isOutsideBuildHeight(pos)
				&& player.isWithinBlockInteractionRange(pos, 0) && WorldHelper.playerMayInteract(player, pos)
				&& player.mayUseItemAt(pos, Direction.UP, ItemStack.EMPTY) && level.getBlockEntity(pos) == null && level.getBlockState(pos).canBeReplaced()
				&& level.getFluidState(pos).isEmpty() && level.getBlockState(pos.below()).isFaceSturdy(level, pos.below(), Direction.UP);
	}

	private static boolean tryDeploy(Player player, BlockPos backpackPos, @Nullable CarriedPlacement carried, Layout layout) {
		ServerLevel level = (ServerLevel) player.level();
		if (!replaceable(player, layout.foot()) || !replaceable(player, layout.head()) || carried != null && !replaceable(player, backpackPos)) {
			return false;
		}
		List<BlockSnapshot> snapshots = snapshotDeploymentBlocks(level, backpackPos, layout, carried != null);
		BlockState bagState = ModBlocks.SLEEPING_BAG.get().defaultBlockState().setValue(BedBlock.FACING, layout.facing());
		// Placement or protection checks can reject the layout after some blocks have already been staged.
		boolean committed = false;
		try {
			if (!stageDeploymentBlocks(level, backpackPos, carried, layout, bagState) || !canSleepHere(player, layout.head(), layout.facing())
					|| EventHooks.onMultiBlockPlace(player, snapshots, Direction.UP)) {
				return false;
			}
			if (!stagedBlocksStillMatch(level, backpackPos, carried, layout, bagState) || !canSleepHere(player, layout.head(), layout.facing())
					|| !attachDeployment(player, level, backpackPos, carried, layout)) {
				return false;
			}
			committed = true;
		} finally {
			if (!committed) {
				for (int index = snapshots.size() - 1; index >= 0; index--) {
					snapshots.get(index).restore(STAGING_FLAGS);
				}
			}
		}
		notifyDeploymentPlaced(level, backpackPos, snapshots);
		return true;
	}

	private static List<BlockSnapshot> snapshotDeploymentBlocks(ServerLevel level, BlockPos backpackPos, Layout layout, boolean placeBackpack) {
		List<BlockSnapshot> snapshots = new ArrayList<>();
		if (placeBackpack) {
			snapshots.add(BlockSnapshot.create(level.dimension(), level, backpackPos));
		}
		snapshots.add(BlockSnapshot.create(level.dimension(), level, layout.foot()));
		snapshots.add(BlockSnapshot.create(level.dimension(), level, layout.head()));
		return snapshots;
	}

	private static boolean stageDeploymentBlocks(ServerLevel level, BlockPos backpackPos, @Nullable CarriedPlacement carried, Layout layout,
			BlockState bagState) {
		if (carried != null && (!level.setBlock(backpackPos, carried.state(), STAGING_FLAGS)
				|| !level.isUnobstructed(carried.state(), backpackPos, CollisionContext.empty()))) {
			return false;
		}
		return level.setBlock(layout.foot(), bagState.setValue(BedBlock.PART, BedPart.FOOT), STAGING_FLAGS)
				&& level.setBlock(layout.head(), bagState.setValue(BedBlock.PART, BedPart.HEAD), STAGING_FLAGS)
				&& level.isUnobstructed(bagState, layout.foot(), CollisionContext.empty())
				&& level.isUnobstructed(bagState, layout.head(), CollisionContext.empty());
	}

	private static boolean stagedBlocksStillMatch(ServerLevel level, BlockPos backpackPos, @Nullable CarriedPlacement carried, Layout layout,
			BlockState bagState) {
		if (carried != null && (!level.getBlockState(backpackPos).equals(carried.state())
				|| !level.isUnobstructed(carried.state(), backpackPos, CollisionContext.empty()))) {
			return false;
		}
		return level.getBlockState(layout.head()).equals(bagState.setValue(BedBlock.PART, BedPart.HEAD))
				&& level.getBlockState(layout.foot()).equals(bagState.setValue(BedBlock.PART, BedPart.FOOT));
	}

	private static boolean attachDeployment(Player player, ServerLevel level, BlockPos backpackPos, @Nullable CarriedPlacement carried, Layout layout) {
		if (!(level.getBlockEntity(backpackPos) instanceof BackpackBlockEntity backpack)
				|| !(level.getBlockEntity(layout.head()) instanceof SleepingBagBlockEntity head)
				|| !(level.getBlockEntity(layout.foot()) instanceof SleepingBagBlockEntity foot)) {
			return false;
		}
		if (carried != null) {
			if (carried.source().getStack(player) != carried.stack() || carried.stack().isEmpty()) {
				return false;
			}
			backpack.setBackpack(carried.item().getBackpackCopy(player, level, carried.stack()));
		}
		Optional<SleepingUpgradeWrapper> optional = getUpgrade(backpack.getStorageWrapper()).filter(upgrade -> !upgrade.isDeployed());
		if (optional.isEmpty()) {
			return false;
		}
		SleepingUpgradeWrapper upgrade = optional.get();
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(level.dimension(), backpackPos), layout.head(), layout.facing(),
				UUID.randomUUID());
		int color = SleepingUpgradeItem.getColor(upgrade.getUpgradeStack());
		head.initialize(deployment, color);
		foot.initialize(deployment, color);
		upgrade.setDeployment(Optional.of(deployment));
		backpack.refreshRenderState();
		if (carried != null) {
			backpack.tryToAddToController();
			BackpackItem.stopBackpackSounds(backpack.getBackpackWrapper().getBackpack(), level, backpackPos);
			if (!player.isCreative()) {
				carried.stack().shrink(1);
				backpack.setPickupReturnSlot(carried.source());
			}
		}
		return true;
	}

	private static void notifyDeploymentPlaced(ServerLevel level, BlockPos backpackPos, List<BlockSnapshot> snapshots) {
		for (BlockSnapshot snapshot : snapshots) {
			BlockPos pos = snapshot.getPos();
			level.markAndNotifyBlock(pos, level.getChunkAt(pos), snapshot.getState(), level.getBlockState(pos), Block.UPDATE_ALL, Block.UPDATE_LIMIT);
		}
		level.playSound(null, backpackPos, SoundEvents.WOOL_PLACE, SoundSource.BLOCKS, 1, 1);
	}

	public static boolean tryPackDeploymentAt(Player player, BlockPos pos) {
		Level level = player.level();
		if (!(player instanceof ServerPlayer) || !player.isAlive() || player.isSpectator()) {
			return false;
		}
		Optional<SleepingBagDeployment> deployment = deploymentAt(level, pos);
		if (deployment.isEmpty()) {
			return false;
		}
		SleepingBagDeployment value = deployment.get();
		BlockPos backpackPos = value.backpack().pos();
		if (!hasValidDeployment(level, value) || !player.isWithinBlockInteractionRange(backpackPos, 0)
				|| !(level.getBlockEntity(backpackPos) instanceof BackpackBlockEntity backpack)) {
			return false;
		}
		boolean keyEnabled = getUpgrade(backpack.getStorageWrapper()).filter(SleepingUpgradeWrapper::isKeyInteractionEnabled).isPresent();
		return keyEnabled && packBackpack(player, backpackPos);
	}

	public static boolean packBackpack(Player player, BlockPos backpackPos) {
		Level level = player.level();
		if (!(level.getBlockEntity(backpackPos) instanceof BackpackBlockEntity backpack)) {
			return false;
		}
		if (level instanceof ServerLevel serverLevel && !canDeployFrom(serverLevel, backpack.getBackpackWrapper().getBackpack(), false)) {
			// Picking up a secondary endpoint does not pack the primary backpack's sleeping bag.
			return true;
		}
		Optional<SleepingBagDeployment> deployment = getUpgrade(backpack.getStorageWrapper()).flatMap(SleepingUpgradeWrapper::getDeployment);
		if (deployment.isEmpty()) {
			return true;
		}
		SleepingBagDeployment value = deployment.get();
		if (!value.backpack().equals(GlobalPos.of(level.dimension(), backpackPos))) {
			message(player, Message.PHYSICAL_BACKPACK_REQUIRED);
			return false;
		}
		if (isOccupied(level, value)) {
			message(player, Message.OCCUPIED);
			return false;
		}
		if (!mayPack(player, value, Optional.empty())) {
			return false;
		}
		removeDeployment(level, value, false);
		return true;
	}

	private static boolean mayPack(Player player, SleepingBagDeployment deployment, Optional<BlockPos> alreadyChecked) {
		Level level = player.level();
		if (!deployment.backpack().dimension().equals(level.dimension()) || !CHECKING_BREAKS.add(deployment.id())) {
			return false;
		}
		boolean allowed = true;
		for (BlockPos pos : List.of(deployment.backpack().pos(), deployment.head(), deployment.foot())) {
			if (!mayBreakDeploymentBlock(level, player, pos, alreadyChecked)) {
				allowed = false;
				break;
			}
		}
		CHECKING_BREAKS.remove(deployment.id());
		if (!allowed) {
			message(player, Message.PROTECTED);
		}
		return allowed;
	}

	private static boolean mayBreakDeploymentBlock(Level level, Player player, BlockPos pos, Optional<BlockPos> alreadyChecked) {
		if (!level.hasChunkAt(pos) || !WorldHelper.playerMayInteract(player, pos) || player instanceof ServerPlayer serverPlayer
				&& serverPlayer.blockActionRestricted(level, pos, serverPlayer.gameMode.getGameModeForPlayer())) {
			return false;
		}
		return alreadyChecked.filter(pos::equals).isPresent()
				|| !NeoForge.EVENT_BUS.post(new BreakBlockEvent(level, pos, level.getBlockState(pos), player)).isCanceled();
	}

	public static void forcePack(Level level, BlockPos backpackPos) {
		if (!level.isClientSide() && level.getBlockEntity(backpackPos) instanceof BackpackBlockEntity backpack) {
			getUpgrade(backpack.getStorageWrapper()).flatMap(SleepingUpgradeWrapper::getDeployment)
					.filter(value -> value.backpack().equals(GlobalPos.of(level.dimension(), backpackPos)))
					.ifPresent(value -> removeDeployment(level, value, true));
		}
	}

	public static void removeDeployment(Level level, SleepingBagDeployment deployment, boolean force) {
		if (level.isClientSide() || !deployment.isValid() || !deployment.backpack().dimension().equals(level.dimension()) || !REMOVING.add(deployment.id())) {
			return;
		}
		if (force && level.hasChunkAt(deployment.head()) && level.getBlockEntity(deployment.head()) instanceof SleepingBagBlockEntity head
				&& head.getDeployment().filter(deployment::equals).isPresent()) {
			wakeSafely(level, deployment);
		}
		BlockPos backpackPos = deployment.backpack().pos();
		if (level.hasChunkAt(backpackPos) && level.getBlockEntity(backpackPos) instanceof BackpackBlockEntity backpack) {
			getUpgrade(backpack.getStorageWrapper()).filter(value -> value.getDeployment().filter(deployment::equals).isPresent())
					.ifPresent(value -> value.setDeployment(Optional.empty()));
			backpack.refreshRenderState();
		}
		for (BlockPos pos : List.of(deployment.head(), deployment.foot())) {
			if (level.hasChunkAt(pos) && level.getBlockEntity(pos) instanceof SleepingBagBlockEntity bag
					&& bag.getDeployment().filter(deployment::equals).isPresent()) {
				level.removeBlock(pos, false);
			}
		}
		if (level instanceof ServerLevel serverLevel) {
			waitForMissingChunks(serverLevel, deployment, PendingDeploymentAction.TEARDOWN);
		}
		REMOVING.remove(deployment.id());
	}

	private static void wakeSafely(Level level, SleepingBagDeployment deployment) {
		for (LivingEntity sleeper : sleepers(level, deployment.head())) {
			// onRemove can run after the head's state has changed. Resolve the exit before clearing the remaining half.
			Optional<Vec3> exit = BedBlock.findStandUpPosition(sleeper.getType(), level, deployment.head(), deployment.facing(), sleeper.getYRot())
					.filter(position -> isSafeStandingPosition(level, sleeper, position));
			sleeper.stopSleeping();
			if (exit.isEmpty() && !isSafeStandingPosition(level, sleeper, sleeper.position())) {
				exit = findNearbyWakeExit(level, sleeper, deployment.head());
			}
			exit.ifPresent(position -> sleeper.teleportTo(position.x, position.y, position.z));
		}
	}

	private static Optional<Vec3> findNearbyWakeExit(Level level, LivingEntity sleeper, BlockPos head) {
		for (BlockPos candidate : BlockPos.withinBoxByManhattanDistance(head, 4, 4, 4)) {
			if (level.isOutsideBuildHeight(candidate) || !level.hasChunkAt(candidate)) {
				continue;
			}
			Optional<Vec3> exit = findSafeWakeExitAt(level, sleeper, candidate);
			if (exit.isPresent()) {
				return exit;
			}
		}
		// If the sleeping bag was sealed underground, try the surface of an already-loaded column.
		for (BlockPos column : BlockPos.withinBoxByManhattanDistance(head, 4, 0, 4)) {
			if (!level.hasChunkAt(column)) {
				continue;
			}
			BlockPos surface = level.getHeightmapPos(Heightmap.Types.MOTION_BLOCKING_NO_LEAVES, column);
			if (level.isOutsideBuildHeight(surface)) {
				continue;
			}
			Optional<Vec3> exit = findSafeWakeExitAt(level, sleeper, surface);
			if (exit.isPresent()) {
				return exit;
			}
		}
		return Optional.empty();
	}

	private static Optional<Vec3> findSafeWakeExitAt(Level level, LivingEntity sleeper, BlockPos pos) {
		Vec3 exit = DismountHelper.findSafeDismountLocation(sleeper.getType(), level, pos, true);
		return exit != null && isSafeStandingPosition(level, sleeper, exit) ? Optional.of(exit) : Optional.empty();
	}

	private static boolean isSafeStandingPosition(Level level, LivingEntity sleeper, Vec3 position) {
		AABB box = sleeper.getDimensions(Pose.STANDING).makeBoundingBox(position);
		return box.minY >= level.getMinY() && box.maxY <= level.getMaxY() + 1.0
				&& level.hasChunksAt(BlockPos.containing(box.minX, box.minY, box.minZ), BlockPos.containing(box.maxX, box.maxY, box.maxZ))
				&& level.getWorldBorder().isWithinBounds(box) && level.noCollision(sleeper, box);
	}

	public static void onBackpackLoad(ServerLevel level, BackpackBlockEntity backpack) {
		BlockPos pos = backpack.getBlockPos();
		getUpgrade(backpack.getStorageWrapper()).flatMap(SleepingUpgradeWrapper::getDeployment)
				.filter(value -> value.backpack().equals(GlobalPos.of(level.dimension(), pos))).ifPresent(value -> afterCurrentTask(level, () -> {
					if (level.hasChunkAt(pos) && level.getBlockEntity(pos) == backpack && hasMatchingBackpack(level, value)) {
						reconcileDeployment(level, value);
					}
				}));
	}

	private static void onChunkLoad(ChunkEvent.Load event) {
		if (event.getLevel() instanceof ServerLevel level) {
			ChunkPos chunk = event.getChunk().getPos();
			if (PENDING_DEPLOYMENTS.getOrDefault(level, Map.of()).containsKey(chunk)) {
				afterCurrentTask(level, () -> reconcileLoadedChunk(level, chunk));
			}
		}
	}

	private static void onLevelUnload(LevelEvent.Unload event) {
		if (event.getLevel() instanceof ServerLevel level) {
			PENDING_DEPLOYMENTS.remove(level);
		}
	}

	static void reconcileLoadedChunk(ServerLevel level, ChunkPos chunk) {
		Map<ChunkPos, Map<SleepingBagDeployment, PendingDeploymentAction>> pending = PENDING_DEPLOYMENTS.get(level);
		if (pending == null || !level.hasChunk(chunk.x(), chunk.z())) {
			return;
		}
		Map<SleepingBagDeployment, PendingDeploymentAction> ready = pending.remove(chunk);
		if (pending.isEmpty()) {
			PENDING_DEPLOYMENTS.remove(level);
		}
		if (ready != null) {
			ready.forEach((deployment, action) -> {
				if (action == PendingDeploymentAction.TEARDOWN) {
					removeDeployment(level, deployment, true);
				} else {
					reconcileDeployment(level, deployment);
				}
			});
		}
	}

	private static void reconcileDeployment(ServerLevel level, SleepingBagDeployment deployment) {
		BlockPos owner = deployment.backpack().pos();
		if (level.hasChunkAt(owner) && !hasMatchingBackpack(level, deployment) || missingHalf(level, deployment.head(), deployment)
				|| missingHalf(level, deployment.foot(), deployment)) {
			removeDeployment(level, deployment, true);
		} else {
			waitForMissingChunks(level, deployment, PendingDeploymentAction.CHECK);
		}
	}

	private static void waitForMissingChunks(ServerLevel level, SleepingBagDeployment deployment, PendingDeploymentAction action) {
		for (BlockPos pos : List.of(deployment.backpack().pos(), deployment.head(), deployment.foot())) {
			if (!level.hasChunkAt(pos)) {
				PENDING_DEPLOYMENTS.computeIfAbsent(level, key -> new HashMap<>()).computeIfAbsent(ChunkPos.containing(pos), key -> new HashMap<>())
						.merge(deployment, action, (previous, next) -> previous == PendingDeploymentAction.TEARDOWN ? previous : next);
			}
		}
	}

	private static boolean missingHalf(Level level, BlockPos pos, SleepingBagDeployment deployment) {
		return level.hasChunkAt(pos) && deploymentAtHalf(level, pos, level.getBlockState(pos)).filter(deployment::equals).isEmpty();
	}

	static void checkSupport(Level level, BlockPos pos) {
		if (!level.getBlockState(pos.below()).isFaceSturdy(level, pos.below(), Direction.UP)) {
			deploymentAt(level, pos).ifPresent(value -> removeDeployment(level, value, true));
		}
	}

	static void reconcileBag(ServerLevel level, BlockPos pos) {
		if (!(level.getBlockEntity(pos) instanceof SleepingBagBlockEntity bag)) {
			return;
		}
		deploymentAt(level, pos).ifPresentOrElse(value -> {
			checkSupport(level, pos);
			if (level.getBlockEntity(pos) == bag) {
				// A logout or server restart must not leave the attachment permanently occupied.
				if (bag.consumeLoadCheck() && pos.equals(value.head()) && bag.getBlockState().getValue(BedBlock.OCCUPIED) && sleepers(level, pos).isEmpty()) {
					level.setBlock(pos, bag.getBlockState().setValue(BedBlock.OCCUPIED, false), Block.UPDATE_ALL);
				}
				reconcileDeployment(level, value);
			}
		}, () -> level.removeBlock(pos, false));
	}

	public static boolean isSimpleTerrain(Level level, BlockPos pos) {
		BlockState state = level.getBlockState(pos);
		if (Config.SERVER.noInteractionBlocks.isBlockInteractionDisallowed(state.getBlock()) || state.hasBlockEntity()
				|| state.getMenuProvider(level, pos) != null || !(state.getBlock().getClass() == Block.class || state.getBlock() instanceof GrassBlock)) {
			return false;
		}
		if (level.getCapability(Capabilities.Item.BLOCK, pos, null) != null) {
			return false;
		}
		for (Direction side : Direction.values()) {
			if (level.getCapability(Capabilities.Item.BLOCK, pos, side) != null) {
				return false;
			}
		}
		return true;
	}

	public enum Message {
		OCCUPIED("occupied"), UNSAFE_DIMENSION("unsafe_dimension"), UNSAFE_SPACE("unsafe_space"), LOOK_AT_GROUND("look_at_ground"), PHYSICAL_BACKPACK_REQUIRED(
				"physical_backpack_required"), PRIMARY_BACKPACK_REQUIRED("primary_backpack_required"), NO_SPACE("no_space"), PROTECTED("protected");

		private final String statusKey;

		Message(String keySuffix) {
			statusKey = "sleeping_bag_" + keySuffix;
		}
	}

	record Layout(BlockPos foot, BlockPos head, Direction facing) {
	}

	private record CarriedPlacement(ItemStack stack, BackpackItem item, BlockState state, BackpackPickupSlot source) {
	}

	private record SleepAttempt(Player player, GlobalPos head) {
	}

	private enum PendingDeploymentAction {
		CHECK, TEARDOWN
	}
}
