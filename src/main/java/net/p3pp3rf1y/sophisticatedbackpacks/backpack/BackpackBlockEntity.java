package net.p3pp3rf1y.sophisticatedbackpacks.backpack;

import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.HolderLookup;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.NbtOps;
import net.minecraft.network.Connection;
import net.minecraft.network.protocol.game.ClientboundBlockEntityDataPacket;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.block.entity.BlockEntity;
import net.minecraft.world.level.block.entity.ContainerOpenersCounter;
import net.minecraft.world.level.block.state.BlockState;
import net.neoforged.neoforge.energy.IEnergyStorage;
import net.neoforged.neoforge.fluids.capability.IFluidHandler;
import net.neoforged.neoforge.fluids.capability.templates.EmptyFluidHandler;
import net.neoforged.neoforge.items.IItemHandler;
import net.neoforged.neoforge.items.wrapper.EmptyItemHandler;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackLinkedStorageEndpointAdapter;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackLinkedStorageResolver;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.EmptyEnergyStorage;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.IBackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.LinkedStorageBackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.LinkedStorageJukeboxPlaybackAnchors;
import net.p3pp3rf1y.sophisticatedbackpacks.common.gui.BackpackContainer;
import net.p3pp3rf1y.sophisticatedbackpacks.common.gui.BackpackContext;
import net.p3pp3rf1y.sophisticatedbackpacks.common.gui.IContextAwareContainer;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagService;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.controller.ControllerBlockEntityBase;
import net.p3pp3rf1y.sophisticatedcore.controller.ControllerStorageKey;
import net.p3pp3rf1y.sophisticatedcore.controller.IControllableStorage;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.inventory.CachedFailedInsertInventoryHandler;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageBlockEndpoint;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageEndpointAdapter;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointData;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointStackState;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageHostDescriptor;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageStackLifecycle;
import net.p3pp3rf1y.sophisticatedcore.renderdata.RenderInfo;
import net.p3pp3rf1y.sophisticatedcore.upgrades.ITickableUpgrade;
import net.p3pp3rf1y.sophisticatedcore.util.LegacyItemStackMigration;
import net.p3pp3rf1y.sophisticatedcore.util.WorldHelper;

import javax.annotation.Nullable;

import java.util.Objects;
import java.util.Optional;

import static net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackBlock.*;
import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks.BACKPACK_TILE_TYPE;

public class BackpackBlockEntity extends BlockEntity implements IControllableStorage, ILinkedStorageBlockEndpoint {
	public static final String BACKPACK_DATA_TAG = "backpackData";
	private static final String PICKUP_RETURN_SLOT_TAG = "pickupReturnSlot";
	private static final BackpackLinkedStorageEndpointAdapter STACK_ENDPOINT_ADAPTER = new BackpackLinkedStorageEndpointAdapter();
	private static final ILinkedStorageEndpointAdapter<ILinkedStorageBlockEndpoint> BLOCK_ENDPOINT_ADAPTER = new ILinkedStorageEndpointAdapter<>() {
		@Override
		public ResourceLocation factoryId() {
			return STACK_ENDPOINT_ADAPTER.factoryId();
		}

		@Override
		public ILinkedStorageEndpointAdapter.Compatibility getCompatibility(ServerLevel level, ILinkedStorageBlockEndpoint endpoint,
				LinkedStorageHostDescriptor hostDescriptor) {
			return STACK_ENDPOINT_ADAPTER.getCompatibility(level, ((BackpackBlockEntity) endpoint).backpackWrapper.getBackpack(), hostDescriptor);
		}

		@Override
		public LinkedStorageHostDescriptor createHostDescriptor(ServerLevel level, ILinkedStorageBlockEndpoint endpoint) {
			return STACK_ENDPOINT_ADAPTER.createHostDescriptor(level, ((BackpackBlockEntity) endpoint).backpackWrapper.getBackpack());
		}

		@Override
		public CompoundTag copyCanonicalContents(ServerLevel level, ILinkedStorageBlockEndpoint endpoint) {
			return STACK_ENDPOINT_ADAPTER.copyCanonicalContents(level, ((BackpackBlockEntity) endpoint).backpackWrapper.getBackpack());
		}

		@Override
		public void bindEndpoint(ServerLevel level, ILinkedStorageBlockEndpoint endpoint, LinkedStorageEndpointData endpointData) {
			STACK_ENDPOINT_ADAPTER.bindEndpoint(level, ((BackpackBlockEntity) endpoint).backpackWrapper.getBackpack(), endpointData);
		}

		@Override
		public void onEndpointLinked(ServerLevel level, ILinkedStorageBlockEndpoint endpoint) {
			((BackpackBlockEntity) endpoint).onLinkedStorageEndpointLinked();
		}
	};
	@Nullable
	private BlockPos controllerPos = null;
	private IBackpackWrapper backpackWrapper = IBackpackWrapper.Noop.INSTANCE;
	@Nullable
	private ItemStack pendingLoadedBackpack;
	@Nullable
	private BackpackPickupSlot pickupReturnSlot;
	private boolean updateBlockRender = true;

	private boolean chunkBeingUnloaded = false;

	@Nullable
	private IItemHandler externalItemHandler;
	@Nullable
	private IFluidHandler externalFluidHandler;
	@Nullable
	private IEnergyStorage externalEnergyStorage;
	private boolean triedUnpackingLoot = false;
	private final ContainerOpenersCounter openersCounter = new ContainerOpenersCounter() {
		@Override
		protected void onOpen(Level level, BlockPos pos, BlockState state) {
			setOpenBlockState(state, true);
		}

		@Override
		protected void onClose(Level level, BlockPos pos, BlockState state) {
			setOpenBlockState(state, false);
		}

		@Override
		protected void openerCountChanged(Level level, BlockPos pos, BlockState state, int count, int openCount) {
			// noop
		}

		@Override
		protected boolean isOwnContainer(Player player) {
			return player.containerMenu instanceof BackpackContainer backpackContainer
					&& backpackContainer.getBlockPosition().map(worldPosition::equals).orElse(false);
		}
	};

	public BackpackBlockEntity(BlockPos pos, BlockState state) {
		super(BACKPACK_TILE_TYPE.get(), pos, state);
	}

	public void setPickupReturnSlot(BackpackPickupSlot pickupSlot) {
		pickupReturnSlot = pickupSlot;
		setChanged();
	}

	boolean tryReturnBackpackToPickupSlot(Player player, ItemStack backpack) {
		return pickupReturnSlot != null && pickupReturnSlot.tryRestore(player, backpack);
	}

	public void setBackpack(ItemStack backpack) {
		if (level instanceof ServerLevel serverLevel) {
			LinkedStorageJukeboxPlaybackAnchors.removeBlockAnchor(serverLevel, worldPosition, backpackWrapper.getBackpack());
		}
		if (!isCurrentWrapperOpen()) {
			closeLinkedStorageSubscription();
		}
		backpackWrapper = level == null
				? BackpackWrapper.fromStack(backpack)
				: level.isClientSide ? new BackpackWrapper(backpack) : BackpackLinkedStorageResolver.resolveOrCreate(level, backpack);
		pendingLoadedBackpack = null;
		backpackWrapper.setContentsChangeHandler(() -> {
			setChanged();
			WorldHelper.notifyBlockUpdate(this);
		});
		backpackWrapper.setInventorySlotChangeHandler(this::setChanged);
		backpackWrapper.setUpgradeCachesInvalidatedHandler(this::invalidateHandlers);
		if (backpackWrapper instanceof LinkedStorageBackpackWrapper linkedStorageBackpackWrapper) {
			linkedStorageBackpackWrapper.setCanonicalContentsChangedHandler(this::refreshLinkedRenderState);
		}
		backpackWrapper.getRenderInfo().setRenderUpdateChangeListener(renderInfo -> {
			updateBlockRender = true;
			WorldHelper.notifyBlockUpdate(this);
		});
		if (level != null && !level.isClientSide()) {
			backpackWrapper.onInit(level);
			LinkedStorageJukeboxPlaybackAnchors.refreshBlockAnchor((ServerLevel) level, worldPosition, backpackWrapper.getBackpack());
			if (backpackWrapper instanceof LinkedStorageBackpackWrapper linkedStorageBackpackWrapper) {
				linkedStorageBackpackWrapper.refreshPhysicalProjection();
				refreshLinkedRenderState();
			}
		}
	}

	@Override
	@Nullable
	public LinkedStorageEndpointData getLinkedStorageEndpointData() {
		return backpackWrapper.getBackpack().get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
	}

	@Override
	public ILinkedStorageEndpointAdapter<ILinkedStorageBlockEndpoint> getLinkedStorageBlockEndpointAdapter() {
		return BLOCK_ENDPOINT_ADAPTER;
	}

	private void onLinkedStorageEndpointLinked() {
		closeMenusForThisBlock();
		setBackpack(backpackWrapper.getBackpack());
		reregisterWithController();
		refreshRenderState();
	}

	private void closeMenusForThisBlock() {
		if (!(level instanceof ServerLevel serverLevel)) {
			return;
		}
		for (ServerPlayer player : serverLevel.getServer().getPlayerList().getPlayers()) {
			if (player.serverLevel() == serverLevel && player.containerMenu instanceof IContextAwareContainer contextAwareContainer
					&& contextAwareContainer.getBackpackContext() instanceof BackpackContext.Block context
					&& context.getBackpackPosition(player).equals(worldPosition)) {
				player.closeContainer();
			}
		}
	}

	private void refreshLinkedRenderState() {
		// Facade projection deserializes directly into the physical carrier, so it does not trigger that carrier's render listener.
		updateBlockRender = true;
		setChanged();
		if (level != null && !level.isClientSide()) {
			refreshRenderState();
		}
		WorldHelper.notifyBlockUpdate(this);
	}

	private void closeLinkedStorageSubscription() {
		if (backpackWrapper instanceof LinkedStorageBackpackWrapper linkedStorageBackpackWrapper) {
			linkedStorageBackpackWrapper.close();
		}
	}

	private boolean isCurrentWrapperOpen() {
		if (!(level instanceof ServerLevel serverLevel)) {
			return false;
		}
		return serverLevel.getServer().getPlayerList().getPlayers().stream()
				.anyMatch(player -> player.serverLevel() == serverLevel && player.containerMenu instanceof BackpackContainer backpackContainer
						&& backpackContainer.getBlockPosition().filter(worldPosition::equals).isPresent()
						&& backpackContainer.getStorageWrapper() == backpackWrapper);
	}

	@Override
	public void loadAdditional(CompoundTag tag, HolderLookup.Provider registries) {
		super.loadAdditional(tag, registries);
		// Defer linked-storage resolution until onLoad, after LevelChunk assigns the level and its SavedData is available.
		pendingLoadedBackpack = getBackpackFromNbt(tag, registries);
		pickupReturnSlot = tag.contains(PICKUP_RETURN_SLOT_TAG)
				? BackpackPickupSlot.CODEC.parse(NbtOps.INSTANCE, tag.getCompound(PICKUP_RETURN_SLOT_TAG)).result().orElse(null)
				: null;
		loadControllerPos(tag);

		if (level != null && !level.isClientSide()) {
			removeControllerPos();
			tryToAddToController();
		}

		WorldHelper.notifyBlockUpdate(this);
	}

	@Override
	public void onLoad() {
		super.onLoad();
		if (pendingLoadedBackpack != null) {
			setBackpack(pendingLoadedBackpack);
		} else if (level != null && backpackWrapper != IBackpackWrapper.Noop.INSTANCE && backpackWrapper.getBackpack().getItem() instanceof BackpackItem) {
			setBackpack(backpackWrapper.getBackpack());
		}
		if (level != null && level.isClientSide) {
			WorldHelper.notifyBlockUpdate(this);
		} else if (level != null && getBlockState().getValue(SLEEPING_BAG) != SleepingBagService.hasRolledBag(backpackWrapper.getRenderInfo())) {
			// Older saves have no attachment flag; derive it from the loaded upgrade render data.
			refreshRenderState();
		}
		registerWithControllerOnLoad();
		if (level instanceof ServerLevel serverLevel) {
			SleepingBagService.onBackpackLoad(serverLevel, this);
		}
	}

	private void setBackpackFromNbt(CompoundTag nbt, HolderLookup.Provider registries) {
		setBackpack(getBackpackFromNbt(nbt, registries));
	}

	private ItemStack getBackpackFromNbt(CompoundTag nbt, HolderLookup.Provider registries) {
		return ItemStack.parseOptional(registries, LegacyItemStackMigration.normalizeItemStack(nbt.getCompound(BACKPACK_DATA_TAG)));
	}

	@Override
	protected void saveAdditional(CompoundTag tag, HolderLookup.Provider registries) {
		super.saveAdditional(tag, registries);
		writeBackpack(tag, registries);
		saveControllerPos(tag);
		if (pickupReturnSlot != null) {
			BackpackPickupSlot.CODEC.encodeStart(NbtOps.INSTANCE, pickupReturnSlot).result().ifPresent(value -> tag.put(PICKUP_RETURN_SLOT_TAG, value));
		}
	}

	private void writeBackpack(CompoundTag ret, HolderLookup.Provider registries) {
		ItemStack backpackCopy = (pendingLoadedBackpack == null ? backpackWrapper.getBackpack() : pendingLoadedBackpack).copy();
		ret.put(BACKPACK_DATA_TAG, backpackCopy.save(registries));
	}

	@Override
	public CompoundTag getUpdateTag(HolderLookup.Provider registries) {
		CompoundTag ret = super.getUpdateTag(registries);
		writeBackpack(ret, registries);
		saveControllerPos(ret);
		ret.putBoolean("updateBlockRender", updateBlockRender);
		updateBlockRender = false;
		return ret;
	}

	@Nullable
	@Override
	public ClientboundBlockEntityDataPacket getUpdatePacket() {
		return ClientboundBlockEntityDataPacket.create(this);
	}

	@Override
	public void onDataPacket(Connection net, ClientboundBlockEntityDataPacket pkt, HolderLookup.Provider registries) {
		CompoundTag tag = pkt.getTag();
		if (tag == null) {
			return;
		}

		setBackpackFromNbt(tag, registries);
		if (tag.getBoolean("updateBlockRender")) {
			WorldHelper.notifyBlockUpdate(this);
		}
	}

	public IBackpackWrapper getBackpackWrapper() {
		return backpackWrapper;
	}

	public int getMainColor() {
		return pendingLoadedBackpack == null ? backpackWrapper.getMainColor() : BackpackItem.getMainColor(pendingLoadedBackpack);
	}

	public int getAccentColor() {
		return pendingLoadedBackpack == null ? backpackWrapper.getAccentColor() : BackpackItem.getAccentColor(pendingLoadedBackpack);
	}

	private void invalidateHandlers() {
		invalidateCapabilities();
		externalItemHandler = null;
		externalFluidHandler = null;
		externalEnergyStorage = null;
		onInventoryInputOutputHandlerRefresh();
	}

	private boolean isBlockConnectionDisallowed(@Nullable Direction direction) {
		return direction != null && level != null
				&& Config.SERVER.noConnectionBlocks.isBlockConnectionDisallowed(level.getBlockState(getBlockPos().relative(direction)).getBlock());
	}

	@Nullable
	public IItemHandler getExternalItemHandler(@Nullable Direction direction) {
		if (isBlockConnectionDisallowed(direction)) {
			return null;
		}
		if (externalItemHandler == null) {
			if (!(getBackpackWrapper().getBackpack().getItem() instanceof BackpackItem)) {
				return EmptyItemHandler.INSTANCE;
			}
			externalItemHandler = new CachedFailedInsertInventoryHandler<>(() -> {
				IBackpackWrapper backpackWrapper = getBackpackWrapper();
				if (!triedUnpackingLoot && level != null && !level.isClientSide()) {
					if (backpackWrapper.supportsBackpackContents()) {
						backpackWrapper.fillWithLootAndExtraItems(level, getBlockPos());
					}
					triedUnpackingLoot = true;
				}
				return backpackWrapper.getInventoryForInputOutput();
			}, () -> level != null ? level.getGameTime() : 0);
		}
		return externalItemHandler;
	}

	@Nullable
	public IFluidHandler getExternalFluidHandler(@Nullable Direction direction) {
		if (isBlockConnectionDisallowed(direction)) {
			return null;
		}
		if (externalFluidHandler == null) {
			externalFluidHandler = getBackpackWrapper().getFluidHandler().map(IFluidHandler.class::cast).orElse(EmptyFluidHandler.INSTANCE);
		}
		return externalFluidHandler;
	}

	@Nullable
	public IEnergyStorage getExternalEnergyStorage(@Nullable Direction direction) {
		if (isBlockConnectionDisallowed(direction)) {
			return null;
		}
		if (externalEnergyStorage == null) {
			externalEnergyStorage = getBackpackWrapper().getEnergyStorage().map(IEnergyStorage.class::cast).orElse(EmptyEnergyStorage.INSTANCE);
		}
		return externalEnergyStorage;
	}

	public void refreshRenderState() {
		// Removal can clear upgrade render data while this block entity still exists.
		// Never restore its old block state over the replacement.
		if (level == null || !level.getBlockState(worldPosition).is(getBlockState().getBlock())) {
			return;
		}
		updateBlockRender = true;
		RenderInfo renderInfo = backpackWrapper.getRenderInfo();
		BlockState state = withTankAndBatteryState(getBlockState(), renderInfo).setValue(SLEEPING_BAG, SleepingBagService.hasRolledBag(renderInfo));
		Level l = Objects.requireNonNull(level);
		l.setBlockAndUpdate(worldPosition, state);
		l.updateNeighborsAt(worldPosition, state.getBlock());
		WorldHelper.notifyBlockUpdate(this);
	}

	private void setOpenBlockState(BlockState state, boolean open) {
		if (level == null || !state.hasProperty(OPEN) || state.getValue(OPEN) == open) {
			return;
		}

		level.setBlock(worldPosition, state.setValue(OPEN, open), 3);
	}

	public void startOpen(Player player) {
		if (level == null || level.isClientSide || remove || player.isSpectator()) {
			return;
		}

		openersCounter.incrementOpeners(player, level, getBlockPos(), getBlockState());
	}

	public void stopOpen(Player player) {
		if (level == null || level.isClientSide || remove || player.isSpectator()) {
			return;
		}

		openersCounter.decrementOpeners(player, level, getBlockPos(), getBlockState());
	}

	public void recheckOpen() {
		if (!remove && level != null) {
			openersCounter.recheckOpeners(level, getBlockPos(), getBlockState());
		}
	}

	public static void serverTick(Level level, BlockPos blockPos, BackpackBlockEntity backpackBlockEntity) {
		if (level.isClientSide) {
			return;
		}
		if (level instanceof ServerLevel serverLevel && LinkedStorageStackLifecycle
				.classifyEndpoint(backpackBlockEntity.backpackWrapper.getBackpack()) == LinkedStorageEndpointStackState.ENDPOINT) {
			BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(serverLevel, backpackBlockEntity.backpackWrapper.getBackpack())
					.ifPresent(backpackWrapper -> {
						backpackWrapper.getUpgradeHandler().getWrappersThatImplement(ITickableUpgrade.class)
								.forEach(upgrade -> upgrade.tick(null, level, blockPos));
					});
			return;
		}
		backpackBlockEntity.backpackWrapper.getUpgradeHandler().getWrappersThatImplement(ITickableUpgrade.class)
				.forEach(upgrade -> upgrade.tick(null, level, blockPos));
	}

	@Override
	public IStorageWrapper getStorageWrapper() {
		return backpackWrapper;
	}

	@Override
	public void setControllerPos(BlockPos controllerPos) {
		this.controllerPos = controllerPos;
		setChanged();
	}

	@Override
	public Optional<BlockPos> getControllerPos() {
		return Optional.ofNullable(controllerPos);
	}

	@Override
	public void removeControllerPos() {
		controllerPos = null;
	}

	@Override
	public BlockPos getStorageBlockPos() {
		return getBlockPos();
	}

	@Override
	public ControllerStorageKey getControllerStorageKey() {
		LinkedStorageEndpointData endpoint = getLinkedStorageEndpointData();
		return endpoint == null
				? IControllableStorage.super.getControllerStorageKey()
				: new ControllerStorageKey(getControlledStorageBlockPos(), endpoint.groupId());
	}

	@Override
	public Level getStorageBlockLevel() {
		return Objects.requireNonNull(getLevel());
	}

	@Override
	public boolean canConnectStorages() {
		return false;
	}

	@Override
	public void unregisterControllerListeners() {
		IControllableStorage.super.unregisterControllerListeners();
		backpackWrapper.unregisterOnSlotsChangeListener();
		backpackWrapper.unregisterOnInventoryHandlerRefreshListener();
	}

	@Override
	public void registerController(ControllerBlockEntityBase controllerBlockEntity) {
		IControllableStorage.super.registerController(controllerBlockEntity);
		if (level != null && !level.isClientSide) {
			backpackWrapper.registerOnSlotsChangeListener(this::changeSlots);
			backpackWrapper.registerOnInventoryHandlerRefreshListener(this::registerInventoryStackListeners);
		}
	}

	@Override
	public void onChunkUnloaded() {
		super.onChunkUnloaded();
		chunkBeingUnloaded = true;
		if (level instanceof ServerLevel serverLevel) {
			unloadFromController();
			LinkedStorageJukeboxPlaybackAnchors.removeBlockAnchor(serverLevel, worldPosition, backpackWrapper.getBackpack());
		}
		closeLinkedStorageSubscription();
	}

	@Override
	public void setRemoved() {
		if (!chunkBeingUnloaded && level != null) {
			removeFromController();
		}
		if (level instanceof ServerLevel serverLevel) {
			LinkedStorageJukeboxPlaybackAnchors.removeBlockAnchor(serverLevel, worldPosition, backpackWrapper.getBackpack());
		}
		closeLinkedStorageSubscription();
		super.setRemoved();
	}
}
