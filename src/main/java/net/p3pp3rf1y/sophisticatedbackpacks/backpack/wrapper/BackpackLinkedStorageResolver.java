package net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper;

import net.minecraft.nbt.CompoundTag;
import net.minecraft.server.MinecraftServer;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.level.Level;
import net.neoforged.fml.util.thread.SidedThreadGroups;
import net.neoforged.neoforge.server.ServerLifecycleHooks;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ClientLinkedStorageContents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageContents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageVirtualHost;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointData;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointStackState;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageGroupManager;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageGroupsSavedData;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageHostDescriptor;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageStackLifecycle;

import java.util.Optional;
import java.util.UUID;

public final class BackpackLinkedStorageResolver {
	private BackpackLinkedStorageResolver() {
	}

	public static Optional<IBackpackWrapper> resolve(Level level, ItemStack stack) {
		if (LinkedStorageStackLifecycle.classifyEndpoint(stack) != LinkedStorageEndpointStackState.ENDPOINT) {
			return Optional.empty();
		}
		LinkedStorageEndpointData endpoint = stack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
		if (!(level instanceof ServerLevel serverLevel)) {
			Optional<ILinkedStorageContents> contents = ClientLinkedStorageContents.getContents(endpoint.groupId());
			return contents.flatMap(clientContents -> resolveClient(endpoint.groupId(), stack, clientContents));
		}
		return resolveStorageHost(serverLevel, stack, false, true).map(host -> {
			LinkedStorageGroupManager manager = LinkedStorageGroupsSavedData.get(serverLevel).manager();
			LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(stack), host);
			facade.setGroupChangeSubscription(manager.subscribeToGroupChanges(endpoint.groupId(), facade::onCanonicalContentsChanged));
			return facade;
		});
	}

	public static Optional<IBackpackWrapper> resolvePreview(ItemStack stack) {
		LinkedStorageEndpointData endpoint = stack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
		return endpoint == null
				? Optional.empty()
				: ClientLinkedStorageContents.resolvePreviewHost(endpoint.groupId())
						.map(host -> new LinkedStorageBackpackWrapper(BackpackWrapper.createDetachedWrapper(stack), host));
	}

	private static Optional<IBackpackWrapper> resolveClient(UUID groupId, ItemStack stack, ILinkedStorageContents contents) {
		Optional<CompoundTag> descriptor = ClientLinkedStorageContents.getHostDescriptor(groupId);
		BackpackWrapper physicalWrapper = new BackpackWrapper(stack);
		if (descriptor.filter(tag -> !tag.isEmpty()).isPresent()) {
			CompoundTag hostDescriptor = descriptor.orElseThrow();
			if (hostDescriptor.getString(LinkedStorageHostDescriptor.FACTORY_ID_TAG).filter(BackpackLinkedStorageHostWrapper.FACTORY_ID.toString()::equals)
					.isPresent()
					&& hostDescriptor.getCompound(LinkedStorageHostDescriptor.VIRTUAL_CARRIER_TAG)
							.filter(BackpackLinkedStorageHostWrapper::isValidClientCarrier).isEmpty()) {
				return Optional.empty();
			}
			return ClientLinkedStorageContents.resolveHost(groupId, contents).map(host -> new LinkedStorageBackpackWrapper(physicalWrapper, host));
		}
		ItemStack virtualCarrier = stack.copy();
		LinkedStorageStackLifecycle.clear(virtualCarrier);
		virtualCarrier.remove(ModCoreDataComponents.STORAGE_UUID);
		ClientLinkedStorageContents.getInventorySlots(groupId)
				.ifPresent(inventorySlots -> virtualCarrier.set(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, inventorySlots));
		ClientLinkedStorageContents.getUpgradeSlots(groupId)
				.ifPresent(upgradeSlots -> virtualCarrier.set(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS, upgradeSlots));
		ClientLinkedStorageContents.getColumnsTaken(groupId).ifPresent(columnsTaken -> virtualCarrier.set(ModDataComponents.COLUMNS_TAKEN, columnsTaken));
		return Optional.of(new LinkedStorageBackpackWrapper(physicalWrapper, new BackpackLinkedStorageHostWrapper(contents, virtualCarrier)));
	}

	public static IBackpackWrapper resolveOrCreate(Level level, ItemStack stack) {
		return resolve(level, stack).orElseGet(() -> {
			if (!level.isClientSide() && LinkedStorageStackLifecycle.classifyEndpoint(stack) == LinkedStorageEndpointStackState.ENDPOINT) {
				throw new IllegalStateException("Failed to resolve linked backpack endpoint");
			}
			return BackpackWrapper.fromStack(stack);
		});
	}

	public static Optional<IBackpackWrapper> resolveServerCanonicalHost(ItemStack stack) {
		if (Thread.currentThread().getThreadGroup() != SidedThreadGroups.SERVER) {
			return Optional.empty();
		}
		MinecraftServer server = ServerLifecycleHooks.getCurrentServer();
		if (server == null) {
			return Optional.empty();
		}
		ServerLevel overworld = server.getLevel(Level.OVERWORLD);
		return overworld == null ? Optional.empty() : resolveCanonicalHost(overworld, stack);
	}

	public static Optional<IBackpackWrapper> resolveCanonicalHost(ServerLevel level, ItemStack stack) {
		return resolveStorageHost(level, stack, false, false).map(host -> asBackpackWrapper(stack, host));
	}

	public static Optional<IBackpackWrapper> resolvePrimaryCanonicalHost(ServerLevel level, ItemStack stack) {
		return resolveStorageHost(level, stack, true, false).filter(IBackpackWrapper.class::isInstance).map(IBackpackWrapper.class::cast);
	}

	public static IBackpackWrapper resolveForGlobalUpgradeProcessing(Level level, ItemStack stack) {
		if (LinkedStorageStackLifecycle.classifyEndpoint(stack) == LinkedStorageEndpointStackState.ENDPOINT && level instanceof ServerLevel serverLevel) {
			LinkedStorageEndpointData endpoint = stack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
			LinkedStorageGroupManager manager = LinkedStorageGroupsSavedData.get(serverLevel).manager();
			if (!manager.isEndpointMember(endpoint.groupId(), endpoint.endpointId())) {
				throw new IllegalStateException("Linked backpack endpoint is not registered in its group");
			}
			if (!manager.isPrimaryEndpoint(endpoint.groupId(), endpoint.endpointId())) {
				return IBackpackWrapper.Noop.INSTANCE;
			}
			return resolvePrimaryCanonicalHost(serverLevel, stack)
					.orElseThrow(() -> new IllegalStateException("Failed to resolve linked backpack primary endpoint"));
		}
		return BackpackWrapper.fromStack(stack);
	}

	public static boolean synchronizeRenderProjection(ServerLevel level, ItemStack stack) {
		if (LinkedStorageStackLifecycle.classifyEndpoint(stack) != LinkedStorageEndpointStackState.ENDPOINT) {
			return false;
		}
		LinkedStorageEndpointData endpoint = stack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
		LinkedStorageGroupManager manager = LinkedStorageGroupsSavedData.get(level).manager();
		long renderRevision = manager.getRenderRevision(endpoint.groupId());
		if (stack.getOrDefault(ModCoreDataComponents.LINKED_STORAGE_RENDER_REVISION, -1L) == renderRevision) {
			return false;
		}
		return manager.resolveVirtualHost(endpoint, false).filter(IStorageWrapper.class::isInstance).map(IStorageWrapper.class::cast).map(host -> {
			stack.set(ModCoreDataComponents.RENDER_DATA, host.getRenderDataHandler().getData().copy());
			stack.set(ModCoreDataComponents.LINKED_STORAGE_RENDER_REVISION, renderRevision);
			return true;
		}).orElseThrow(() -> new IllegalStateException("Failed to resolve linked backpack render host"));
	}

	private static Optional<IStorageWrapper> resolveStorageHost(ServerLevel level, ItemStack stack, boolean requirePrimary,
			boolean synchronizePhysicalEndpoint) {
		if (LinkedStorageStackLifecycle.classifyEndpoint(stack) != LinkedStorageEndpointStackState.ENDPOINT) {
			return Optional.empty();
		}
		LinkedStorageEndpointData endpoint = stack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
		LinkedStorageGroupManager manager = LinkedStorageGroupsSavedData.get(level).manager();
		if (!manager.isEndpointMember(endpoint.groupId(), endpoint.endpointId())) {
			throw new IllegalStateException("Linked backpack endpoint is not registered in its group");
		}
		if (requirePrimary && !manager.isPrimaryEndpoint(endpoint.groupId(), endpoint.endpointId())) {
			return Optional.empty();
		}
		ILinkedStorageVirtualHost virtualHost = manager.resolveVirtualHost(endpoint.groupId())
				.orElseThrow(() -> new IllegalStateException("Failed to resolve linked backpack host for group " + endpoint.groupId()));
		if (!(virtualHost instanceof IStorageWrapper storageHost)) {
			throw new IllegalStateException("Linked storage group " + endpoint.groupId() + " does not have a storage host");
		}
		if (synchronizePhysicalEndpoint) {
			BackpackLinkedStorageEndpointAdapter.synchronizeEndpointProfile(level, stack);
			BackpackLinkedStorageEndpointAdapter.synchronizePrimaryCarrier(level, stack);
		}
		return Optional.of(storageHost);
	}

	private static IBackpackWrapper asBackpackWrapper(ItemStack stack, IStorageWrapper host) {
		return host instanceof IBackpackWrapper backpackHost ? backpackHost : new LinkedStorageBackpackWrapper(new BackpackWrapper(stack), host);
	}
}
