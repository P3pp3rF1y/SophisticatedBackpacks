package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.inception;

import net.minecraft.world.item.ItemStack;
import net.neoforged.neoforge.transfer.item.ItemResource;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackStorage;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.IBackpackWrapper;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.inventory.InventoryHandler;
import net.p3pp3rf1y.sophisticatedcore.inventory.StorageWrapperRepository;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ClientLinkedStorageContents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointData;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointStackState;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageStackLifecycle;

import java.util.*;
import java.util.function.Consumer;
import java.util.function.IntConsumer;

public class SubBackpacksHandler {
	private final Map<Integer, IStorageWrapper> subBackpacks = new LinkedHashMap<>();

	private final InventoryHandler inventoryHandler;
	private final boolean cacheSubBackpackWrappers;
	private final boolean detached;
	private final Map<Integer, DetachedChild> detachedChildren = new HashMap<>();
	private final IntConsumer contentsChangedListener = this::onContentsChanged;
	private final Set<Consumer<Collection<IStorageWrapper>>> refreshListeners = new HashSet<>();
	private final Set<Consumer<Collection<IStorageWrapper>>> beforeRefreshListeners = new HashSet<>();
	private final Set<Runnable> upgradeCachesInvalidatedListeners = new HashSet<>();
	private long lastWrapperCacheChangeCounter;
	private long contentsRevision;

	public SubBackpacksHandler(InventoryHandler inventoryHandler, boolean cacheSubBackpackWrappers) {
		this(inventoryHandler, cacheSubBackpackWrappers, false);
	}

	public SubBackpacksHandler(InventoryHandler inventoryHandler, boolean cacheSubBackpackWrappers, boolean detached) {
		this.inventoryHandler = inventoryHandler;
		this.cacheSubBackpackWrappers = cacheSubBackpackWrappers;
		this.detached = detached;
		ensureInventoryListenerRegistered();
	}

	public void ensureInventoryListenerRegistered() {
		inventoryHandler.removeListener(contentsChangedListener);
		inventoryHandler.addListener(contentsChangedListener);
		refreshSubBackpacksIfChanged();
	}

	public void addRefreshListener(Consumer<Collection<IStorageWrapper>> listener) {
		refreshListeners.add(listener);
	}

	public void removeRefreshListener(Consumer<Collection<IStorageWrapper>> listener) {
		refreshListeners.remove(listener);
	}

	public void addUpgradeCachesInvalidatedListener(Runnable listener) {
		upgradeCachesInvalidatedListeners.add(listener);
	}

	public void removeUpgradeCachesInvalidatedListener(Runnable listener) {
		upgradeCachesInvalidatedListeners.remove(listener);
	}

	public void onUpgradeCachesInvalidated() {
		List.copyOf(upgradeCachesInvalidatedListeners).forEach(Runnable::run);
	}

	public Collection<IStorageWrapper> getSubBackpacks() {
		return subBackpacks.values();
	}

	public void saveInitializedSubBackpacks() {
		if (detached) {
			return;
		}
		List<Integer> initializedSlots = subBackpacks.entrySet().stream().filter(entry -> entry.getValue().getContentsUuid().isPresent()).map(Map.Entry::getKey)
				.toList();
		if (initializedSlots.isEmpty()) {
			return;
		}

		boolean savedOrdinaryBackpack = false;
		for (int slot : initializedSlots) {
			if (LinkedStorageStackLifecycle.classifyEndpoint(inventoryHandler.getStackInSlot(slot)) == LinkedStorageEndpointStackState.ENDPOINT) {
				continue;
			}
			inventoryHandler.setStackInSlot(slot, ((IBackpackWrapper) subBackpacks.get(slot)).getBackpack());
			savedOrdinaryBackpack = true;
		}
		if (savedOrdinaryBackpack) {
			inventoryHandler.saveInventory();
		}
	}

	public void refresh() {
		if (detached) {
			boolean changed = false;
			for (Map.Entry<Integer, DetachedChild> entry : detachedChildren.entrySet()) {
				if (entry.getValue().revision == getContentsRevision(entry.getValue().resource)
						&& entry.getValue().layoutRevision == Config.SERVER.getPreviewLayoutRevision()) {
					continue;
				}
				if (!changed) {
					notifyBeforeRefresh();
					changed = true;
				}
				int slot = entry.getKey();
				subBackpacks.put(slot, getBackpackWrapper(slot, inventoryHandler.getStackInSlot(slot)));
			}
			if (changed) {
				notifyAfterRefresh();
			}
			return;
		}
		long wrapperCacheChangeCounter = StorageWrapperRepository.getWrapperCacheChangeCounter();
		if (lastWrapperCacheChangeCounter == wrapperCacheChangeCounter) {
			return;
		}
		refreshSubBackpacksIfChanged();
	}

	private void refreshSubBackpacksIfChanged() {
		Map<Integer, IStorageWrapper> refreshedSubBackpacks = getSubBackpacksFromInventory();
		lastWrapperCacheChangeCounter = StorageWrapperRepository.getWrapperCacheChangeCounter();
		if (subBackpacks.equals(refreshedSubBackpacks)) {
			return;
		}

		notifyBeforeRefresh();
		subBackpacks.clear();
		subBackpacks.putAll(refreshedSubBackpacks);
		notifyAfterRefresh();
	}

	public long getContentsRevision() {
		refresh();
		return contentsRevision;
	}

	private void onContentsChanged(int slot) {
		boolean backpackIsInTheSlot = inventoryHandler.getResource(slot).getItem() instanceof BackpackItem;
		boolean backpackWasInTheSlot = subBackpacks.containsKey(slot);
		if (!backpackWasInTheSlot && !backpackIsInTheSlot) {
			return;
		}

		if (backpackWasInTheSlot != backpackIsInTheSlot) {
			notifyAndRefreshSubbackpacks();
		} else {
			if (getBackpackWrapper(slot, inventoryHandler.getStackInSlot(slot)) != subBackpacks.get(slot)) {
				notifyAndRefreshSubbackpacks();
			}
		}
	}

	private void notifyAndRefreshSubbackpacks() {
		notifyBeforeRefresh();
		refreshSubBackpacks();
		notifyAfterRefresh();
	}

	private void notifyAfterRefresh() {
		contentsRevision++;
		runRefreshListeners(refreshListeners);
	}

	private void runRefreshListeners(Set<Consumer<Collection<IStorageWrapper>>> refreshListeners) {
		for (Consumer<Collection<IStorageWrapper>> refreshListener : List.copyOf(refreshListeners)) {
			refreshListener.accept(subBackpacks.values());
		}
	}

	private void notifyBeforeRefresh() {
		runRefreshListeners(beforeRefreshListeners);
	}

	private void refreshSubBackpacks() {
		subBackpacks.clear();
		subBackpacks.putAll(getSubBackpacksFromInventory());
		lastWrapperCacheChangeCounter = StorageWrapperRepository.getWrapperCacheChangeCounter();
	}

	private Map<Integer, IStorageWrapper> getSubBackpacksFromInventory() {
		Map<Integer, IStorageWrapper> refreshedSubBackpacks = new LinkedHashMap<>();

		for (int slot = 0; slot < inventoryHandler.size(); slot++) {
			ItemStack slotStack = inventoryHandler.getStackInSlot(slot);
			if (slotStack.getItem() instanceof BackpackItem) {
				refreshedSubBackpacks.put(slot, getBackpackWrapper(slot, slotStack));
			}
		}

		detachedChildren.keySet().retainAll(refreshedSubBackpacks.keySet());
		return refreshedSubBackpacks;
	}

	private IStorageWrapper getBackpackWrapper(int slot, ItemStack backpack) {
		if (detached) {
			ItemResource resource = ItemResource.of(backpack);
			long revision = getContentsRevision(resource);
			DetachedChild cached = detachedChildren.get(slot);
			long layoutRevision = Config.SERVER.getPreviewLayoutRevision();
			if (cached != null && cached.resource.equals(resource) && cached.count == backpack.getCount() && cached.revision == revision
					&& cached.layoutRevision == layoutRevision) {
				return cached.wrapper;
			}
			IBackpackWrapper wrapper = BackpackWrapper.createPreview(backpack);
			detachedChildren.put(slot, new DetachedChild(resource, backpack.getCount(), revision, layoutRevision, wrapper));
			return wrapper;
		}
		return cacheSubBackpackWrappers ? BackpackWrapper.fromStack(backpack) : BackpackWrapper.fromStackNoCache(backpack);
	}

	private static long getContentsRevision(ItemResource resource) {
		LinkedStorageEndpointData endpoint = resource.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
		UUID uuid = resource.get(ModCoreDataComponents.STORAGE_UUID);
		return endpoint != null
				? ClientLinkedStorageContents.getPreviewRevision(endpoint.groupId())
				: uuid == null ? 0 : BackpackStorage.get().getContentsRevision(uuid);
	}

	private record DetachedChild(ItemResource resource, int count, long revision, long layoutRevision, IBackpackWrapper wrapper) {
	}

	public void addBeforeRefreshListener(Consumer<Collection<IStorageWrapper>> listener) {
		beforeRefreshListeners.add(listener);
	}

	public void removeBeforeRefreshListener(Consumer<Collection<IStorageWrapper>> listener) {
		beforeRefreshListeners.remove(listener);
	}
}
