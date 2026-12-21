package net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper;

import net.minecraft.world.item.ItemStack;
import net.neoforged.neoforge.transfer.item.ItemResource;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.inception.InceptionUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.inventory.ContainerContents;
import net.p3pp3rf1y.sophisticatedcore.inventory.InventoryHandler;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ClientLinkedStorageContents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointData;

import java.util.Optional;
import java.util.UUID;

public class BackpackInventoryHandler extends InventoryHandler {
	public BackpackInventoryHandler(int numberOfInventorySlots, IStorageWrapper storageWrapper, ContainerContents containerContents, Runnable saveHandler,
			int slotLimit) {
		super(numberOfInventorySlots, storageWrapper, containerContents, saveHandler, slotLimit, Config.SERVER.stackUpgrade);
	}

	@Override
	protected boolean isAllowed(ItemResource resource) {
		return !Config.SERVER.disallowedItems.isItemDisallowed(resource.getItem())
				&& (!(resource.getItem() instanceof BackpackItem) || (hasInceptionUpgrade() && isBackpackWithoutInceptionUpgrade(resource)));
	}

	private boolean hasInceptionUpgrade() {
		return storageWrapper.getUpgradeHandler().hasUpgrade(InceptionUpgradeItem.TYPE);
	}

	private boolean isBackpackWithoutInceptionUpgrade(ItemResource resource) {
		if (storageWrapper instanceof BackpackWrapper backpack && backpack.isDetachedPreview()) {
			ItemStack candidate = resource.toStack();
			ContainerContents physical = BackpackWrapper.getPreviewSourceContents(candidate);
			if (!BackpackWrapper.isValidEffectivePreviewLayout(candidate, physical)
					|| physical.upgrades().stacks().stream().anyMatch(stack -> stack.getItem() instanceof InceptionUpgradeItem)) {
				return false;
			}
			LinkedStorageEndpointData endpoint = candidate.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
			Optional<UUID> candidateUuid = Optional.ofNullable(endpoint == null ? candidate.get(ModCoreDataComponents.STORAGE_UUID) : endpoint.groupId());
			if (storageWrapper.getContentsUuid().isPresent() && storageWrapper.getContentsUuid().equals(candidateUuid)) {
				return false;
			}
			return endpoint == null || ClientLinkedStorageContents.getPreviewUpgradeItems(endpoint.groupId())
					.map(items -> items.stream().noneMatch(InceptionUpgradeItem.class::isInstance)).orElse(false);
		}
		IBackpackWrapper physical = new BackpackWrapper(resource.toStack());
		IBackpackWrapper canonical = BackpackWrapper.fromStack(resource.toStack());
		return !hasInstalledInception(physical) && !hasInstalledInception(canonical)
				&& (storageWrapper.getContentsUuid().isEmpty() || !storageWrapper.getContentsUuid().equals(canonical.getContentsUuid()));
	}

	private boolean hasInstalledInception(IStorageWrapper wrapper) {
		for (int slot = 0; slot < wrapper.getUpgradeHandler().size(); slot++) {
			if (wrapper.getUpgradeHandler().getStackInSlot(slot).getItem() instanceof InceptionUpgradeItem) {
				return true;
			}
		}
		return false;
	}
}
