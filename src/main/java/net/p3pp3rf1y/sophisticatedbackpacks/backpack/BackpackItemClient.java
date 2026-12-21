package net.p3pp3rf1y.sophisticatedbackpacks.backpack;

import net.minecraft.client.Minecraft;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.inventory.tooltip.TooltipComponent;
import net.minecraft.world.item.ItemStack;
import net.neoforged.neoforge.client.network.ClientPacketDistributor;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.IBackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.network.RequestBackpackInventoryContentsPayload;
import net.p3pp3rf1y.sophisticatedbackpacks.util.PlayerInventoryProvider;
import net.p3pp3rf1y.sophisticatedcore.client.render.StorageItemPreviewCache;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ClientLinkedStorageContents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointData;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointRole;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.RequestLinkedStorageContentsPayload;
import net.p3pp3rf1y.sophisticatedcore.network.ItemStackReference;
import org.jspecify.annotations.Nullable;

import java.util.Optional;
import java.util.UUID;
import java.util.function.Consumer;

public class BackpackItemClient {
	private static final StorageItemPreviewCache<IBackpackWrapper> PREVIEWS = new StorageItemPreviewCache<>();

	public static IBackpackWrapper getPreview(ItemStack stack) {
		Minecraft minecraft = Minecraft.getInstance();
		if (!minecraft.isSameThread()) {
			return BackpackWrapper.createPreview(stack);
		}
		BackpackStorage data = BackpackStorage.get();
		UUID uuid = stack.get(ModCoreDataComponents.STORAGE_UUID);
		LinkedStorageEndpointData endpoint = stack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
		long revision = endpoint == null
				? uuid == null ? 0L : data.getContentsRevision(uuid)
				: ClientLinkedStorageContents.getPreviewRevision(endpoint.groupId());
		return PREVIEWS.get(minecraft.level, data, stack, revision, Config.SERVER.getPreviewLayoutRevision(), () -> BackpackWrapper.createPreview(stack));
	}

	public static void clearPreviews() {
		PREVIEWS.clear();
	}

	@Nullable
	public static TooltipComponent getTooltipImage(ItemStack stack) {
		Minecraft mc = Minecraft.getInstance();
		Optional<LinkedStorageEndpointRole> linkedStorageRole = BackpackItem.getLinkedStorageEndpointRole(stack);
		if (linkedStorageRole.isPresent() && !mc.hasShiftDown() && (mc.player == null || mc.player.containerMenu.getCarried().isEmpty())) {
			LinkedStorageEndpointData endpoint = stack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
			if (mc.level != null && ClientLinkedStorageContents.getGroupName(endpoint.groupId()).isEmpty()
					&& ClientLinkedStorageContents.shouldRequestSnapshot(endpoint.groupId(), mc.level.getGameTime())) {
				sendContentsRequest(stack, endpoint.groupId());
			}
			return new BackpackItem.LinkedStorageTooltip(linkedStorageRole.get(), endpoint.groupId());
		}
		if (mc.hasShiftDown() || (mc.player != null && !mc.player.containerMenu.getCarried().isEmpty())) {
			return new BackpackItem.BackpackContentsTooltip(stack);
		}
		return null;
	}

	public static void sendContentsRequest(ItemStack backpack, UUID uuid) {
		Player player = Minecraft.getInstance().player;
		if (player == null) {
			return;
		}
		Consumer<ItemStackReference> sendRequest = reference -> {
			if (backpack.has(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT)) {
				ClientPacketDistributor
						.sendToServer(new RequestLinkedStorageContentsPayload(uuid, ClientLinkedStorageContents.getRevision(uuid).orElse(-1L), reference));
			} else {
				ClientPacketDistributor.sendToServer(new RequestBackpackInventoryContentsPayload(uuid, reference));
			}
		};
		ItemStackReference.find(player, backpack).ifPresentOrElse(sendRequest,
				() -> PlayerInventoryProvider.get().runOnBackpacks(player, (stack, handlerName, identifier, slot) -> {
					if (!ItemStack.isSameItemSameComponents(stack, backpack)) {
						return false;
					}
					sendRequest.accept(new ItemStackReference(ItemStackReference.EQUIPMENT_HANDLER, slot, handlerName, identifier));
					return true;
				}));
	}
}
