package net.p3pp3rf1y.sophisticatedbackpacks.client.render;

import net.minecraft.client.gui.Font;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.world.item.ItemStack;
import net.neoforged.neoforge.event.level.LevelEvent;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItemClient;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.IBackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.inception.InceptionUpgradeItem;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.inception.InceptionUpgradeWrapper;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.client.render.ClientStorageContentsTooltipBase;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ClientLinkedStorageContents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointData;
import org.jspecify.annotations.Nullable;

import java.util.Optional;
import java.util.UUID;

public class ClientBackpackContentsTooltip extends ClientStorageContentsTooltipBase {
	@Nullable
	private static IStorageWrapper activePreview;
	private static long activeNestedRevision;
	@Nullable
	private IBackpackWrapper preview;
	@Nullable
	private IBackpackWrapper pendingPreview;
	private long pendingNestedRevision;
	private static final int ROLE_HEADER_HEIGHT = 18;
	private final ItemStack backpack;

	public static void onWorldLoad(LevelEvent.Load event) {
		if (!event.getLevel().isClientSide()) {
			return;
		}
		BackpackItemClient.clearPreviews();
		activePreview = null;
		activeNestedRevision = 0;
		refreshContents();
		lastRequestTime = 0;
	}

	@Override
	public void extractImage(Font font, int x, int y, int width, int height, GuiGraphicsExtractor guiGraphics) {
		BackpackItem.getLinkedStorageEndpointRole(backpack).ifPresent(role -> ClientLinkedStorageTooltip.renderRole(font, x, y, guiGraphics, role,
				backpack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT).groupId()));
		extractTooltip(font, x, y + getRoleHeaderHeight(), guiGraphics);
	}

	@Override
	public int getWidth(Font font) {
		return Math.max(super.getWidth(font), BackpackItem.getLinkedStorageEndpointRole(backpack).map(
				role -> 16 + font.width(ClientLinkedStorageTooltip.getDescription(role, backpack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT).groupId())))
				.orElse(0));
	}

	@Override
	public int getHeight(Font font) {
		return super.getHeight(font) + getRoleHeaderHeight();
	}

	public ClientBackpackContentsTooltip(BackpackItem.BackpackContentsTooltip tooltip) {
		backpack = tooltip.getBackpack();
	}

	@Override
	protected Optional<UUID> getContentsRequestUuid(IStorageWrapper wrapper) {
		LinkedStorageEndpointData endpoint = backpack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
		return endpoint == null ? Optional.ofNullable(backpack.get(ModCoreDataComponents.STORAGE_UUID)) : Optional.of(endpoint.groupId());
	}

	@Override
	protected IStorageWrapper getTooltipStorageWrapper() {
		long nestedRevision = pendingPreview == null ? -1 : pendingNestedRevision;
		preview = pendingPreview == null ? BackpackItemClient.getPreview(backpack) : pendingPreview;
		pendingPreview = null;
		if (nestedRevision == -1) {
			nestedRevision = getNestedPreviewRevision(preview);
		}
		if (preview != activePreview || nestedRevision != activeNestedRevision) {
			activePreview = preview;
			activeNestedRevision = nestedRevision;
			refreshContents();
		}
		return preview;
	}

	@Override
	protected boolean isTooltipStorageWrapperStale() {
		pendingPreview = BackpackItemClient.getPreview(backpack);
		pendingNestedRevision = getNestedPreviewRevision(pendingPreview);
		return preview != activePreview || preview != pendingPreview || pendingNestedRevision != activeNestedRevision;
	}

	private static long getNestedPreviewRevision(IBackpackWrapper wrapper) {
		long revision = 0;
		for (InceptionUpgradeWrapper inception : wrapper.getUpgradeHandler().getTypeWrappers(InceptionUpgradeItem.TYPE)) {
			revision += inception.getPreviewRevision();
		}
		return revision;
	}

	@Override
	protected void refreshTooltipStorageWrapper(IStorageWrapper wrapper) {
		// Keep initialized snapshot handlers when only the tooltip layout changes.
	}

	private int getRoleHeaderHeight() {
		return BackpackItem.getLinkedStorageEndpointRole(backpack).isPresent() ? ROLE_HEADER_HEIGHT : 0;
	}

	@Override
	protected boolean shouldRequestContents(UUID requestUuid, long gameTime) {
		LinkedStorageEndpointData endpoint = backpack.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
		return endpoint == null
				? super.shouldRequestContents(requestUuid, gameTime)
				: ClientLinkedStorageContents.shouldRequestSnapshot(endpoint.groupId(), gameTime);
	}

	@Override
	protected boolean usesGroupRequestTiming() {
		return backpack.has(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
	}

	@Override
	protected void sendInventorySyncRequest(UUID uuid) {
		BackpackItemClient.sendContentsRequest(backpack, uuid);
	}
}
