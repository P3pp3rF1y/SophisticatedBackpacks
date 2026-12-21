package net.p3pp3rf1y.sophisticatedbackpacks.backpack;

import net.minecraft.client.Minecraft;
import net.minecraft.client.gui.Font;
import net.minecraft.client.multiplayer.ClientLevel;
import net.minecraft.client.player.LocalPlayer;
import net.minecraft.core.NonNullList;
import net.minecraft.core.RegistryAccess;
import net.minecraft.core.component.DataComponentMap;
import net.minecraft.core.component.DataComponents;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.NbtOps;
import net.minecraft.nbt.Tag;
import net.minecraft.network.chat.Component;
import net.minecraft.network.protocol.common.custom.CustomPacketPayload;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.level.material.Fluids;
import net.neoforged.api.distmarker.Dist;
import net.neoforged.fml.ModList;
import net.neoforged.fml.config.ConfigTracker;
import net.neoforged.fml.config.ModConfig;
import net.neoforged.fml.event.config.ModConfigEvent;
import net.neoforged.fml.loading.FMLEnvironment;
import net.neoforged.neoforge.client.network.ClientPacketDistributor;
import net.neoforged.neoforge.fluids.FluidStack;
import net.neoforged.neoforge.fluids.SimpleFluidContent;
import net.neoforged.neoforge.network.handling.IPayloadContext;
import net.neoforged.neoforge.transfer.item.ItemResource;
import net.neoforged.neoforge.transfer.transaction.Transaction;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackLinkedStorageHostWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackLinkedStorageResolver;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.IBackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.client.render.ClientBackpackContentsTooltip;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.network.BackpackContentsPayload;
import net.p3pp3rf1y.sophisticatedbackpacks.network.RequestBackpackInventoryContentsPayload;
import net.p3pp3rf1y.sophisticatedcore.api.IStashStorageItem.StashResult;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.inventory.ContainerContents;
import net.p3pp3rf1y.sophisticatedcore.inventory.ITrackedContentsItemResourceHandler;
import net.p3pp3rf1y.sophisticatedcore.inventory.StorageWrapperRepository;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ClientLinkedStorageContents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointData;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageHostDescriptor;
import net.p3pp3rf1y.sophisticatedcore.network.ItemStackReference;
import org.jspecify.annotations.Nullable;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.mockito.MockedStatic;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Optional;
import java.util.UUID;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.*;

class BackpackPreviewTest {
	@Nullable
	private static ConfigTracker configs;

	@BeforeAll
	static void initializeBackpacks() {
		if (!Config.SERVER_SPEC.isLoaded()) {
			configs = new ConfigTracker();
			configs.registerConfig(ModConfig.Type.SYNCED, Config.SERVER_SPEC, ModList.get().getModContainerById(SophisticatedBackpacks.MOD_ID).orElseThrow());
			configs.loadDefaultSyncedConfigs();
		}
		for (Item item : List.of(ModItems.BACKPACK.get(), ModItems.INCEPTION_UPGRADE.get(), ModItems.BATTERY_UPGRADE.get(), ModItems.TANK_UPGRADE.get(),
				Items.STONE, Items.EXPERIENCE_BOTTLE, Items.POTION, Items.GLASS_BOTTLE)) {
			if (!item.builtInRegistryHolder().areComponentsBound()) {
				item.builtInRegistryHolder().bindComponents(DataComponentMap.EMPTY);
			}
		}
		if (!Fluids.WATER.builtInRegistryHolder().areComponentsBound()) {
			Fluids.WATER.builtInRegistryHolder().bindComponents(DataComponentMap.EMPTY);
		}
	}

	@AfterAll
	static void unloadConfig() {
		if (configs != null) {
			configs.unloadConfigs(ModConfig.Type.SYNCED);
		}
	}

	@Test
	void createPreviewRejectsConfigAdjustedLayoutsBeforeCopyingContents() {
		int previousSlots = Config.SERVER.leatherBackpack.inventorySlotCount.get();
		try (Fixture fixture = new Fixture()) {
			Config.SERVER.leatherBackpack.inventorySlotCount.set(10);
			ContainerContents source = spy(contents(63));
			fixture.data.setBackpackContents(fixture.uuid, source);
			ItemStack backpack = backpack(fixture.uuid);
			backpack.set(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, 9);
			backpack.set(ModDataComponents.COLUMNS_TAKEN, 6);
			ItemStack before = backpack.copy();

			IBackpackWrapper preview = BackpackWrapper.createPreview(backpack);

			assertSame(IBackpackWrapper.Noop.INSTANCE, preview);
			verify(source, never()).copy();
			assertEquals(before.getComponentsPatch(), backpack.getComponentsPatch());
			assertEquals(63, source.inventory().stacks().getFirst().getCount());
		} finally {
			Config.SERVER.leatherBackpack.inventorySlotCount.set(previousSlots);
		}
	}

	@Test
	void getItemStashableRejectsAConfigAdjustedLayout() {
		int previousSlots = Config.SERVER.leatherBackpack.inventorySlotCount.get();
		try (Fixture fixture = new Fixture()) {
			Config.SERVER.leatherBackpack.inventorySlotCount.set(10);
			fixture.data.setBackpackContents(fixture.uuid, contents(63));
			ItemStack backpack = backpack(fixture.uuid);
			backpack.set(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, 9);
			backpack.set(ModDataComponents.COLUMNS_TAKEN, 6);
			ItemStack before = backpack.copy();

			StashResult result = ((BackpackItem) backpack.getItem()).getItemStashable(RegistryAccess.EMPTY, backpack, stone(1));

			assertEquals(StashResult.NO_SPACE, result);
			assertEquals(before.getComponentsPatch(), backpack.getComponentsPatch());
		} finally {
			Config.SERVER.leatherBackpack.inventorySlotCount.set(previousSlots);
		}
	}

	@Test
	void createPreviewUsesTheExactValidatedConfigAdjustedLayout() {
		int previousSlots = Config.SERVER.leatherBackpack.inventorySlotCount.get();
		int previousUpgrades = Config.SERVER.leatherBackpack.upgradeSlotCount.get();
		try (Fixture fixture = new Fixture()) {
			Config.SERVER.leatherBackpack.inventorySlotCount.set(10);
			Config.SERVER.leatherBackpack.upgradeSlotCount.set(2);
			fixture.data.setBackpackContents(fixture.uuid, contents(63));
			ItemStack backpack = backpack(fixture.uuid);
			backpack.set(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, 9);
			backpack.set(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS, 1);
			backpack.set(ModDataComponents.COLUMNS_TAKEN, 1);
			ItemStack before = backpack.copy();

			IBackpackWrapper preview = BackpackWrapper.createPreview(backpack);

			assertEquals(8, preview.getInventoryHandler().size());
			assertEquals(2, preview.getUpgradeHandler().size());
			assertEquals(10, preview.getBackpack().get(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS));
			assertEquals(before.getComponentsPatch(), backpack.getComponentsPatch());
		} finally {
			Config.SERVER.leatherBackpack.inventorySlotCount.set(previousSlots);
			Config.SERVER.leatherBackpack.upgradeSlotCount.set(previousUpgrades);
		}
	}

	@ParameterizedTest
	@EnumSource(GroupPollingBoundary.class)
	void getHeightUsesGroupEligibilityBeforeAdvancingTheRequestTimer(GroupPollingBoundary boundary) {
		try (LinkedTooltipFixture fixture = new LinkedTooltipFixture()) {
			fixture.atTime(boundary.firstTick);
			fixture.firstTooltip.getHeight(fixture.font);
			fixture.atTime(boundary.secondTick);
			fixture.secondTooltip.getHeight(fixture.font);
			TestTooltip tooltip = boundary.newComponent ? new TestTooltip(fixture.first) : fixture.firstTooltip;
			tooltip.forwardRequests = true;
			fixture.atTime(boundary.tick);

			tooltip.getHeight(fixture.font);

			assertEquals(boundary.expectedRequests(fixture.firstGroup, fixture.secondGroup), fixture.outbound);
			assertEquals(boundary.lastRequestTime, tooltip.requestTime());
		}
	}

	@Test
	void getItemStashableKeepsCandidateBackpacksOutOfTheLiveWrapperCache() {
		try (Fixture fixture = new Fixture()) {
			fixture.data.setBackpackContents(fixture.uuid, inceptionContents());
			ItemStack parent = backpack(fixture.uuid);
			ItemStack candidate = backpack(UUID.randomUUID());
			ItemStack before = candidate.copy();
			long repositoryRevision = StorageWrapperRepository.getWrapperCacheChangeCounter();

			StashResult result = ((BackpackItem) parent.getItem()).getItemStashable(RegistryAccess.EMPTY, parent, candidate);

			assertEquals(StashResult.SPACE, result);
			assertEquals(repositoryRevision, StorageWrapperRepository.getWrapperCacheChangeCounter());
			assertEquals(before.getComponentsPatch(), candidate.getComponentsPatch());
			assertTrue(fixture.data.getBackpackContents(candidate.get(ModCoreDataComponents.STORAGE_UUID)).isEmpty());
		}
	}

	@Test
	void getItemStashableReadsCandidatePolicyWithoutCopyingSavedContents() {
		try (Fixture fixture = new Fixture()) {
			UUID candidateUuid = UUID.randomUUID();
			ContainerContents candidateContents = spy(contents(63));
			fixture.data.setBackpackContents(fixture.uuid, inceptionContents());
			fixture.data.setBackpackContents(candidateUuid, candidateContents);
			ItemStack parent = backpack(fixture.uuid);
			ItemStack candidate = backpack(candidateUuid);
			ItemStack before = candidate.copy();
			long repositoryRevision = StorageWrapperRepository.getWrapperCacheChangeCounter();

			try {
				for (int frame = 0; frame < 10; frame++) {
					assertEquals(StashResult.SPACE, ((BackpackItem) parent.getItem()).getItemStashable(RegistryAccess.EMPTY, parent, candidate));
				}

				verify(candidateContents, never()).copy();
				assertEquals(repositoryRevision, StorageWrapperRepository.getWrapperCacheChangeCounter());
				assertEquals(before.getComponentsPatch(), candidate.getComponentsPatch());
				assertEquals(63, candidateContents.inventory().stacks().getFirst().getCount());
			} finally {
				fixture.data.removeBackpackContents(candidateUuid);
			}
		}
	}

	@Test
	void getPreviewRevalidatesCachedLayoutsAfterConfigReload() {
		int previousSlots = Config.SERVER.leatherBackpack.inventorySlotCount.get();
		try (Fixture fixture = new Fixture()) {
			Config.SERVER.leatherBackpack.inventorySlotCount.set(9);
			fixture.data.setBackpackContents(fixture.uuid, contents(63));
			ItemStack backpack = backpack(fixture.uuid);
			backpack.set(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, 9);
			backpack.set(ModDataComponents.COLUMNS_TAKEN, 6);
			IBackpackWrapper first = BackpackItemClient.getPreview(backpack);
			assertNotSame(IBackpackWrapper.Noop.INSTANCE, first);

			Config.SERVER.leatherBackpack.inventorySlotCount.set(10);
			Config.SERVER.onConfigReload(mock(ModConfigEvent.Reloading.class));
			IBackpackWrapper changed = BackpackItemClient.getPreview(backpack);

			assertSame(IBackpackWrapper.Noop.INSTANCE, changed);
		} finally {
			Config.SERVER.leatherBackpack.inventorySlotCount.set(previousSlots);
			Config.SERVER.onConfigReload(mock(ModConfigEvent.Reloading.class));
		}
	}

	@Test
	void createPreviewRejectsLinkedBackingExtentsBeforeCopyingThem() {
		try (Fixture fixture = new Fixture()) {
			UUID group = UUID.randomUUID();
			ItemStack endpoint = backpack(null);
			endpoint.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(group, UUID.randomUUID()));
			updateLinkedContents(group, 1, contents(63), 27, 0, 0);
			ContainerContents live = ClientLinkedStorageContents.getContents(group).orElseThrow().contents();
			NonNullList<ItemStack> upgrades = spy(live.upgrades().stacks());
			upgrades.add(ItemStack.EMPTY);
			live.upgrades().setStacks(upgrades);
			clearInvocations(upgrades);

			assertSame(IBackpackWrapper.Noop.INSTANCE, BackpackWrapper.createPreview(endpoint));

			verify(upgrades, never()).stream();
			assertEquals(1, live.upgrades().stacks().size());
		}
	}

	@Test
	void getPreviewReusesDetachedContentsWithoutMutatingSourceOrRepository() {
		try (Fixture fixture = new Fixture()) {
			ContainerContents contents = spy(contents(63));
			fixture.data.setBackpackContents(fixture.uuid, contents);
			ItemStack backpack = backpack(fixture.uuid);
			ItemStack before = backpack.copy();
			long repositoryRevision = StorageWrapperRepository.getWrapperCacheChangeCounter();

			IBackpackWrapper first = BackpackItemClient.getPreview(backpack);
			IBackpackWrapper repeated = BackpackItemClient.getPreview(backpack.copy());
			try (Transaction transaction = Transaction.openRoot()) {
				assertTrue(first.getInventoryForUpgradeProcessing().insert(ItemResource.of(stone(1)), 1, transaction) > 0);
			}

			assertSame(first, repeated);
			assertEquals(63, BackpackItemClient.getPreview(backpack).getInventoryHandler().getStackInSlot(0).getCount());
			assertEquals(63, contents.inventory().stacks().getFirst().getCount());
			assertEquals(before.getComponentsPatch(), backpack.getComponentsPatch());
			assertEquals(repositoryRevision, StorageWrapperRepository.getWrapperCacheChangeCounter());
			verify(contents, times(1)).copy();
		}
	}

	@Test
	void createPreviewIsolatesDeliberateLocalChangesFromSavedContents() {
		try (Fixture fixture = new Fixture()) {
			ContainerContents source = contents(63);
			fixture.data.setBackpackContents(fixture.uuid, source);
			ItemStack backpack = backpack(fixture.uuid);
			ItemStack before = backpack.copy();

			IBackpackWrapper preview = BackpackWrapper.createPreview(backpack);
			preview.getInventoryHandler().setStackInSlot(0, stone(64));

			assertEquals(64, preview.getInventoryHandler().getStackInSlot(0).getCount());
			assertEquals(63, source.inventory().stacks().getFirst().getCount());
			assertEquals(before.getComponentsPatch(), backpack.getComponentsPatch());
		}
	}

	@Test
	void resolvePreservesTheLiveEmptyDescriptorFallback() {
		try (Fixture fixture = new Fixture()) {
			ItemStack backpack = backpackWithEmptyHostDescriptor();

			IBackpackWrapper live = BackpackLinkedStorageResolver.resolve(fixture.minecraft.level, backpack).orElseThrow();

			assertEquals(63, live.getInventoryHandler().getStackInSlot(0).getCount());
		}
	}

	@Test
	void createPreviewRejectsAnEmptyHostDescriptor() {
		try (Fixture fixture = new Fixture()) {
			ItemStack backpack = backpackWithEmptyHostDescriptor();

			IBackpackWrapper preview = BackpackWrapper.createPreview(backpack);

			assertSame(IBackpackWrapper.Noop.INSTANCE, preview);
		}
	}

	@ParameterizedTest
	@EnumSource(ReceivedCarrier.class)
	void resolveOrCreateFallsBackForMalformedReceivedBackpackCarriers(ReceivedCarrier carrier) {
		try (Fixture fixture = new Fixture()) {
			when(fixture.minecraft.level.isClientSide()).thenReturn(true);
			UUID group = UUID.randomUUID();
			ItemStack endpoint = linkedBackpack(group);
			ClientLinkedStorageContents.updateContents(group, 1, contents(63), Component.literal("Linked"), 1, 0, 0);
			CompoundTag descriptor = new CompoundTag();
			descriptor.putString(LinkedStorageHostDescriptor.FACTORY_ID_TAG, BackpackLinkedStorageHostWrapper.FACTORY_ID.toString());
			descriptor.put(LinkedStorageHostDescriptor.VIRTUAL_CARRIER_TAG, carrier.tag());
			ClientLinkedStorageContents.updateHostDescriptor(group, descriptor);

			IBackpackWrapper resolved = BackpackLinkedStorageResolver.resolveOrCreate(fixture.minecraft.level, endpoint);

			assertSame(IBackpackWrapper.Noop.INSTANCE, resolved);
		}
	}

	@Test
	void resolveUsesCanonicalClientCountsWithoutApplyingPreviewLimits() {
		try (Fixture fixture = new Fixture()) {
			UUID group = UUID.randomUUID();
			ItemStack endpoint = backpack(null);
			endpoint.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(group, UUID.randomUUID()));
			int inventorySlots = Config.Server.BackpackConfig.MAX_INVENTORY_SLOTS + 1;
			updateLinkedContents(group, 1, contents(63), inventorySlots, 0, 0);

			IBackpackWrapper resolved = BackpackLinkedStorageResolver.resolve(fixture.minecraft.level, endpoint).orElseThrow();

			assertEquals(inventorySlots, resolved.getInventoryHandler().size());
			assertEquals(63, resolved.getInventoryHandler().getStackInSlot(0).getCount());
		}
	}

	@Test
	void getHeightMarksNestedResourceChangesForRedrawWithoutReplacingTheParent() {
		try (Fixture fixture = new Fixture()) {
			boolean functional = Config.SERVER.inceptionUpgrade.upgradesInContainedBackpacksAreFunctional.get();
			UUID childId = UUID.randomUUID();
			UUID stableId = UUID.randomUUID();
			ItemStack child = backpack(childId);
			child.set(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS, 2);
			ItemStack parent = backpack(fixture.uuid);
			ContainerContents stableContents = spy(contents(63));
			TestTooltip tooltip = new TestTooltip(parent);
			Font font = mock(Font.class);
			long previousRequestTime = tooltip.requestTime();
			try {
				fixture.data.setBackpackContents(stableId, stableContents);
				fixture.data.setBackpackContents(childId, poweredContents(100, 1000));
				fixture.data.setBackpackContents(fixture.uuid, inceptionContents(child, backpack(stableId)));
				Config.SERVER.inceptionUpgrade.upgradesInContainedBackpacksAreFunctional.set(true);
				IBackpackWrapper cachedParent = BackpackItemClient.getPreview(parent);
				when(fixture.minecraft.level.getGameTime()).thenReturn(100L);
				tooltip.getHeight(font);
				assertEquals(1000, cachedParent.getFluidHandler().orElseThrow().getAmountAsInt(0));
				assertEquals(100, cachedParent.getEnergyHandler().orElseThrow().getAmountAsInt());
				int initialRedraws = tooltip.redraws;

				BackpackContentsPayload.handlePayload(new BackpackContentsPayload(childId, poweredContents(200, 2000)), mock(IPayloadContext.class));
				tooltip.getHeight(font);

				assertEquals(initialRedraws + 1, tooltip.redraws);
				assertEquals(2000, cachedParent.getFluidHandler().orElseThrow().getAmountAsInt(0));
				assertEquals(200, cachedParent.getEnergyHandler().orElseThrow().getAmountAsInt());
				assertEquals(100L, tooltip.requestTime());
				assertSame(cachedParent, BackpackItemClient.getPreview(parent));
				verify(stableContents, times(1)).copy();
			} finally {
				tooltip.requestTime(previousRequestTime);
				fixture.data.removeBackpackContents(childId);
				fixture.data.removeBackpackContents(stableId);
				Config.SERVER.inceptionUpgrade.upgradesInContainedBackpacksAreFunctional.set(functional);
			}
		}
	}

	private static ContainerContents poweredContents(int energy, int fluid) {
		ContainerContents contents = contents(63);
		ItemStack battery = new ItemStack(ModItems.BATTERY_UPGRADE.get());
		battery.set(DataComponents.MAX_STACK_SIZE, 1);
		battery.set(ModCoreDataComponents.ENERGY_STORED, energy);
		ItemStack tank = new ItemStack(ModItems.TANK_UPGRADE.get());
		tank.set(DataComponents.MAX_STACK_SIZE, 1);
		tank.set(ModCoreDataComponents.FLUID_CONTENTS, SimpleFluidContent.copyOf(new FluidStack(Fluids.WATER, fluid)));
		contents.upgrades().stacks().add(battery);
		contents.upgrades().stacks().add(tank);
		return contents;
	}

	@Test
	void getHeightRequestsTheOrdinaryBackpackContentsOnFirstUse() {
		try (OrdinaryTooltipFixture fixture = new OrdinaryTooltipFixture()) {
			fixture.atTime(100);

			fixture.tooltip.getHeight(fixture.font);

			assertEquals(List.of(fixture.expectedRequest()), fixture.outbound);
			assertEquals(100, fixture.tooltip.requestTime());
		}
	}

	@ParameterizedTest
	@EnumSource(PollingBoundary.class)
	void getHeightRespectsTheOrdinaryBackpackPollingInterval(PollingBoundary boundary) {
		try (OrdinaryTooltipFixture fixture = new OrdinaryTooltipFixture()) {
			fixture.atTime(100);
			fixture.tooltip.getHeight(fixture.font);
			fixture.atTime(boundary.tick);

			fixture.tooltip.getHeight(fixture.font);

			assertEquals(Collections.nCopies(boundary.requestCount, fixture.expectedRequest()), fixture.outbound);
			assertEquals(boundary.lastRequestTime, fixture.tooltip.requestTime());
		}
	}

	@ParameterizedTest
	@EnumSource(PollingBoundary.class)
	void getItemStashableDoesNotSendRequestsOrChangeThePollingTime(PollingBoundary boundary) {
		try (OrdinaryTooltipFixture fixture = new OrdinaryTooltipFixture()) {
			fixture.atTime(100);
			fixture.tooltip.getHeight(fixture.font);
			fixture.atTime(boundary.tick);

			StashResult result = ((BackpackItem) fixture.backpack.getItem()).getItemStashable(RegistryAccess.EMPTY, fixture.backpack, stone(1));

			assertEquals(StashResult.MATCH_AND_SPACE, result);
			assertEquals(List.of(fixture.expectedRequest()), fixture.outbound);
			assertEquals(100, fixture.tooltip.requestTime());
		}
	}

	@Test
	void handlePayloadRefreshesLiveWrappersAsWellAsDetachedPreviews() {
		try (Fixture fixture = new Fixture()) {
			fixture.data.setBackpackContents(fixture.uuid, contents(63));
			ItemStack backpack = backpack(fixture.uuid);
			IBackpackWrapper live = BackpackWrapper.fromStack(backpack);
			IBackpackWrapper preview = BackpackItemClient.getPreview(backpack);
			assertEquals(63, live.getInventoryHandler().getStackInSlot(0).getCount());

			BackpackContentsPayload.handlePayload(new BackpackContentsPayload(fixture.uuid, contents(62)), mock(IPayloadContext.class));

			assertEquals(62, live.getInventoryHandler().getStackInSlot(0).getCount());
			assertNotSame(preview, BackpackItemClient.getPreview(backpack));
			assertEquals(63, preview.getInventoryHandler().getStackInSlot(0).getCount());
		}
	}

	@Test
	void getPreviewReusesTheSnapshotForIdenticalReplies() {
		try (Fixture fixture = new Fixture()) {
			ItemStack backpack = backpack(fixture.uuid);
			fixture.data.setBackpackContents(fixture.uuid, contents(63));
			IBackpackWrapper first = BackpackItemClient.getPreview(backpack);

			fixture.data.setBackpackContents(fixture.uuid, contents(63));

			assertSame(first, BackpackItemClient.getPreview(backpack));
		}
	}

	@Test
	void getPreviewReusesTheSnapshotWhenAnotherBackpackChanges() {
		try (Fixture fixture = new Fixture()) {
			fixture.data.setBackpackContents(fixture.uuid, contents(63));
			ItemStack backpack = backpack(fixture.uuid);
			IBackpackWrapper first = BackpackItemClient.getPreview(backpack);
			UUID other = UUID.randomUUID();
			try {
				fixture.data.setBackpackContents(other, new ContainerContents());

				assertSame(first, BackpackItemClient.getPreview(backpack));
			} finally {
				fixture.data.removeBackpackContents(other);
			}
		}
	}

	@Test
	void getPreviewRefreshesAfterItsContentsChange() {
		try (Fixture fixture = new Fixture()) {
			fixture.data.setBackpackContents(fixture.uuid, contents(63));
			ItemStack backpack = backpack(fixture.uuid);
			IBackpackWrapper first = BackpackItemClient.getPreview(backpack);

			fixture.data.setBackpackContents(fixture.uuid, contents(62));
			IBackpackWrapper changedContents = BackpackItemClient.getPreview(backpack);

			assertNotSame(first, changedContents);
			assertEquals(62, changedContents.getInventoryHandler().getStackInSlot(0).getCount());
		}
	}

	@Test
	void getPreviewRefreshesAfterTheItemComponentsChange() {
		try (Fixture fixture = new Fixture()) {
			fixture.data.setBackpackContents(fixture.uuid, contents(63));
			ItemStack backpack = backpack(fixture.uuid);
			IBackpackWrapper first = BackpackItemClient.getPreview(backpack);

			backpack.set(DataComponents.CUSTOM_NAME, Component.literal("Changed backpack"));
			IBackpackWrapper changedItem = BackpackItemClient.getPreview(backpack);

			assertNotSame(first, changedItem);
		}
	}

	@ParameterizedTest
	@EnumSource(value = ChildIdentity.class, names = {"STORED", "MISSING"})
	void createPreviewLeavesUnknownAndMissingIdentitiesUnchanged(ChildIdentity identity) {
		try (Fixture fixture = new Fixture()) {
			ItemStack backpack = backpack(identity == ChildIdentity.STORED ? fixture.uuid : null);
			ItemStack before = backpack.copy();
			long revision = fixture.data.getContentsRevision(fixture.uuid);

			IBackpackWrapper preview = BackpackWrapper.createPreview(backpack);
			preview.getInventoryHandler();

			assertEquals(before.getComponentsPatch(), backpack.getComponentsPatch());
			assertTrue(fixture.data.getBackpackContents(fixture.uuid).isEmpty());
			assertEquals(revision, fixture.data.getContentsRevision(fixture.uuid));
		}
	}

	@ParameterizedTest
	@EnumSource(ChildIdentity.class)
	void createPreviewKeepsInceptionChildrenDetached(ChildIdentity identity) {
		try (Fixture fixture = new Fixture()) {
			boolean previous = Config.SERVER.inceptionUpgrade.upgradesUseInventoriesOfBackpacksInBackpack.get();
			Config.SERVER.inceptionUpgrade.upgradesUseInventoriesOfBackpacksInBackpack.set(true);
			UUID childUuid = UUID.randomUUID();
			UUID group = UUID.randomUUID();
			try {
				ContainerContents childContents = contents(63);
				fixture.data.setBackpackContents(childUuid, childContents);
				ItemStack child = backpack(identity == ChildIdentity.STORED ? childUuid : null);
				if (identity == ChildIdentity.LINKED) {
					updateLinkedContents(group, 1, childContents, 27, 0, 0);
					child.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(group, UUID.randomUUID()));
				}
				ContainerContents parentContents = new ContainerContents();
				parentContents.inventory().resize(1);
				parentContents.inventory().stacks().set(0, child);
				ItemStack inception = new ItemStack(ModItems.INCEPTION_UPGRADE.get());
				inception.set(DataComponents.MAX_STACK_SIZE, 1);
				parentContents.upgrades().stacks().add(inception);
				fixture.data.setBackpackContents(fixture.uuid, parentContents);
				ItemStack childBefore = child.copy();
				long repositoryRevision = StorageWrapperRepository.getWrapperCacheChangeCounter();

				IBackpackWrapper preview = BackpackWrapper.createPreview(backpack(fixture.uuid));
				try (Transaction transaction = Transaction.openRoot()) {
					preview.getInventoryForUpgradeProcessing().insert(ItemResource.of(stone(1)), 1, transaction);
				}

				assertEquals(childBefore.getComponentsPatch(), child.getComponentsPatch(), identity.name());
				assertEquals(1, childContents.inventory().stacks().size(), identity.name());
				assertEquals(63, childContents.inventory().stacks().getFirst().getCount(), identity.name());
				assertEquals(repositoryRevision, StorageWrapperRepository.getWrapperCacheChangeCounter(), identity.name());
				if (identity == ChildIdentity.LINKED) {
					assertEquals(1, ClientLinkedStorageContents.getContents(group).orElseThrow().contents().inventory().stacks().size());
				}
			} finally {
				fixture.data.removeBackpackContents(childUuid);
				ClientLinkedStorageContents.clear();
				Config.SERVER.inceptionUpgrade.upgradesUseInventoriesOfBackpacksInBackpack.set(previous);
			}
		}
	}

	@ParameterizedTest
	@EnumSource(MalformedHostDescriptor.class)
	void createPreviewFailsClosedForMalformedLinkedHostDescriptors(MalformedHostDescriptor malformed) {
		try (Fixture fixture = new Fixture()) {
			UUID group = UUID.randomUUID();
			ClientLinkedStorageContents.updateContents(group, 1, contents(63), Component.literal("Linked"), 27, 0, 0);
			ItemStack backpack = backpack(null);
			backpack.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(group, UUID.randomUUID()));
			CompoundTag descriptor = new CompoundTag();
			descriptor.putString(LinkedStorageHostDescriptor.FACTORY_ID_TAG,
					malformed == MalformedHostDescriptor.INVALID_FACTORY_ID ? "Invalid identifier!" : BackpackLinkedStorageHostWrapper.FACTORY_ID.toString());
			if (malformed != MalformedHostDescriptor.MISSING_CARRIER) {
				descriptor.put(LinkedStorageHostDescriptor.VIRTUAL_CARRIER_TAG, new CompoundTag());
			}
			ClientLinkedStorageContents.updateHostDescriptor(group, descriptor);

			IBackpackWrapper preview = BackpackWrapper.createPreview(backpack);

			assertSame(IBackpackWrapper.Noop.INSTANCE, preview);
		}
	}

	@Test
	void createPreviewAcceptsTheSupportedMaximumBackpackLayout() {
		try (Fixture fixture = new Fixture()) {
			UUID group = UUID.randomUUID();
			updateLinkedContents(group, 1, contents(63), Config.Server.BackpackConfig.MAX_INVENTORY_SLOTS, Config.Server.BackpackConfig.MAX_UPGRADE_SLOTS, 0);
			ItemStack carrier = backpack(null);
			carrier.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(group, UUID.randomUUID()));

			IBackpackWrapper preview = BackpackWrapper.createPreview(carrier);

			assertEquals(Config.Server.BackpackConfig.MAX_INVENTORY_SLOTS, preview.getInventoryHandler().size());
			assertEquals(Config.Server.BackpackConfig.MAX_UPGRADE_SLOTS, preview.getUpgradeHandler().size());
			assertEquals(63, preview.getInventoryHandler().getStackInSlot(0).getCount());
		}
	}

	@ParameterizedTest(name = "{0}")
	@MethodSource("invalidOrdinaryLayouts")
	void createPreviewRejectsInvalidOrdinaryLayouts(OrdinaryLayoutParams params) {
		try (Fixture fixture = new Fixture()) {
			fixture.data.setBackpackContents(fixture.uuid, contents(63));
			ItemStack carrier = invalidOrdinaryBackpack(fixture, params);
			ItemStack before = carrier.copy();

			IBackpackWrapper preview = BackpackWrapper.createPreview(carrier);

			assertSame(IBackpackWrapper.Noop.INSTANCE, preview);
			assertEquals(before.getComponentsPatch(), carrier.getComponentsPatch());
		}
	}

	@ParameterizedTest(name = "{0}")
	@MethodSource("invalidOrdinaryLayouts")
	void getItemStashableRejectsInvalidOrdinaryLayouts(OrdinaryLayoutParams params) {
		try (Fixture fixture = new Fixture()) {
			fixture.data.setBackpackContents(fixture.uuid, contents(63));
			ItemStack carrier = invalidOrdinaryBackpack(fixture, params);
			ItemStack before = carrier.copy();

			StashResult result = ((BackpackItem) carrier.getItem()).getItemStashable(RegistryAccess.EMPTY, carrier, stone(1));

			assertEquals(StashResult.NO_SPACE, result);
			assertEquals(before.getComponentsPatch(), carrier.getComponentsPatch());
		}
	}

	private static ItemStack invalidOrdinaryBackpack(Fixture fixture, OrdinaryLayoutParams params) {
		ItemStack carrier = backpack(params.stored() ? fixture.uuid : null);
		carrier.set(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, params.layout().inventorySlots());
		carrier.set(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS, params.layout().upgradeSlots());
		carrier.set(ModDataComponents.COLUMNS_TAKEN, params.layout().carrierColumnsTaken());
		return carrier;
	}

	private static Stream<OrdinaryLayoutParams> invalidOrdinaryLayouts() {
		return Stream.of(new InvalidBackpackLayout("negative inventory", -1, 1, 0, 0),
				new InvalidBackpackLayout("oversized inventory", Integer.MAX_VALUE, 1, 0, 0), new InvalidBackpackLayout("negative upgrades", 27, -1, 0, 0),
				new InvalidBackpackLayout("oversized upgrades", 27, Integer.MAX_VALUE, 0, 0), new InvalidBackpackLayout("negative columns", 27, 1, 0, -1),
				new InvalidBackpackLayout("overflowing columns", 27, 1, 0, Integer.MAX_VALUE))
				.flatMap(layout -> Stream.of(new OrdinaryLayoutParams(layout, false), new OrdinaryLayoutParams(layout, true)));
	}

	@ParameterizedTest
	@EnumSource(value = ChildIdentity.class, names = {"STORED", "LINKED"})
	void createPreviewRejectsBackingUpgradesBeyondTheDeclaredCapacity(ChildIdentity identity) {
		try (Fixture fixture = new Fixture()) {
			ContainerContents source = contents(63);
			source.upgrades().stacks().add(ItemStack.EMPTY);
			source.upgrades().stacks().add(ItemStack.EMPTY);
			fixture.data.setBackpackContents(fixture.uuid, source);
			ItemStack carrier = backingUpgradeCarrier(fixture, source, identity);

			IBackpackWrapper preview = BackpackWrapper.createPreview(carrier);

			assertSame(IBackpackWrapper.Noop.INSTANCE, preview);
			assertEquals(2, source.upgrades().stacks().size());
			assertEquals(63, source.inventory().stacks().getFirst().getCount());
		}
	}

	@ParameterizedTest
	@EnumSource(value = ChildIdentity.class, names = {"STORED", "LINKED"})
	void getItemStashableRejectsBackingUpgradesBeyondTheDeclaredCapacity(ChildIdentity identity) {
		try (Fixture fixture = new Fixture()) {
			ContainerContents source = contents(63);
			source.upgrades().stacks().add(ItemStack.EMPTY);
			source.upgrades().stacks().add(ItemStack.EMPTY);
			fixture.data.setBackpackContents(fixture.uuid, source);
			ItemStack carrier = backingUpgradeCarrier(fixture, source, identity);

			StashResult result = ((BackpackItem) carrier.getItem()).getItemStashable(RegistryAccess.EMPTY, carrier, stone(1));

			assertEquals(StashResult.NO_SPACE, result);
			assertEquals(2, source.upgrades().stacks().size());
			assertEquals(63, source.inventory().stacks().getFirst().getCount());
		}
	}

	private static ItemStack backingUpgradeCarrier(Fixture fixture, ContainerContents source, ChildIdentity identity) {
		if (identity == ChildIdentity.STORED) {
			ItemStack carrier = backpack(fixture.uuid);
			carrier.set(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS, 1);
			return carrier;
		}
		UUID group = UUID.randomUUID();
		updateLinkedContents(group, 1, source, 27, 1, 0);
		ItemStack carrier = backpack(null);
		carrier.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(group, UUID.randomUUID()));
		return carrier;
	}

	@Test
	void getHeightRequestsAnUnavailableLinkedBackpack() {
		try (LinkedTooltipFixture fixture = new LinkedTooltipFixture()) {
			fixture.atTime(100);

			fixture.firstTooltip.getHeight(fixture.font);

			assertEquals(List.of(fixture.firstGroup), fixture.outbound);
			assertEquals(100, fixture.firstTooltip.requestTime());
		}
	}

	@Test
	void getHeightKeepsThePollingTimeWhenTheLinkedHostArrives() {
		try (LinkedTooltipFixture fixture = new LinkedTooltipFixture()) {
			fixture.atTime(100);
			fixture.firstTooltip.getHeight(fixture.font);
			updateLinkedContents(fixture.firstGroup, 1, contents(63), 27, 0, 0);
			fixture.atTime(110);

			fixture.firstTooltip.getHeight(fixture.font);

			assertEquals(List.of(fixture.firstGroup), fixture.outbound);
			assertEquals(100, fixture.firstTooltip.requestTime());
		}
	}

	@Test
	void getHeightKeepsThePollingTimeWhenTheLinkedHostDisappears() {
		try (LinkedTooltipFixture fixture = new LinkedTooltipFixture()) {
			updateLinkedContents(fixture.firstGroup, 1, contents(63), 27, 0, 0);
			fixture.atTime(121);
			fixture.firstTooltip.getHeight(fixture.font);
			ClientLinkedStorageContents.updateHostDescriptor(fixture.firstGroup, new CompoundTag());
			fixture.atTime(125);

			fixture.firstTooltip.getHeight(fixture.font);

			assertEquals(List.of(fixture.firstGroup), fixture.outbound);
			assertEquals(121, fixture.firstTooltip.requestTime());
		}
	}

	@Test
	void getHeightRequestsMissingLinkedContentsAfterThePollingInterval() {
		try (LinkedTooltipFixture fixture = new LinkedTooltipFixture()) {
			updateLinkedContents(fixture.firstGroup, 1, contents(63), 27, 0, 0);
			fixture.atTime(121);
			fixture.firstTooltip.getHeight(fixture.font);
			ClientLinkedStorageContents.updateHostDescriptor(fixture.firstGroup, new CompoundTag());
			fixture.atTime(142);

			fixture.firstTooltip.getHeight(fixture.font);

			assertEquals(List.of(fixture.firstGroup, fixture.firstGroup), fixture.outbound);
			assertEquals(142, fixture.firstTooltip.requestTime());
		}
	}

	@Test
	void getItemStashableRejectsAnUnavailableLinkedBackpackWithoutRequestingContents() {
		try (LinkedTooltipFixture fixture = new LinkedTooltipFixture()) {
			long previousRequestTime = fixture.firstTooltip.requestTime();

			StashResult result = ((BackpackItem) fixture.first.getItem()).getItemStashable(RegistryAccess.EMPTY, fixture.first, stone(1));

			assertEquals(StashResult.NO_SPACE, result);
			assertTrue(fixture.outbound.isEmpty());
			assertEquals(previousRequestTime, fixture.firstTooltip.requestTime());
		}
	}

	@Test
	void getInventoryForUpgradeProcessingKeepsLinkedInceptionPreviewsOutOfLiveWrapperInvalidation() {
		try (Fixture fixture = new Fixture()) {
			UUID group = UUID.randomUUID();
			ItemStack child = backpack(fixture.uuid);
			fixture.data.setBackpackContents(fixture.uuid, contents(63));
			ContainerContents parent = inceptionContents(child);
			updateLinkedContents(group, 1, parent, 27, 1, 0);
			ItemStack carrier = backpack(null);
			carrier.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(group, UUID.randomUUID()));
			IStorageWrapper live = mock(IStorageWrapper.class);
			StorageWrapperRepository.registerStorageWrapper(group, live);
			boolean previous = Config.SERVER.inceptionUpgrade.upgradesUseInventoriesOfBackpacksInBackpack.get();
			long repositoryRevision = StorageWrapperRepository.getWrapperCacheChangeCounter();
			long previewRevision = ClientLinkedStorageContents.getPreviewRevision(group);
			try {
				Config.SERVER.inceptionUpgrade.upgradesUseInventoriesOfBackpacksInBackpack.set(true);
				IBackpackWrapper preview = BackpackItemClient.getPreview(carrier);
				preview.getInventoryForUpgradeProcessing();

				verify(live, never()).onContentsUpdated();
				assertEquals(repositoryRevision, StorageWrapperRepository.getWrapperCacheChangeCounter());
				assertEquals(previewRevision, ClientLinkedStorageContents.getPreviewRevision(group));
				assertEquals(1, ClientLinkedStorageContents.getContents(group).orElseThrow().contents().inventory().stacks().size());
				assertEquals(63, fixture.data.getBackpackContents(fixture.uuid).orElseThrow().inventory().stacks().getFirst().getCount());
			} finally {
				Config.SERVER.inceptionUpgrade.upgradesUseInventoriesOfBackpacksInBackpack.set(previous);
			}
		}
	}

	@ParameterizedTest
	@EnumSource(value = ChildIdentity.class, names = {"STORED", "LINKED"})
	void getPreviewRefreshesOnlyTheInceptionChildWhoseContentsChanged(ChildIdentity identity) {
		try (Fixture fixture = new Fixture()) {
			UUID childUuid = UUID.randomUUID();
			UUID stableUuid = UUID.randomUUID();
			UUID group = UUID.randomUUID();
			boolean previous = Config.SERVER.inceptionUpgrade.upgradesUseInventoriesOfBackpacksInBackpack.get();
			Config.SERVER.inceptionUpgrade.upgradesUseInventoriesOfBackpacksInBackpack.set(true);
			try {
				ContainerContents stableContents = spy(contents(63));
				fixture.data.setBackpackContents(stableUuid, stableContents);
				fixture.data.setBackpackContents(childUuid, contents(63));
				updateLinkedContents(group, 1, contents(63), 27, 0, 0);
				ItemStack child = backpack(identity == ChildIdentity.LINKED ? null : childUuid);
				if (identity == ChildIdentity.LINKED) {
					child.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(group, UUID.randomUUID()));
				}
				fixture.data.setBackpackContents(fixture.uuid, inceptionContents(child, backpack(stableUuid)));
				ItemStack carrier = backpack(fixture.uuid);
				IBackpackWrapper preview = BackpackItemClient.getPreview(carrier);
				ITrackedContentsItemResourceHandler handler = preview.getInventoryForUpgradeProcessing();
				int childStart = preview.getInventoryHandler().size();
				assertEquals(63, handler.getStackInSlot(childStart).getCount());
				long parentRevision = fixture.data.getContentsRevision(fixture.uuid);
				int stableChildStart = childStart + BackpackWrapper.createPreview(child).getInventoryHandler().size();

				if (identity == ChildIdentity.LINKED) {
					updateLinkedContents(group, 2, contents(62), 27, 0, 0);
				} else {
					BackpackContentsPayload.handlePayload(new BackpackContentsPayload(childUuid, contents(62)), mock(IPayloadContext.class));
				}

				assertSame(preview, BackpackItemClient.getPreview(carrier));
				assertEquals(parentRevision, fixture.data.getContentsRevision(fixture.uuid));
				assertEquals(62, handler.getStackInSlot(childStart).getCount());
				assertEquals(63, handler.getStackInSlot(stableChildStart).getCount());
				verify(stableContents, times(1)).copy();
				fixture.data.removeBackpackContents(stableUuid);
			} finally {
				fixture.data.removeBackpackContents(childUuid);
				fixture.data.removeBackpackContents(stableUuid);
				Config.SERVER.inceptionUpgrade.upgradesUseInventoriesOfBackpacksInBackpack.set(previous);
			}
		}
	}

	@Test
	void createPreviewRejectsLinkedContentsWithoutAHostDescriptor() {
		try (Fixture fixture = new Fixture()) {
			UUID group = UUID.randomUUID();
			ItemStack endpoint = backpack(null);
			endpoint.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(group, UUID.randomUUID()));
			ContainerContents source = contents(63);
			ClientLinkedStorageContents.updateContents(group, 1, source, Component.literal("Linked"), 27, 0, 0);
			IBackpackWrapper preview = BackpackWrapper.createPreview(endpoint);

			assertSame(IBackpackWrapper.Noop.INSTANCE, preview);
		}
	}

	@ParameterizedTest(name = "{0}")
	@MethodSource("invalidLinkedLayouts")
	void createPreviewRejectsInvalidLinkedLayouts(InvalidBackpackLayout layout) {
		try (Fixture fixture = new Fixture()) {
			ContainerContents source = contents(63);
			ItemStack endpoint = invalidLinkedBackpack(layout, source);

			IBackpackWrapper preview = BackpackWrapper.createPreview(endpoint);

			assertSame(IBackpackWrapper.Noop.INSTANCE, preview);
			assertEquals(63, source.inventory().stacks().getFirst().getCount());
		}
	}

	@ParameterizedTest(name = "{0}")
	@MethodSource("invalidLinkedLayouts")
	void getItemStashableRejectsInvalidLinkedLayouts(InvalidBackpackLayout layout) {
		try (Fixture fixture = new Fixture()) {
			ContainerContents source = contents(63);
			ItemStack endpoint = invalidLinkedBackpack(layout, source);

			StashResult result = ((BackpackItem) endpoint.getItem()).getItemStashable(RegistryAccess.EMPTY, endpoint, stone(1));

			assertEquals(StashResult.NO_SPACE, result);
			assertEquals(63, source.inventory().stacks().getFirst().getCount());
		}
	}

	private static ItemStack invalidLinkedBackpack(InvalidBackpackLayout layout, ContainerContents source) {
		UUID group = UUID.randomUUID();
		ItemStack endpoint = backpack(null);
		endpoint.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(group, UUID.randomUUID()));
		ClientLinkedStorageContents.updateContents(group, 1, source, Component.literal("Linked"), layout.inventorySlots(), layout.upgradeSlots(),
				layout.columnsTaken());
		ItemStack carrier = backpack(null);
		carrier.set(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, layout.inventorySlots());
		carrier.set(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS, layout.upgradeSlots());
		carrier.set(ModDataComponents.COLUMNS_TAKEN, layout.carrierColumnsTaken());
		ClientLinkedStorageContents.updateHostDescriptor(group, hostDescriptor(carrier));
		return endpoint;
	}

	private static Stream<InvalidBackpackLayout> invalidLinkedLayouts() {
		return Stream.of(new InvalidBackpackLayout("negative inventory", -1, 0, 0, 0), new InvalidBackpackLayout("empty inventory", 0, 0, 0, 0),
				new InvalidBackpackLayout("oversized inventory", Config.Server.BackpackConfig.MAX_INVENTORY_SLOTS + 1, 0, 0, 0),
				new InvalidBackpackLayout("integer-max inventory", Integer.MAX_VALUE, 0, 0, 0), new InvalidBackpackLayout("negative upgrades", 27, -1, 0, 0),
				new InvalidBackpackLayout("oversized upgrades", 27, Config.Server.BackpackConfig.MAX_UPGRADE_SLOTS + 1, 0, 0),
				new InvalidBackpackLayout("negative columns", 27, 0, -1, 0), new InvalidBackpackLayout("no usable columns", 27, 0, 9, 0),
				new InvalidBackpackLayout("overflowing columns", 27, 0, Integer.MAX_VALUE, 0),
				new InvalidBackpackLayout("negative usable capacity", 1, 0, 2, 0), new InvalidBackpackLayout("negative carrier columns", 27, 0, 0, -1),
				new InvalidBackpackLayout("overflowing carrier columns", 27, 0, 0, Integer.MAX_VALUE));
	}

	private static ItemStack linkedBackpack(UUID group) {
		ItemStack backpack = backpack(null);
		backpack.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(group, UUID.randomUUID()));
		return backpack;
	}

	private static ItemStack backpackWithEmptyHostDescriptor() {
		UUID group = UUID.randomUUID();
		ClientLinkedStorageContents.updateContents(group, 1, contents(63), Component.literal("Linked"), 1, 0, 0);
		ClientLinkedStorageContents.updateHostDescriptor(group, new CompoundTag());
		return linkedBackpack(group);
	}

	private enum ReceivedCarrier {
		MISSING_ITEM, UNKNOWN_ITEM, NON_BACKPACK_ITEM;

		private Tag tag() {
			return switch (this) {
				case MISSING_ITEM -> new CompoundTag();
				case UNKNOWN_ITEM -> {
					CompoundTag tag = new CompoundTag();
					tag.putString("id", "sophisticatedbackpacks:missing_item");
					yield tag;
				}
				case NON_BACKPACK_ITEM -> ItemStack.CODEC.encodeStart(NbtOps.INSTANCE, stone(1)).getOrThrow();
			};
		}
	}

	private enum GroupPollingBoundary {
		EARLY_INTERVAL_LIMIT(0, 10, 20, 1, 10, false), EARLY_INTERVAL_ELAPSED(0, 10, 21, 2, 21, false), RETURN_WITH_NEW_COMPONENT(100, 100, 100, 1, 100,
				true), ELAPSED_WITH_NEW_COMPONENT(100, 100, 121, 2, 121, true);

		private final long firstTick;
		private final long secondTick;
		private final long tick;
		private final int firstGroupRequests;
		private final long lastRequestTime;
		private final boolean newComponent;

		GroupPollingBoundary(long firstTick, long secondTick, long tick, int firstGroupRequests, long lastRequestTime, boolean newComponent) {
			this.firstTick = firstTick;
			this.secondTick = secondTick;
			this.tick = tick;
			this.firstGroupRequests = firstGroupRequests;
			this.lastRequestTime = lastRequestTime;
			this.newComponent = newComponent;
		}

		private List<UUID> expectedRequests(UUID first, UUID second) {
			return firstGroupRequests == 1 ? List.of(first, second) : List.of(first, second, first);
		}
	}

	private record InvalidBackpackLayout(String name, int inventorySlots, int upgradeSlots, int columnsTaken, int carrierColumnsTaken) {
		@Override
		public String toString() {
			return name;
		}
	}

	private record OrdinaryLayoutParams(InvalidBackpackLayout layout, boolean stored) {
		@Override
		public String toString() {
			return layout.name() + (stored ? " / stored" : " / new");
		}
	}

	private enum ChildIdentity {
		STORED, MISSING, LINKED
	}

	private enum MalformedHostDescriptor {
		INVALID_FACTORY_ID, MISSING_CARRIER, INVALID_CARRIER
	}

	private static void updateLinkedContents(UUID group, long revision, ContainerContents contents, int inventorySlots, int upgradeSlots, int columnsTaken) {
		ClientLinkedStorageContents.updateContents(group, revision, contents, Component.literal("Linked"), inventorySlots, upgradeSlots, columnsTaken);
		ItemStack carrier = backpack(null);
		carrier.set(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, inventorySlots);
		carrier.set(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS, upgradeSlots);
		ClientLinkedStorageContents.updateHostDescriptor(group, hostDescriptor(carrier));
	}

	private static CompoundTag hostDescriptor(ItemStack carrier) {
		CompoundTag descriptor = new CompoundTag();
		descriptor.putString(LinkedStorageHostDescriptor.FACTORY_ID_TAG, BackpackLinkedStorageHostWrapper.FACTORY_ID.toString());
		descriptor.put(LinkedStorageHostDescriptor.VIRTUAL_CARRIER_TAG, ItemStack.CODEC.encodeStart(NbtOps.INSTANCE, carrier).getOrThrow());
		return descriptor;
	}

	private static ContainerContents inceptionContents(ItemStack... children) {
		ContainerContents contents = new ContainerContents();
		contents.inventory().resize(children.length);
		for (int slot = 0; slot < children.length; slot++) {
			contents.inventory().stacks().set(slot, children[slot]);
		}
		ItemStack inception = new ItemStack(ModItems.INCEPTION_UPGRADE.get());
		inception.set(DataComponents.MAX_STACK_SIZE, 1);
		contents.upgrades().stacks().add(inception);
		return contents;
	}

	private static ItemStack backpack(@Nullable UUID uuid) {
		ItemStack stack = new ItemStack(ModItems.BACKPACK.get());
		stack.set(DataComponents.MAX_STACK_SIZE, 1);
		if (uuid != null) {
			stack.set(ModCoreDataComponents.STORAGE_UUID, uuid);
		}
		return stack;
	}

	private static ItemStack stone(int count) {
		ItemStack stack = new ItemStack(Items.STONE, count);
		stack.set(DataComponents.MAX_STACK_SIZE, 64);
		return stack;
	}

	private static ContainerContents contents(int count) {
		ContainerContents contents = new ContainerContents();
		contents.inventory().resize(1);
		contents.inventory().stacks().set(0, stone(count));
		return contents;
	}

	private enum PollingBoundary {
		AT_INTERVAL_LIMIT(120, 1, 100), AFTER_INTERVAL_LIMIT(121, 2, 121);

		private final long tick;
		private final int requestCount;
		private final long lastRequestTime;

		PollingBoundary(long tick, int requestCount, long lastRequestTime) {
			this.tick = tick;
			this.requestCount = requestCount;
			this.lastRequestTime = lastRequestTime;
		}
	}

	private static class OrdinaryTooltipFixture implements AutoCloseable {
		private final Fixture context = new Fixture();
		private final MockedStatic<ItemStackReference> references = mockStatic(ItemStackReference.class);
		private final MockedStatic<ClientPacketDistributor> packets = mockStatic(ClientPacketDistributor.class);
		private final ItemStackReference reference = new ItemStackReference(ItemStackReference.PLAYER_INVENTORY, 0, "", "");
		private final ItemStack backpack = backpack(context.uuid);
		private final TestTooltip tooltip = new TestTooltip(backpack);
		private final Font font = mock(Font.class);
		private final List<CustomPacketPayload> outbound = new ArrayList<>();
		private final long previousRequestTime = tooltip.requestTime();

		private OrdinaryTooltipFixture() {
			context.data.setBackpackContents(context.uuid, contents(63));
			tooltip.forwardRequests = true;
			references.when(() -> ItemStackReference.find(eq(context.minecraft.player), any(ItemStack.class))).thenReturn(Optional.of(reference));
			packets.when(() -> ClientPacketDistributor.sendToServer(any(CustomPacketPayload.class))).thenAnswer(invocation -> {
				outbound.add(invocation.getArgument(0));
				return null;
			});
		}

		private void atTime(long tick) {
			when(context.minecraft.level.getGameTime()).thenReturn(tick);
		}

		private RequestBackpackInventoryContentsPayload expectedRequest() {
			return new RequestBackpackInventoryContentsPayload(context.uuid, reference);
		}

		@Override
		public void close() {
			try {
				tooltip.requestTime(previousRequestTime);
			} finally {
				try {
					packets.close();
				} finally {
					try {
						references.close();
					} finally {
						context.close();
					}
				}
			}
		}
	}

	private static class LinkedTooltipFixture implements AutoCloseable {
		private final Fixture context = new Fixture();
		private final MockedStatic<BackpackItemClient> client = mockStatic(BackpackItemClient.class, CALLS_REAL_METHODS);
		private final UUID firstGroup = UUID.randomUUID();
		private final UUID secondGroup = UUID.randomUUID();
		private final ItemStack first = linkedBackpack(firstGroup);
		private final ItemStack second = linkedBackpack(secondGroup);
		private final TestTooltip firstTooltip = new TestTooltip(first);
		private final TestTooltip secondTooltip = new TestTooltip(second);
		private final Font font = mock(Font.class);
		private final List<UUID> outbound = new ArrayList<>();
		private final long previousRequestTime = firstTooltip.requestTime();

		private LinkedTooltipFixture() {
			firstTooltip.forwardRequests = true;
			secondTooltip.forwardRequests = true;
			client.when(() -> BackpackItemClient.sendContentsRequest(any(ItemStack.class), any(UUID.class))).thenAnswer(invocation -> {
				outbound.add(invocation.getArgument(1));
				return null;
			});
		}

		private void atTime(long tick) {
			when(context.minecraft.level.getGameTime()).thenReturn(tick);
		}

		@Override
		public void close() {
			try {
				firstTooltip.requestTime(previousRequestTime);
			} finally {
				try {
					client.close();
				} finally {
					context.close();
				}
			}
		}
	}

	private static class Fixture implements AutoCloseable {
		private final MockedStatic<Minecraft> singleton = mockStatic(Minecraft.class);
		private final MockedStatic<FMLEnvironment> environment = mockStatic(FMLEnvironment.class);
		private final BackpackStorage data = BackpackStorage.get();
		private final UUID uuid = UUID.randomUUID();
		private final Minecraft minecraft = mock(Minecraft.class);

		private Fixture() {
			environment.when(FMLEnvironment::getDist).thenReturn(Dist.CLIENT);
			minecraft.level = mock(ClientLevel.class);
			minecraft.player = mock(LocalPlayer.class);
			when(minecraft.player.level()).thenReturn(minecraft.level);
			when(minecraft.isSameThread()).thenReturn(true);
			singleton.when(Minecraft::getInstance).thenReturn(minecraft);
		}

		@Override
		public void close() {
			try {
				data.removeBackpackContents(uuid);
				BackpackItemClient.clearPreviews();
				ClientLinkedStorageContents.clear();
			} finally {
				try {
					environment.close();
				} finally {
					singleton.close();
				}
			}
		}
	}

	private static class TestTooltip extends ClientBackpackContentsTooltip {
		private final List<UUID> requests = new ArrayList<>();
		private boolean forwardRequests;
		private int redraws;
		private TestTooltip(ItemStack backpack) {
			super(new BackpackItem.BackpackContentsTooltip(backpack));
		}

		private IStorageWrapper wrapper() {
			return getTooltipStorageWrapper();
		}

		@Override
		protected boolean shouldRefreshContents() {
			if (super.shouldRefreshContents()) {
				redraws++;
			}
			setShouldRefreshContents(false);
			return false;
		}

		@Override
		protected void sendInventorySyncRequest(UUID uuid) {
			if (forwardRequests) {
				super.sendInventorySyncRequest(uuid);
			}
			requests.add(uuid);
		}

		private long requestTime() {
			return getLastRequestTime();
		}

		private void requestTime(long time) {
			setLastRequestTime(time);
		}
	}
}
