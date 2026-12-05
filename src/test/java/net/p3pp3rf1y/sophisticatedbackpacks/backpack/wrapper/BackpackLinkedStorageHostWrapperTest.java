package net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper;

import com.electronwill.nightconfig.core.CommentedConfig;
import net.minecraft.SharedConstants;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.GlobalPos;
import net.minecraft.core.NonNullList;
import net.minecraft.core.RegistryAccess;
import net.minecraft.core.component.DataComponents;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.ListTag;
import net.minecraft.network.chat.Component;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.server.Bootstrap;
import net.minecraft.server.MinecraftServer;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.server.players.PlayerList;
import net.minecraft.util.RandomSource;
import net.minecraft.world.SimpleContainer;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.inventory.AbstractContainerMenu;
import net.minecraft.world.inventory.InventoryMenu;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.item.component.CustomData;
import net.minecraft.world.item.crafting.*;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.material.Fluids;
import net.minecraft.world.phys.Vec3;
import net.neoforged.fml.config.IConfigSpec;
import net.neoforged.fml.config.ModConfig;
import net.neoforged.neoforge.common.ModConfigSpec;
import net.neoforged.neoforge.energy.IEnergyStorage;
import net.neoforged.neoforge.fluids.FluidStack;
import net.neoforged.neoforge.fluids.capability.IFluidHandler;
import net.neoforged.neoforge.fluids.capability.IFluidHandlerItem;
import net.neoforged.neoforge.items.IItemHandlerModifiable;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackBlockEntity;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackStorage;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackTemplateStorage;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackTemplates;
import net.p3pp3rf1y.sophisticatedbackpacks.common.gui.BackpackContainer;
import net.p3pp3rf1y.sophisticatedbackpacks.common.gui.BackpackContext;
import net.p3pp3rf1y.sophisticatedbackpacks.common.gui.IContextAwareContainer;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.BackpackDyeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.BackpackUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.settings.BackpackMainSettingsCategory;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.mobcatcher.CapturedMob;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.mobcatcher.MobCatcherHandler;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.mobcatcher.MobCatcherStorage;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.mobcatcher.MobCatcherUpgradeWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagDeployment;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagService;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeWrapper;
import net.p3pp3rf1y.sophisticatedcore.api.IDiscHandler;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageFluidHandler;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.inventory.InventoryHandler;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.*;
import net.p3pp3rf1y.sophisticatedcore.renderdata.RenderInfo;
import net.p3pp3rf1y.sophisticatedcore.renderdata.TankPosition;
import net.p3pp3rf1y.sophisticatedcore.settings.SettingsHandler;
import net.p3pp3rf1y.sophisticatedcore.settings.itemdisplay.ItemDisplaySettingsCategory;
import net.p3pp3rf1y.sophisticatedcore.settings.memory.MemorySettingsCategory;
import net.p3pp3rf1y.sophisticatedcore.upgrades.IRenderedBatteryUpgrade;
import net.p3pp3rf1y.sophisticatedcore.upgrades.IRenderedTankUpgrade;
import net.p3pp3rf1y.sophisticatedcore.upgrades.ITickableUpgrade;
import net.p3pp3rf1y.sophisticatedcore.upgrades.UpgradeHandler;
import net.p3pp3rf1y.sophisticatedcore.upgrades.jukebox.DiscHandlerRegistry;
import net.p3pp3rf1y.sophisticatedcore.upgrades.jukebox.IJukeboxPlaybackLocationProvider;
import net.p3pp3rf1y.sophisticatedcore.upgrades.jukebox.JukeboxPlaybackLocation;
import net.p3pp3rf1y.sophisticatedcore.upgrades.jukebox.JukeboxUpgradeWrapper;
import net.p3pp3rf1y.sophisticatedcore.util.RegistryHelper;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;
import org.mockito.Mockito;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.nio.file.Path;
import java.util.List;
import java.util.Optional;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.*;

class BackpackLinkedStorageHostWrapperTest {
	private static final RegistryAccess REGISTRY_ACCESS = RegistryAccess.fromRegistryOfRegistries(BuiltInRegistries.REGISTRY);

	@BeforeAll
	static void setup() throws ReflectiveOperationException {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
		loadDefaultConfig(Config.SERVER_SPEC);
	}

	@Test
	void reloadFromStorageContentsKeepsBackpackCategoryEditsInTheCurrentRoot() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
		SettingsHandler handler = host.getSettingsHandler();
		MemorySettingsCategory memory = handler.getTypeCategory(MemorySettingsCategory.class);
		ItemDisplaySettingsCategory display = handler.getTypeCategory(ItemDisplaySettingsCategory.class);
		CompoundTag replacement = contents.getContents().copy();
		CompoundTag settings = new CompoundTag();
		settings.putString("preserved", "current-root");
		replacement.put("settings", settings);
		contents.setContents(replacement);

		try (MockedStatic<RegistryHelper> registryHelper = Mockito.mockStatic(RegistryHelper.class, Mockito.CALLS_REAL_METHODS)) {
			registryHelper.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(REGISTRY_ACCESS));
			handler.reloadFromStorageContents(replacement);
			memory.setFilter(0, new ItemStack(Items.DIAMOND));
			display.selectSlot(0);
		}

		assertEquals("current-root", replacement.getCompound("settings").getString("preserved"));
		assertTrue(memory.getSlotFilterStack(0, false).orElseThrow().is(Items.DIAMOND));
		assertEquals(List.of(0), display.getSlots());
		assertSame(memory, handler.getTypeCategory(MemorySettingsCategory.class));
		assertSame(display, handler.getTypeCategory(ItemDisplaySettingsCategory.class));
	}

	@Test
	void setBackpackTemplateCopiesCanonicalRootWithoutLookingUpGroupUuidInBackpackStorage() {
		TestContents contents = new TestContents();
		contents.getContents().putString("marker", "canonical");
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
		IBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		ResourceLocation name = ResourceLocation.fromNamespaceAndPath("test", "linked_template");
		BackpackTemplateStorage templates = Mockito.mock(BackpackTemplateStorage.class);
		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class);
				MockedStatic<BackpackTemplateStorage> templateStorage = Mockito.mockStatic(BackpackTemplateStorage.class)) {
			templateStorage.when(BackpackTemplateStorage::get).thenReturn(templates);

			BackpackTemplates.setBackpackTemplate(name, facade);

			ArgumentCaptor<CompoundTag> data = ArgumentCaptor.forClass(CompoundTag.class);
			Mockito.verify(templates).setBackpackTemplate(Mockito.eq(name), data.capture());
			String exportedMarker = data.getValue().getCompound("backpackContents").getString("marker");
			data.getValue().getCompound("backpackContents").putString("marker", "changed");

			assertEquals("canonical", exportedMarker);
			assertEquals("canonical", contents.getContents().getString("marker"));
			backpackStorage.verifyNoInteractions();
		}
	}

	@Test
	void getBackpackContentsKeepsCapturedMobsCanonicalAcrossFacadesAndHostReconstruction() {
		TestContents contents = new TestContents();
		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class)) {
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
			IBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
			CapturedMob mob = new CapturedMob(UUID.randomUUID(), ResourceLocation.withDefaultNamespace("pig"), new CompoundTag(), 0, 1, 1, 1, false, "Pig", 10,
					10);

			MobCatcherStorage.addCapturedMob(facade, mob);
			BackpackLinkedStorageHostWrapper restored = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));

			assertSame(contents.getContents(), facade.getBackpackContents().orElseThrow());
			assertEquals(List.of(mob), MobCatcherStorage.getCapturedMobs(host));
			assertEquals(List.of(mob), MobCatcherStorage.getCapturedMobs(restored));
			backpackStorage.verifyNoInteractions();
		}
	}

	@Test
	void getBackpackContentsReflectsCapturedMobRemovalFromReconstructedHost() {
		TestContents contents = new TestContents();
		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class)) {
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
			IBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
			CapturedMob mob = new CapturedMob(UUID.randomUUID(), ResourceLocation.withDefaultNamespace("pig"), new CompoundTag(), 0, 1, 1, 1, false, "Pig", 10,
					10);
			MobCatcherStorage.addCapturedMob(facade, mob);
			BackpackLinkedStorageHostWrapper restored = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));

			MobCatcherStorage.removeCapturedMob(restored, mob.id());

			assertTrue(MobCatcherStorage.getCapturedMobs(facade).isEmpty());
			backpackStorage.verifyNoInteractions();
		}
	}

	@Test
	void fillFromTemplateReplacesCanonicalRootThroughBackpackFacadeWithoutOrdinaryStorage() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
		IBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		ResourceLocation name = ResourceLocation.fromNamespaceAndPath("test", "canonical_apply");
		CompoundTag template = new CompoundTag();
		CompoundTag root = new CompoundTag();
		root.putString("marker", "applied");
		template.put("backpackContents", root);
		try (MockedStatic<BackpackTemplates> templates = Mockito.mockStatic(BackpackTemplates.class);
				MockedStatic<BackpackStorage> storage = Mockito.mockStatic(BackpackStorage.class)) {
			templates.when(() -> BackpackTemplates.getBackpackTemplate(name)).thenReturn(Optional.of(template));

			facade.setTemplate(name);
			facade.fillFromTemplate();

			assertEquals("applied", contents.getContents().getString("marker"));
			assertNotSame(root, contents.getContents());
			assertFalse(facade.getBackpack().has(ModDataComponents.TEMPLATE_NAME));
			storage.verifyNoInteractions();
		}
	}

	@Test
	void fillFromTemplateRejectsStorageHostsInsteadOfSilentlyIgnoringFamilyOperations() {
		IStorageWrapper storageHost = Mockito.mock(IStorageWrapper.class);
		Mockito.when(storageHost.getStorageType()).thenReturn("chest");
		IBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), storageHost);

		assertFalse(facade.supportsBackpackContents());
		assertTrue(facade.getBackpackContents().isEmpty());
		assertThrows(IllegalStateException.class, () -> facade.fillFromTemplate());
		assertThrows(IllegalStateException.class, () -> facade.setSlotNumbers(27, 1));
		assertThrows(IllegalStateException.class, () -> facade.copyDataTo(storageHost));
		assertThrows(IllegalStateException.class, () -> facade.fillWithLootAndExtraItems(null, BlockPos.ZERO));
		assertThrows(IllegalStateException.class, () -> facade.setLoot(ResourceLocation.withDefaultNamespace("test"), 1));
		assertThrows(IllegalStateException.class, () -> facade.setTemplate(ResourceLocation.withDefaultNamespace("test")));
	}

	@Test
	void getCapabilityFluidHandlerReturnsPhysicalLinkedEndpoint() {
		ItemStack endpoint = linkedEndpoint(UUID.randomUUID());
		IBackpackWrapper host = Mockito.mock(IBackpackWrapper.class);
		Mockito.when(host.getFluidHandler()).thenReturn(Optional.of(Mockito.mock(IStorageFluidHandler.class)));
		try (MockedStatic<BackpackLinkedStorageResolver> resolver = Mockito.mockStatic(BackpackLinkedStorageResolver.class)) {
			resolver.when(() -> BackpackLinkedStorageResolver.resolveServerCanonicalHost(endpoint)).thenReturn(Optional.of(host));

			IFluidHandlerItem handler = BackpackWrapper.getCapabilityFluidHandler(endpoint).orElseThrow();

			assertSame(endpoint, handler.getContainer());
		}
	}

	@Test
	void getFluidHandlerAndEnergyStoragePersistCanonicalTransfersAndRebindAfterRootReplacement() {
		TestContents contents = new TestContents();
		try (MockedStatic<RegistryHelper> registryHelper = Mockito.mockStatic(RegistryHelper.class, Mockito.CALLS_REAL_METHODS);
				MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class)) {
			registryHelper.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(REGISTRY_ACCESS));
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
			host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
			host.getUpgradeHandler().setStackInSlot(1, new ItemStack(ModItems.BATTERY_UPGRADE.get()));
			IStorageFluidHandler fluid = host.getFluidHandler().orElseThrow();
			IEnergyStorage energy = host.getEnergyStorage().orElseThrow();

			int filled = fluid.fill(new FluidStack(Fluids.WATER, 1000), IFluidHandler.FluidAction.EXECUTE);
			int received = energy.receiveEnergy(100, false);
			int drained = fluid.drain(250, IFluidHandler.FluidAction.EXECUTE).getAmount();
			int extracted = energy.extractEnergy(25, false);
			CompoundTag saved = contents.getContents().copy();
			contents.setContents(saved.copy());
			host.onLinkedStorageContentsChanged();

			assertEquals(1000, filled);
			assertEquals(100, received);
			assertEquals(250, drained);
			assertEquals(25, extracted);
			assertNotSame(fluid, host.getFluidHandler().orElseThrow());
			assertNotSame(energy, host.getEnergyStorage().orElseThrow());
			assertSame(host.getEnergyStorage().orElseThrow(), host.getEnergyStorage().orElseThrow());
			assertEquals(750, host.getFluidHandler().orElseThrow().getFluidInTank(0).getAmount());
			assertEquals(75, host.getEnergyStorage().orElseThrow().getEnergyStored());
			backpackStorage.verifyNoInteractions();
		}
	}

	@Test
	void getFluidHandlerAndEnergyStorageRestoreCanonicalTransfersAfterHostReconstruction() {
		TestContents contents = new TestContents();
		try (MockedStatic<RegistryHelper> registryHelper = Mockito.mockStatic(RegistryHelper.class, Mockito.CALLS_REAL_METHODS);
				MockedStatic<BackpackStorage> storage = Mockito.mockStatic(BackpackStorage.class)) {
			registryHelper.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(REGISTRY_ACCESS));
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
			host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
			host.getUpgradeHandler().setStackInSlot(1, new ItemStack(ModItems.BATTERY_UPGRADE.get()));
			host.getFluidHandler().orElseThrow().fill(new FluidStack(Fluids.WATER, 1000), IFluidHandler.FluidAction.EXECUTE);
			host.getFluidHandler().orElseThrow().drain(250, IFluidHandler.FluidAction.EXECUTE);
			host.getEnergyStorage().orElseThrow().receiveEnergy(100, false);
			host.getEnergyStorage().orElseThrow().extractEnergy(25, false);

			BackpackLinkedStorageHostWrapper restarted = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));

			assertEquals(750, restarted.getFluidHandler().orElseThrow().getFluidInTank(0).getAmount());
			assertEquals(75, restarted.getEnergyStorage().orElseThrow().getEnergyStored());
			storage.verifyNoInteractions();
		}
	}

	@Test
	void getFluidHandlerAndEnergyStorageRebindAfterNativeUpgradeRemovalAndReplacement() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
		host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
		host.getUpgradeHandler().setStackInSlot(1, new ItemStack(ModItems.BATTERY_UPGRADE.get()));
		IStorageFluidHandler fluid = host.getFluidHandler().orElseThrow();
		IEnergyStorage energy = host.getEnergyStorage().orElseThrow();

		host.getUpgradeHandler().setStackInSlot(0, ItemStack.EMPTY);
		host.getUpgradeHandler().setStackInSlot(1, ItemStack.EMPTY);
		boolean fluidAbsentAfterRemoval = host.getFluidHandler().isEmpty();
		boolean energyAbsentAfterRemoval = host.getEnergyStorage().isEmpty();
		host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
		host.getUpgradeHandler().setStackInSlot(1, new ItemStack(ModItems.BATTERY_UPGRADE.get()));

		assertTrue(fluidAbsentAfterRemoval);
		assertTrue(energyAbsentAfterRemoval);
		assertNotSame(fluid, host.getFluidHandler().orElseThrow());
		assertNotSame(energy, host.getEnergyStorage().orElseThrow());
		assertSame(host.getFluidHandler().orElseThrow(), host.getFluidHandler().orElseThrow());
		assertSame(host.getEnergyStorage().orElseThrow(), host.getEnergyStorage().orElseThrow());
	}

	@Test
	void onVirtualCarrierChangedRebindsNativeResourcesWithoutLosingCanonicalTransfers() {
		TestContents contents = new TestContents();
		try (MockedStatic<RegistryHelper> registryHelper = Mockito.mockStatic(RegistryHelper.class, Mockito.CALLS_REAL_METHODS)) {
			registryHelper.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(REGISTRY_ACCESS));
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
			host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
			host.getUpgradeHandler().setStackInSlot(1, new ItemStack(ModItems.BATTERY_UPGRADE.get()));
			IStorageFluidHandler fluid = host.getFluidHandler().orElseThrow();
			IEnergyStorage energy = host.getEnergyStorage().orElseThrow();
			fluid.fill(new FluidStack(Fluids.WATER, 1000), IFluidHandler.FluidAction.EXECUTE);
			energy.receiveEnergy(100, false);

			host.onVirtualCarrierChanged((CompoundTag) new ItemStack(ModItems.NETHERITE_BACKPACK.get()).save(REGISTRY_ACCESS, new CompoundTag()));

			assertNotSame(fluid, host.getFluidHandler().orElseThrow());
			assertNotSame(energy, host.getEnergyStorage().orElseThrow());
			assertEquals(1000, host.getFluidHandler().orElseThrow().getFluidInTank(0).getAmount());
			assertEquals(100, host.getEnergyStorage().orElseThrow().getEnergyStored());
		}
	}

	@Test
	void getInventoryHandlerStoresVirtualHostMutationsOnlyInBinding() {
		TestContents contents = new TestContents();
		ItemStack virtualCarrier = new ItemStack(ModItems.BACKPACK.get());

		try (MockedStatic<RegistryHelper> registryHelper = Mockito.mockStatic(RegistryHelper.class, Mockito.CALLS_REAL_METHODS);
				MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class)) {
			registryHelper.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(REGISTRY_ACCESS));
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, virtualCarrier);

			host.getInventoryHandler().setStackInSlot(0, new ItemStack(Items.DIAMOND));
			host.getSettingsHandler().getGlobalSettingsCategory().setSettingValue(BackpackMainSettingsCategory.ANOTHER_PLAYER_CAN_OPEN, false);
			host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.ADVANCED_REFILL_UPGRADE.get()));

			assertTrue(contents.contents().contains(InventoryHandler.INVENTORY_TAG));
			assertTrue(contents.contents().contains(BackpackSettingsHandler.SETTINGS_TAG));
			assertTrue(contents.contents().contains(UpgradeHandler.UPGRADE_INVENTORY_TAG));
			assertTrue(contents.dirtyCount > 0);
			assertEquals(contents.groupId, host.getContentsUuid().orElseThrow());
			assertFalse(virtualCarrier.has(ModCoreDataComponents.STORAGE_UUID));
			backpackStorage.verifyNoInteractions();
		}
	}

	@Test
	void onLinkedStorageContentsChangedRebindsAllContentHandlers() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.BACKPACK.get()));
		InventoryHandler inventory = host.getInventoryHandler();
		BackpackSettingsHandler settings = host.getSettingsHandler();
		UpgradeHandler upgrades = host.getUpgradeHandler();

		contents.setContents(new CompoundTag());
		host.onLinkedStorageContentsChanged();

		assertNotSame(inventory, host.getInventoryHandler());
		assertNotSame(settings, host.getSettingsHandler());
		assertNotSame(upgrades, host.getUpgradeHandler());
	}

	@Test
	void constructorRejectsNonBackpackVirtualCarrier() {
		assertThrows(IllegalArgumentException.class, () -> new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(Items.STICK)));
	}

	@Test
	void linkedStorageBackpackWrapperDelegatesGroupStateAndRetainsPhysicalState() {
		TestContents contents = new TestContents();
		ItemStack physicalStack = new ItemStack(ModItems.BACKPACK.get());
		physicalStack.set(DataComponents.CUSTOM_NAME, Component.literal("Secondary Backpack"));
		BackpackWrapper physicalBackpack = new BackpackWrapper(physicalStack);
		ItemStack primaryStack = new ItemStack(ModItems.BACKPACK.get());
		primaryStack.set(DataComponents.CUSTOM_NAME, Component.literal("Primary Backpack"));
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, primaryStack);
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(physicalBackpack, host);
		int physicalInventorySlots = physicalStack.getOrDefault(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, 0);
		int[] changes = {0};

		facade.setContentsChangeHandler(() -> changes[0]++);
		facade.setColors(0x112233, 0x445566);
		facade.setOpenTabId(4);
		facade.setSlotNumbers(48, 5);
		facade.setContentsUuid(UUID.randomUUID());
		facade.removeContentsUuid();
		facade.removeContentsUUIDTag();
		facade.getInventoryHandler().setStackInSlot(0, new ItemStack(Items.DIAMOND));

		assertSame(host.getInventoryHandler(), facade.getInventoryHandler());
		assertSame(host.getSettingsHandler(), facade.getSettingsHandler());
		assertSame(host.getUpgradeHandler(), facade.getUpgradeHandler());
		assertSame(physicalBackpack.getRenderInfo(), facade.getRenderInfo());
		assertEquals("Primary Backpack", facade.getDisplayName().getString());
		assertEquals(0xFF112233, facade.getMainColor());
		assertEquals(0xFF445566, facade.getAccentColor());
		assertEquals(4, facade.getOpenTabId().orElseThrow());
		assertTrue(host.getOpenTabId().isEmpty());
		assertEquals(48, host.getBackpack().getOrDefault(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, 0));
		assertEquals(physicalInventorySlots, physicalStack.getOrDefault(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, 0));
		assertEquals(contents.groupId, facade.getContentsUuid().orElseThrow());
		assertTrue(facade.getInventoryHandler().getStackInSlot(0).is(Items.DIAMOND));
		assertFalse(physicalStack.has(ModCoreDataComponents.STORAGE_UUID));
		assertEquals(2, changes[0]);
	}

	@Test
	void onVirtualCarrierChangedReflectsPrimaryCarrierTitleInLinkedFacades() {
		try (MockedStatic<RegistryHelper> registryHelper = Mockito.mockStatic(RegistryHelper.class, Mockito.CALLS_REAL_METHODS)) {
			registryHelper.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(REGISTRY_ACCESS));
			ItemStack primary = new ItemStack(ModItems.BACKPACK.get());
			primary.set(DataComponents.CUSTOM_NAME, Component.literal("Original Primary"));
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), primary);
			LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
			ItemStack renamedPrimary = new ItemStack(ModItems.GOLD_BACKPACK.get());
			renamedPrimary.set(DataComponents.CUSTOM_NAME, Component.literal("Renamed Primary"));

			host.onVirtualCarrierChanged((CompoundTag) renamedPrimary.save(REGISTRY_ACCESS, new CompoundTag()));

			assertEquals("Renamed Primary", facade.getDisplayName().getString());
		}
	}

	@Test
	void onCanonicalContentsChangedKeepsFacadeRefreshCallbacksLocal() {
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper first = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		LinkedStorageBackpackWrapper second = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		int[] firstCallbacks = {0};
		int[] secondCallbacks = {0};

		first.setInventorySlotChangeHandler(() -> firstCallbacks[0]++);
		second.setInventorySlotChangeHandler(() -> secondCallbacks[0]++);
		first.onCanonicalContentsChanged();

		assertEquals(1, firstCallbacks[0]);
		assertEquals(0, secondCallbacks[0]);

		second.onCanonicalContentsChanged();

		assertEquals(1, firstCallbacks[0]);
		assertEquals(1, secondCallbacks[0]);
	}

	@Test
	void onCanonicalContentsChangedOnlyRunsProjectionHandlerForPhysicalChanges() {
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		int[] cacheRefreshes = {0};
		int[] projectionRefreshes = {0};

		facade.setInventorySlotChangeHandler(() -> cacheRefreshes[0]++);
		facade.setCanonicalContentsChangedHandler(() -> projectionRefreshes[0]++);
		facade.onCanonicalContentsChanged();
		cacheRefreshes[0] = 0;
		projectionRefreshes[0] = 0;

		host.getInventoryHandler().setStackInSlot(0, new ItemStack(Items.DIAMOND));
		facade.onCanonicalContentsChanged();

		assertEquals(1, cacheRefreshes[0]);
		assertEquals(0, projectionRefreshes[0]);

		host.getRenderInfo().setBatteryRenderInfo(new IRenderedBatteryUpgrade.BatteryRenderInfo(0.5F));
		facade.onCanonicalContentsChanged();

		assertEquals(2, cacheRefreshes[0]);
		assertEquals(1, projectionRefreshes[0]);
	}

	@Test
	void closeUnsubscribesFacadeOnlyOnce() {
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())),
				new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get())));
		int[] unsubscribes = {0};

		facade.setGroupChangeSubscription(() -> unsubscribes[0]++);
		facade.close();
		facade.close();

		assertEquals(1, unsubscribes[0]);
	}

	@Test
	void hasEndpointRetainsFacadeEndpointIdentityWhenPhysicalStackChanges() {
		LinkedStorageEndpointData originalEndpoint = new LinkedStorageEndpointData(UUID.randomUUID(), UUID.randomUUID());
		LinkedStorageEndpointData replacementEndpoint = new LinkedStorageEndpointData(UUID.randomUUID(), UUID.randomUUID());
		ItemStack endpointBackpack = new ItemStack(ModItems.BACKPACK.get());
		endpointBackpack.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, originalEndpoint);
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(endpointBackpack),
				new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get())));

		endpointBackpack.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, replacementEndpoint);

		assertTrue(facade.hasEndpoint(originalEndpoint));
		assertFalse(facade.hasEndpoint(replacementEndpoint));
	}

	@Test
	void setColumnsTakenProjectsCanonicalColumnsToEveryLinkedFacade() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper primary = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		LinkedStorageBackpackWrapper secondary = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.GOLD_BACKPACK.get())), host);
		int initialSlots = host.getInventoryHandler().getSlots();

		primary.setColumnsTaken(3, true);
		primary.onContentsNbtUpdated();
		primary.onCanonicalContentsChanged();
		secondary.onCanonicalContentsChanged();

		assertEquals(3, host.getColumnsTaken());
		assertEquals(3, contents.columnsTaken);
		assertEquals(3, primary.getColumnsTaken());
		assertEquals(3, secondary.getColumnsTaken());
		assertEquals(3, primary.getBackpack().getOrDefault(ModDataComponents.COLUMNS_TAKEN, 0));
		assertEquals(3, secondary.getBackpack().getOrDefault(ModDataComponents.COLUMNS_TAKEN, 0));
		assertEquals(initialSlots - (host.getNumberOfSlotRows() * 3), host.getInventoryHandler().getSlots());
	}

	@Test
	void cloneBackpackStripsLinkedFacadeEndpointIdentity() {
		UUID groupId = UUID.randomUUID();
		ItemStack physicalStack = new ItemStack(ModItems.BACKPACK.get());
		physicalStack.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(groupId, UUID.randomUUID()));
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(physicalStack),
				new BackpackLinkedStorageHostWrapper(new TestContents(groupId), new ItemStack(ModItems.BACKPACK.get())));

		ItemStack clone = facade.cloneBackpack();

		assertEquals(LinkedStorageEndpointStackState.UNLINKED, LinkedStorageStackLifecycle.classifyEndpoint(clone));
		assertNull(clone.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT));
	}

	@Test
	void applyColorsPreservesLinkedBackpackEndpointIdentity() {
		UUID groupId = UUID.randomUUID();
		UUID endpointId = UUID.randomUUID();
		ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
		endpoint.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(groupId, endpointId));
		TestBackpackDyeRecipe recipe = new TestBackpackDyeRecipe();

		recipe.applyColorsForTest(endpoint, List.of(DyeColor.RED), List.of(DyeColor.RED));

		assertEquals(LinkedStorageEndpointStackState.ENDPOINT, LinkedStorageStackLifecycle.classifyEndpoint(endpoint));
		assertEquals(groupId, endpoint.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT).groupId());
		assertEquals(endpointId, endpoint.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT).endpointId());
		assertTrue(endpoint.has(ModCoreDataComponents.MAIN_COLOR));
		assertTrue(endpoint.has(ModCoreDataComponents.ACCENT_COLOR));
	}

	@Test
	void onCanonicalContentsChangedProjectsRenderDataToPhysicalFacade() {
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		CompoundTag renderInfo = new CompoundTag();
		renderInfo.putString("projection", "group-owned");
		host.getBackpack().set(ModCoreDataComponents.RENDER_INFO_TAG, CustomData.of(renderInfo));
		int[] notifications = {0};
		facade.setCanonicalContentsChangedHandler(() -> notifications[0]++);

		facade.onCanonicalContentsChanged();

		assertEquals("group-owned", facade.getRenderInfo().getNbt().getString("projection"));
		assertEquals(1, notifications[0]);
	}

	@Test
	void endpointRenderDataChangesArePromotedToCanonicalHost() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);

		facade.getRenderInfo().setTankRenderInfo(TankPosition.LEFT, new IRenderedTankUpgrade.TankRenderInfo());

		assertTrue(host.getRenderInfo().getTankRenderInfos().containsKey(TankPosition.LEFT));
		assertEquals(1, contents.renderDirtyCount);
	}

	@Test
	void onCanonicalContentsChangedProjectsItemDisplayRenderDataToPhysicalFacade() {
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		host.getInventoryHandler().setStackInSlot(0, new ItemStack(Items.DIAMOND));

		host.getSettingsHandler().getTypeCategory(ItemDisplaySettingsCategory.class).selectSlot(0);
		facade.onCanonicalContentsChanged();

		assertEquals(1, facade.getRenderInfo().getItemDisplayRenderInfo().getDisplayItems().size());
		assertEquals(host.getRenderInfo().getNbt(), facade.getRenderInfo().getNbt());
	}

	@Test
	void fromPhysicalStackReadsProjectedEndpointDisplayDataWithoutResolvingContents() {
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		host.getInventoryHandler().setStackInSlot(0, new ItemStack(Items.DIAMOND));
		host.getSettingsHandler().getTypeCategory(ItemDisplaySettingsCategory.class).selectSlot(0);
		facade.onCanonicalContentsChanged();

		assertEquals(1, BackpackRenderInfo.fromPhysicalStack(facade.getBackpack()).getItemDisplayRenderInfo().getDisplayItems().size());
	}

	@Test
	void fromPhysicalStackReadsProjectedEndpointTankDataWithoutResolvingContents() {
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		host.getRenderInfo().setTankRenderInfo(TankPosition.LEFT, new IRenderedTankUpgrade.TankRenderInfo());
		facade.onCanonicalContentsChanged();

		assertTrue(BackpackRenderInfo.fromPhysicalStack(facade.getBackpack()).getTankRenderInfos().containsKey(TankPosition.LEFT));
	}

	@Test
	void onCanonicalContentsChangedProjectsSleepingBagRollChangesToBothPhysicalEndpoints() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper primary = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		LinkedStorageBackpackWrapper secondary = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.IRON_BACKPACK.get())), host);
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, BlockPos.ZERO), BlockPos.ZERO.south(2), Direction.SOUTH,
				UUID.randomUUID());
		try (MockedStatic<RegistryHelper> registry = Mockito.mockStatic(RegistryHelper.class, Mockito.CALLS_REAL_METHODS)) {
			registry.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(REGISTRY_ACCESS));
			host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.SLEEPING_UPGRADE.get()));
			SleepingUpgradeWrapper upgrade = SleepingBagService.getUpgrade(host).orElseThrow();

			primary.onCanonicalContentsChanged();
			secondary.onCanonicalContentsChanged();

			assertTrue(SleepingBagService.hasRolledBag(BackpackRenderInfo.fromPhysicalStack(primary.getBackpack())));
			assertTrue(SleepingBagService.hasRolledBag(BackpackRenderInfo.fromPhysicalStack(secondary.getBackpack())));

			int revisionBeforeDeployment = contents.renderDirtyCount;

			upgrade.setDeployment(Optional.of(deployment));
			primary.onCanonicalContentsChanged();
			secondary.onCanonicalContentsChanged();

			assertTrue(contents.renderDirtyCount > revisionBeforeDeployment);
			assertFalse(SleepingBagService.hasRolledBag(BackpackRenderInfo.fromPhysicalStack(primary.getBackpack())));
			assertFalse(SleepingBagService.hasRolledBag(BackpackRenderInfo.fromPhysicalStack(secondary.getBackpack())));

			int revisionBeforePacking = contents.renderDirtyCount;

			upgrade.setDeployment(Optional.empty());
			primary.onCanonicalContentsChanged();
			secondary.onCanonicalContentsChanged();

			assertTrue(contents.renderDirtyCount > revisionBeforePacking);
			assertTrue(SleepingBagService.hasRolledBag(BackpackRenderInfo.fromPhysicalStack(primary.getBackpack())));
			assertTrue(SleepingBagService.hasRolledBag(BackpackRenderInfo.fromPhysicalStack(secondary.getBackpack())));
		}
	}

	@Test
	void synchronizeRenderProjectionProjectsCarriedEndpointRenderDataWithoutOrdinaryWrapper() {
		UUID groupId = UUID.randomUUID();
		ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
		endpoint.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(groupId, UUID.randomUUID()));
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(groupId), new ItemStack(ModItems.BACKPACK.get()));
		CompoundTag renderInfo = new CompoundTag();
		renderInfo.putString("projection", "carried");
		host.getBackpack().set(ModCoreDataComponents.RENDER_INFO_TAG, CustomData.of(renderInfo));
		ServerLevel level = Mockito.mock(ServerLevel.class);
		LinkedStorageGroupsSavedData savedData = Mockito.mock(LinkedStorageGroupsSavedData.class);
		LinkedStorageGroupManager manager = Mockito.mock(LinkedStorageGroupManager.class);

		try (MockedStatic<LinkedStorageGroupsSavedData> groupsSavedData = Mockito.mockStatic(LinkedStorageGroupsSavedData.class)) {
			groupsSavedData.when(() -> LinkedStorageGroupsSavedData.get(level)).thenReturn(savedData);
			Mockito.when(savedData.manager()).thenReturn(manager);
			Mockito.when(manager.isEndpointMember(Mockito.eq(groupId), Mockito.any())).thenReturn(true);
			Mockito.when(manager.resolveVirtualHost(Mockito.any(LinkedStorageEndpointData.class), Mockito.eq(false))).thenReturn(Optional.of(host));
			Mockito.when(manager.getRenderRevision(groupId)).thenReturn(0L, 0L, 1L);

			assertTrue(BackpackLinkedStorageResolver.synchronizeRenderProjection(level, endpoint));
			renderInfo.putString("projection", "not-yet-revised");
			host.getBackpack().set(ModCoreDataComponents.RENDER_INFO_TAG, CustomData.of(renderInfo));
			assertFalse(BackpackLinkedStorageResolver.synchronizeRenderProjection(level, endpoint));
			assertEquals("carried", endpoint.get(ModCoreDataComponents.RENDER_INFO_TAG).copyTag().getString("projection"));
			assertTrue(BackpackLinkedStorageResolver.synchronizeRenderProjection(level, endpoint));
		}

		assertEquals("not-yet-revised", endpoint.get(ModCoreDataComponents.RENDER_INFO_TAG).copyTag().getString("projection"));
		assertEquals(1L, endpoint.get(ModCoreDataComponents.LINKED_STORAGE_RENDER_REVISION));
	}

	@Test
	void getRenderInfoMarksCanonicalBindingRenderDirtyWhenStateChanges() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.BACKPACK.get()));

		host.getRenderInfo().setBatteryRenderInfo(new IRenderedBatteryUpgrade.BatteryRenderInfo(0.5F));

		assertEquals(0, contents.dirtyCount);
		assertEquals(1, contents.renderDirtyCount);
	}

	@Test
	void updateContentsReplacesRoots() {
		UUID groupId = UUID.randomUUID();
		CompoundTag currentContents = new CompoundTag();
		currentContents.putString("current", "value");

		ClientLinkedStorageContents.clear();
		assertTrue(ClientLinkedStorageContents.getContents(groupId).isEmpty());
		ClientLinkedStorageContents.updateContents(groupId, 2, currentContents, Component.literal("Main Backpack"), 36, 4, 0);

		CompoundTag syncedContents = ClientLinkedStorageContents.getContents(groupId).orElseThrow().getContents();
		assertEquals("value", syncedContents.getString("current"));
		assertEquals("Main Backpack", ClientLinkedStorageContents.getGroupName(groupId).orElseThrow().getString());
		ClientLinkedStorageContents.clear();
	}

	@Test
	void getContentsRetainsLastUpdateAfterCacheClear() {
		UUID groupId = UUID.randomUUID();
		CompoundTag contents = new CompoundTag();
		contents.putString("current", "value");

		ClientLinkedStorageContents.clear();
		ClientLinkedStorageContents.updateContents(groupId, 1, contents, Component.literal("Main Backpack"), 36, 4, 2);
		ILinkedStorageContents linkedContents = ClientLinkedStorageContents.getContents(groupId).orElseThrow();
		ClientLinkedStorageContents.clear();

		assertEquals("value", linkedContents.getContents().getString("current"));
		assertEquals(2, linkedContents.getColumnsTaken());
	}

	@Test
	void getGroupNameSharesClientGroupNameAcrossEndpointTooltips() {
		UUID groupId = UUID.randomUUID();

		ClientLinkedStorageContents.clear();
		ClientLinkedStorageContents.updateContents(groupId, 1, new CompoundTag(), Component.literal("Main Backpack"), 36, 4, 0);

		assertEquals("Main Backpack", ClientLinkedStorageContents.getGroupName(groupId).orElseThrow().getString());
		ClientLinkedStorageContents.clear();
	}

	@Test
	void copyCanonicalContentsMigratesOrdinaryRoot() {
		ItemStack physicalStack = new ItemStack(ModItems.BACKPACK.get());
		UUID ordinaryContentsId = UUID.randomUUID();
		CompoundTag ordinaryContents = new CompoundTag();
		ordinaryContents.putString("migrated", "once");
		physicalStack.set(ModCoreDataComponents.STORAGE_UUID, ordinaryContentsId);
		BackpackStorage storage = Mockito.mock(BackpackStorage.class);
		ServerLevel level = Mockito.mock(ServerLevel.class);

		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class)) {
			backpackStorage.when(BackpackStorage::get).thenReturn(storage);
			Mockito.when(storage.getOrCreateBackpackContents(ordinaryContentsId)).thenReturn(ordinaryContents);
			BackpackLinkedStorageEndpointAdapter adapter = new BackpackLinkedStorageEndpointAdapter();

			CompoundTag canonicalRoot = adapter.copyCanonicalContents(level, physicalStack);

			assertEquals(ordinaryContents, canonicalRoot);
			assertTrue(physicalStack.has(ModCoreDataComponents.STORAGE_UUID));
			Mockito.verify(storage, Mockito.never()).removeBackpackContents(ordinaryContentsId);
		}
	}

	@Test
	void backpackContainerExposesItsContextForEndpointLinkClosure() {
		assertTrue(IContextAwareContainer.class.isAssignableFrom(BackpackContainer.class));
	}

	@Test
	void onEndpointLinkedClosesOnlyMenusShowingTheLinkedStack() {
		ServerLevel level = Mockito.mock(ServerLevel.class);
		MinecraftServer server = Mockito.mock(MinecraftServer.class);
		PlayerList playerList = Mockito.mock(PlayerList.class);
		ServerPlayer linkedPlayer = Mockito.mock(ServerPlayer.class);
		ServerPlayer unrelatedPlayer = Mockito.mock(ServerPlayer.class);
		ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
		ItemStack unrelatedEndpoint = new ItemStack(ModItems.BACKPACK.get());
		IContextAwareContainer linkedContainer = createContextAwareContainer(linkedPlayer, endpoint);
		IContextAwareContainer unrelatedContainer = createContextAwareContainer(unrelatedPlayer, unrelatedEndpoint);

		Mockito.when(level.getServer()).thenReturn(server);
		Mockito.when(server.getPlayerList()).thenReturn(playerList);
		Mockito.when(playerList.getPlayers()).thenReturn(List.of(linkedPlayer, unrelatedPlayer));
		Mockito.when(linkedPlayer.serverLevel()).thenReturn(level);
		Mockito.when(unrelatedPlayer.serverLevel()).thenReturn(level);
		linkedPlayer.containerMenu = (AbstractContainerMenu) linkedContainer;
		unrelatedPlayer.containerMenu = (AbstractContainerMenu) unrelatedContainer;

		new BackpackLinkedStorageEndpointAdapter().onEndpointLinked(level, endpoint);

		Mockito.verify(linkedPlayer).closeContainer();
		Mockito.verify(unrelatedPlayer, Mockito.never()).closeContainer();
	}

	private static IContextAwareContainer createContextAwareContainer(ServerPlayer player, ItemStack backpack) {
		AbstractContainerMenu menu = Mockito.mock(AbstractContainerMenu.class, Mockito.withSettings().extraInterfaces(IContextAwareContainer.class));
		IContextAwareContainer contextAwareContainer = (IContextAwareContainer) menu;
		BackpackContext context = Mockito.mock(BackpackContext.class);
		IBackpackWrapper wrapper = Mockito.mock(IBackpackWrapper.class);
		Mockito.when(contextAwareContainer.getBackpackContext()).thenReturn(context);
		Mockito.when(context.getBackpackWrapper(player)).thenReturn(wrapper);
		Mockito.when(wrapper.getBackpack()).thenReturn(backpack);
		return contextAwareContainer;
	}

	@Test
	void getCompatibilityRejectsSecondaryCandidatesWithItemsWithoutMutatingOrdinaryStorage() {
		ServerLevel level = Mockito.mock(ServerLevel.class);
		BackpackStorage storage = Mockito.mock(BackpackStorage.class);
		BackpackLinkedStorageEndpointAdapter adapter = new BackpackLinkedStorageEndpointAdapter();
		LinkedStorageHostDescriptor descriptor = new LinkedStorageHostDescriptor(adapter.factoryId(), new CompoundTag());
		CompoundTag inventoryRoot = rootWithItemData(InventoryHandler.INVENTORY_TAG);
		CompoundTag upgradeRoot = rootWithItemData(UpgradeHandler.UPGRADE_INVENTORY_TAG);
		CompoundTag settingsRoot = new CompoundTag();
		settingsRoot.put(BackpackSettingsHandler.SETTINGS_TAG, new CompoundTag());
		CompoundTag otherRoot = new CompoundTag();
		otherRoot.putString("future_backpack_data", "must_not_be_discarded");
		CompoundTag partitionerRoot = new CompoundTag();
		partitionerRoot.put("partitioner", new CompoundTag());

		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class, Mockito.CALLS_REAL_METHODS)) {
			backpackStorage.when(() -> BackpackStorage.get(level)).thenReturn(storage);
			for (CompoundTag contents : List.of(inventoryRoot, upgradeRoot)) {
				UUID contentsId = UUID.randomUUID();
				ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
				endpoint.set(ModCoreDataComponents.STORAGE_UUID, contentsId);
				Mockito.when(storage.getBackpackContents(contentsId)).thenReturn(Optional.of(contents));

				assertFalse(adapter.isCompatible(level, endpoint, descriptor));
				assertEquals(ILinkedStorageEndpointAdapter.Compatibility.HAS_CONTENTS, adapter.getCompatibility(level, endpoint, descriptor));
			}

			ItemStack emptyEndpoint = new ItemStack(ModItems.BACKPACK.get());
			assertTrue(adapter.isCompatible(level, emptyEndpoint, descriptor));
			UUID emptyContentsId = UUID.randomUUID();
			emptyEndpoint.set(ModCoreDataComponents.STORAGE_UUID, emptyContentsId);
			CompoundTag emptyRoot = new CompoundTag();
			emptyRoot.put(InventoryHandler.INVENTORY_TAG, new CompoundTag());
			emptyRoot.put(UpgradeHandler.UPGRADE_INVENTORY_TAG, new CompoundTag());
			Mockito.when(storage.getBackpackContents(emptyContentsId)).thenReturn(Optional.of(emptyRoot));

			assertTrue(adapter.isCompatible(level, emptyEndpoint, descriptor));
			for (CompoundTag contents : List.of(settingsRoot, otherRoot)) {
				UUID contentsId = UUID.randomUUID();
				ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
				endpoint.set(ModCoreDataComponents.STORAGE_UUID, contentsId);
				Mockito.when(storage.getBackpackContents(contentsId)).thenReturn(Optional.of(contents));

				assertTrue(adapter.isCompatible(level, endpoint, descriptor));
			}

			UUID partitionerContentsId = UUID.randomUUID();
			ItemStack partitionerEndpoint = new ItemStack(ModItems.BACKPACK.get());
			partitionerEndpoint.set(ModCoreDataComponents.STORAGE_UUID, partitionerContentsId);
			Mockito.when(storage.getBackpackContents(partitionerContentsId)).thenReturn(Optional.of(partitionerRoot));

			assertTrue(adapter.isCompatible(level, partitionerEndpoint, descriptor));
			Mockito.verify(storage, Mockito.never()).removeBackpackContents(Mockito.any());
		}
	}

	@Test
	void getCompatibilityTreatsUnknownStorageUuidAsEmptyWithoutCreatingOrDirtyingStorage() {
		ServerLevel level = Mockito.mock(ServerLevel.class);
		BackpackStorage storage = BackpackStorage.load(new CompoundTag(), REGISTRY_ACCESS);
		BackpackLinkedStorageEndpointAdapter adapter = new BackpackLinkedStorageEndpointAdapter();
		ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
		UUID unknownStorageId = UUID.randomUUID();
		endpoint.set(ModCoreDataComponents.STORAGE_UUID, unknownStorageId);

		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class, Mockito.CALLS_REAL_METHODS)) {
			backpackStorage.when(() -> BackpackStorage.get(level)).thenReturn(storage);

			assertEquals(ILinkedStorageEndpointAdapter.Compatibility.COMPATIBLE,
					adapter.getCompatibility(level, endpoint, new LinkedStorageHostDescriptor(adapter.factoryId(), new CompoundTag())));
		}

		assertTrue(storage.getBackpackContents(unknownStorageId).isEmpty());
		assertFalse(storage.isDirty());
	}

	@Test
	void getCompatibilityAcceptsStandardStorageHostsButRejectsLimitedBarrelsWithoutResolvingOrdinaryContents() {
		BackpackLinkedStorageEndpointAdapter adapter = new BackpackLinkedStorageEndpointAdapter();
		ServerLevel level = Mockito.mock(ServerLevel.class);
		ResourceLocation storageFactory = ResourceLocation.parse("sophisticatedstorage:storage");
		LinkedStorageHostFactories.registerCompatibility(BackpackLinkedStorageHostWrapper.FACTORY_ID, storageFactory);
		CompoundTag carrier = new CompoundTag();
		carrier.putString("compatibilityKey", "standard");
		ItemStack secondary = new ItemStack(ModItems.BACKPACK.get());

		boolean acceptsStorage = adapter.acceptsHostFactory(storageFactory);
		ILinkedStorageEndpointAdapter.Compatibility standard = adapter.getCompatibility(level, secondary,
				new LinkedStorageHostDescriptor(storageFactory, carrier));
		carrier.remove("compatibilityKey");
		ILinkedStorageEndpointAdapter.Compatibility legacyStandard = adapter.getCompatibility(level, secondary,
				new LinkedStorageHostDescriptor(storageFactory, carrier));
		carrier.putString("compatibilityKey", "limited:1");
		ILinkedStorageEndpointAdapter.Compatibility limited = adapter.getCompatibility(level, secondary,
				new LinkedStorageHostDescriptor(storageFactory, carrier));

		assertTrue(acceptsStorage);
		assertEquals(ILinkedStorageEndpointAdapter.Compatibility.COMPATIBLE, standard);
		assertEquals(ILinkedStorageEndpointAdapter.Compatibility.COMPATIBLE, legacyStandard);
		assertEquals(ILinkedStorageEndpointAdapter.Compatibility.INCOMPATIBLE, limited);
		assertFalse(adapter.acceptsHostFactory(ResourceLocation.parse("other:host")));
		Mockito.verifyNoInteractions(level);
	}

	@Test
	void bindEndpointUsesStorageHostProfileAndFacadeKeepsItsNativeUpgradeAndSettingsPlatform() {
		UUID groupId = UUID.randomUUID();
		LinkedStorageEndpointData endpoint = new LinkedStorageEndpointData(groupId, UUID.randomUUID());
		ServerLevel level = Mockito.mock(ServerLevel.class);
		LinkedStorageGroupsSavedData savedData = Mockito.mock(LinkedStorageGroupsSavedData.class);
		LinkedStorageGroupManager manager = Mockito.mock(LinkedStorageGroupManager.class);
		IStorageWrapper host = Mockito.mock(IStorageWrapper.class, Mockito.withSettings().extraInterfaces(ILinkedStorageVirtualHost.class));
		InventoryHandler inventory = Mockito.mock(InventoryHandler.class);
		UpgradeHandler upgrades = Mockito.mock(UpgradeHandler.class);
		SettingsHandler settings = Mockito.mock(SettingsHandler.class);
		Mockito.when(host.getInventoryHandler()).thenReturn(inventory);
		Mockito.when(host.getUpgradeHandler()).thenReturn(upgrades);
		Mockito.when(host.getSettingsHandler()).thenReturn(settings);
		Mockito.when(host.getStorageType()).thenReturn("chest");
		Mockito.when(((ILinkedStorageVirtualHost) host).getLinkedStorageSnapshotProfile())
				.thenReturn(Optional.of(new LinkedStorageSnapshotProfile(Component.literal("Double chest"), 54, 3, 0)));
		Mockito.when(savedData.manager()).thenReturn(manager);
		Mockito.when(manager.resolveVirtualHost(endpoint, false)).thenReturn(Optional.of((ILinkedStorageVirtualHost) host));
		Mockito.when(manager.getHostDescriptor(groupId))
				.thenReturn(Optional.of(new LinkedStorageHostDescriptor(ResourceLocation.parse("sophisticatedstorage:storage"), new CompoundTag())));
		ItemStack secondary = new ItemStack(ModItems.BACKPACK.get());

		try (MockedStatic<LinkedStorageGroupsSavedData> groups = Mockito.mockStatic(LinkedStorageGroupsSavedData.class)) {
			groups.when(() -> LinkedStorageGroupsSavedData.get(level)).thenReturn(savedData);
			new BackpackLinkedStorageEndpointAdapter().bindEndpoint(level, secondary, endpoint);
		}
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(secondary), host);

		assertEquals(54, secondary.get(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS));
		assertEquals(3, secondary.get(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS));
		assertEquals(endpoint, secondary.get(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT));
		assertFalse(secondary.get(ModCoreDataComponents.LINKED_STORAGE_PRIMARY_ENDPOINT));
		assertFalse(secondary.has(ModCoreDataComponents.STORAGE_UUID));
		assertSame(inventory, facade.getInventoryHandler());
		assertSame(upgrades, facade.getUpgradeHandler());
		assertSame(settings, facade.getSettingsHandler());
		assertEquals("chest", facade.getStorageType());
	}

	@Test
	void bindEndpointUsesPrimaryGroupStorageSizeForDifferentTierEndpoint() {
		UUID groupId = UUID.randomUUID();
		ItemStack primary = new ItemStack(ModItems.DIAMOND_BACKPACK.get());
		primary.set(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, ModItems.DIAMOND_BACKPACK.get().getNumberOfSlots());
		primary.set(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS, ModItems.DIAMOND_BACKPACK.get().getNumberOfUpgradeSlots());
		ItemStack secondary = new ItemStack(ModItems.GOLD_BACKPACK.get());
		BackpackLinkedStorageEndpointAdapter adapter = new BackpackLinkedStorageEndpointAdapter();
		ServerLevel level = Mockito.mock(ServerLevel.class);
		LinkedStorageGroupsSavedData savedData = Mockito.mock(LinkedStorageGroupsSavedData.class);
		LinkedStorageGroupManager manager = Mockito.mock(LinkedStorageGroupManager.class);
		LinkedStorageHostDescriptor descriptor = new LinkedStorageHostDescriptor(adapter.factoryId(),
				(CompoundTag) primary.save(REGISTRY_ACCESS, new CompoundTag()));

		Mockito.when(level.registryAccess()).thenReturn(REGISTRY_ACCESS);
		Mockito.when(savedData.manager()).thenReturn(manager);
		Mockito.when(manager.getHostDescriptor(groupId)).thenReturn(Optional.of(descriptor));
		try (MockedStatic<LinkedStorageGroupsSavedData> groupsSavedData = Mockito.mockStatic(LinkedStorageGroupsSavedData.class)) {
			groupsSavedData.when(() -> LinkedStorageGroupsSavedData.get(level)).thenReturn(savedData);
			adapter.bindEndpoint(level, secondary, new LinkedStorageEndpointData(groupId, UUID.randomUUID()));
		}

		assertNotSame(primary.getItem(), secondary.getItem());
		assertEquals(primary.get(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS), secondary.get(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS));
		assertEquals(primary.get(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS), secondary.get(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS));
		ItemStack clientVirtualCarrier = secondary.copy();
		clientVirtualCarrier.remove(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT);
		BackpackLinkedStorageHostWrapper clientHost = new BackpackLinkedStorageHostWrapper(new TestContents(groupId), clientVirtualCarrier);
		assertEquals(primary.get(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS), clientHost.getInventoryHandler().getSlots());
	}

	@Test
	void matchesAllowsTierUpgradeRecipesOnlyForPrimaryEndpoints() {
		BackpackUpgradeRecipe recipe = upgradeRecipe(ModItems.BACKPACK.get(), ModItems.GOLD_BACKPACK.get());
		ItemStack secondary = new ItemStack(ModItems.BACKPACK.get());
		secondary.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(UUID.randomUUID(), UUID.randomUUID()));
		secondary.set(ModCoreDataComponents.LINKED_STORAGE_PRIMARY_ENDPOINT, false);

		assertFalse(recipe.matches(CraftingInput.of(1, 1, List.of(secondary)), null));

		secondary.set(ModCoreDataComponents.LINKED_STORAGE_PRIMARY_ENDPOINT, true);
		assertTrue(recipe.matches(CraftingInput.of(1, 1, List.of(secondary)), null));
	}

	@Test
	void getLinkedStorageEndpointRoleUsesEndpointLocalPrimaryMarker() {
		ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
		endpoint.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(UUID.randomUUID(), UUID.randomUUID()));

		endpoint.set(ModCoreDataComponents.LINKED_STORAGE_PRIMARY_ENDPOINT, true);
		assertEquals(LinkedStorageEndpointRole.PRIMARY, BackpackItem.getLinkedStorageEndpointRole(endpoint).orElseThrow());
		assertEquals(LinkedStorageEndpointRole.PRIMARY, new BackpackWrapper(endpoint).getLinkedStorageEndpointRole().orElseThrow());

		endpoint.set(ModCoreDataComponents.LINKED_STORAGE_PRIMARY_ENDPOINT, false);
		assertEquals(LinkedStorageEndpointRole.SECONDARY, BackpackItem.getLinkedStorageEndpointRole(endpoint).orElseThrow());
		assertEquals(LinkedStorageEndpointRole.SECONDARY, new BackpackWrapper(endpoint).getLinkedStorageEndpointRole().orElseThrow());
	}

	@Test
	void shouldRenderUpgradeActivityAllowsOrdinaryAndPrimaryBackpacksOnly() {
		ItemStack ordinary = new ItemStack(ModItems.BACKPACK.get());
		ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
		endpoint.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(UUID.randomUUID(), UUID.randomUUID()));

		assertTrue(BackpackItem.shouldRenderUpgradeActivity(ordinary));

		endpoint.set(ModCoreDataComponents.LINKED_STORAGE_PRIMARY_ENDPOINT, true);
		assertTrue(BackpackItem.shouldRenderUpgradeActivity(endpoint));

		endpoint.set(ModCoreDataComponents.LINKED_STORAGE_PRIMARY_ENDPOINT, false);
		assertFalse(BackpackItem.shouldRenderUpgradeActivity(endpoint));
	}

	@Test
	void completePrimaryTierUpgradeUpdatesCanonicalCarrierProfile() {
		UUID groupId = UUID.randomUUID();
		UUID endpointId = UUID.randomUUID();
		ItemStack source = new ItemStack(ModItems.BACKPACK.get());
		source.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(groupId, endpointId));
		source.set(ModCoreDataComponents.LINKED_STORAGE_PRIMARY_ENDPOINT, true);
		ItemStack result = new ItemStack(ModItems.GOLD_BACKPACK.get());
		result.applyComponents(source.getComponents());
		ServerLevel level = Mockito.mock(ServerLevel.class);
		LinkedStorageGroupsSavedData savedData = Mockito.mock(LinkedStorageGroupsSavedData.class);
		LinkedStorageGroupManager manager = Mockito.mock(LinkedStorageGroupManager.class);
		LinkedStorageHostDescriptor descriptor = new LinkedStorageHostDescriptor(BackpackLinkedStorageHostWrapper.FACTORY_ID,
				(CompoundTag) source.save(REGISTRY_ACCESS, new CompoundTag()));

		Mockito.when(level.registryAccess()).thenReturn(REGISTRY_ACCESS);
		Mockito.when(savedData.manager()).thenReturn(manager);
		Mockito.when(manager.isPrimaryEndpoint(groupId, endpointId)).thenReturn(true);
		Mockito.when(manager.getHostDescriptor(groupId)).thenReturn(Optional.of(descriptor));
		try (MockedStatic<LinkedStorageGroupsSavedData> groupsSavedData = Mockito.mockStatic(LinkedStorageGroupsSavedData.class)) {
			groupsSavedData.when(() -> LinkedStorageGroupsSavedData.get(level)).thenReturn(savedData);

			assertTrue(BackpackLinkedStorageEndpointAdapter.completePrimaryTierUpgrade(level, result, new SimpleContainer(source)));
		}

		assertEquals(ModItems.GOLD_BACKPACK.get().getNumberOfSlots(), result.get(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS));
		assertEquals(ModItems.GOLD_BACKPACK.get().getNumberOfUpgradeSlots(), result.get(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS));
		ArgumentCaptor<LinkedStorageHostDescriptor> descriptorCaptor = ArgumentCaptor.forClass(LinkedStorageHostDescriptor.class);
		Mockito.verify(manager).updatePrimaryHostDescriptor(Mockito.eq(groupId), Mockito.eq(endpointId), descriptorCaptor.capture());
		ItemStack upgradedCarrier = ItemStack.parseOptional(REGISTRY_ACCESS, descriptorCaptor.getValue().virtualCarrier());
		assertTrue(upgradedCarrier.is(ModItems.GOLD_BACKPACK.get()));
		assertEquals(ModItems.GOLD_BACKPACK.get().getNumberOfSlots(), upgradedCarrier.get(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS));
	}

	@Test
	void resolveUsesServerCanonicalHostForEndpoint() {
		UUID groupId = UUID.randomUUID();
		ItemStack physicalStack = new ItemStack(ModItems.BACKPACK.get());
		physicalStack.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(groupId, UUID.randomUUID()));
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(groupId), new ItemStack(ModItems.BACKPACK.get()));
		ServerLevel level = Mockito.mock(ServerLevel.class);
		LinkedStorageGroupsSavedData savedData = Mockito.mock(LinkedStorageGroupsSavedData.class);
		LinkedStorageGroupManager manager = Mockito.mock(LinkedStorageGroupManager.class);

		try (MockedStatic<LinkedStorageGroupsSavedData> groupsSavedData = Mockito.mockStatic(LinkedStorageGroupsSavedData.class)) {
			groupsSavedData.when(() -> LinkedStorageGroupsSavedData.get(level)).thenReturn(savedData);
			Mockito.when(savedData.manager()).thenReturn(manager);
			Mockito.when(manager.isEndpointMember(Mockito.eq(groupId), Mockito.any())).thenReturn(true);
			Mockito.when(manager.isPrimaryEndpoint(Mockito.eq(groupId), Mockito.any())).thenReturn(false);
			Mockito.when(manager.resolveVirtualHost(groupId)).thenReturn(Optional.of(host));
			Mockito.when(manager.getHostDescriptor(groupId)).thenReturn(Optional.of(new LinkedStorageHostDescriptor(BackpackLinkedStorageHostWrapper.FACTORY_ID,
					(CompoundTag) new ItemStack(ModItems.BACKPACK.get()).save(REGISTRY_ACCESS, new CompoundTag()))));
			Mockito.when(level.registryAccess()).thenReturn(REGISTRY_ACCESS);
			Mockito.when(manager.subscribeToGroupChanges(Mockito.eq(groupId), Mockito.any())).thenReturn(() -> {
			});

			IBackpackWrapper resolved = BackpackLinkedStorageResolver.resolve(level, physicalStack).orElseThrow();

			assertSame(host.getInventoryHandler(), resolved.getInventoryHandler());
			assertEquals(groupId, resolved.getContentsUuid().orElseThrow());
			Mockito.verify(manager).subscribeToGroupChanges(Mockito.eq(groupId), Mockito.any());
		}
	}

	@Test
	void resolveCanonicalHostResolvesSecondaryEndpointForCapabilitiesButNotGlobalUpgradeProcessing() {
		UUID groupId = UUID.randomUUID();
		UUID endpointId = UUID.randomUUID();
		ItemStack secondaryStack = new ItemStack(ModItems.BACKPACK.get());
		secondaryStack.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(groupId, endpointId));
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(groupId), new ItemStack(ModItems.BACKPACK.get()));
		ServerLevel level = Mockito.mock(ServerLevel.class);
		LinkedStorageGroupsSavedData savedData = Mockito.mock(LinkedStorageGroupsSavedData.class);
		LinkedStorageGroupManager manager = Mockito.mock(LinkedStorageGroupManager.class);

		try (MockedStatic<LinkedStorageGroupsSavedData> groupsSavedData = Mockito.mockStatic(LinkedStorageGroupsSavedData.class)) {
			groupsSavedData.when(() -> LinkedStorageGroupsSavedData.get(level)).thenReturn(savedData);
			Mockito.when(savedData.manager()).thenReturn(manager);
			Mockito.when(manager.isEndpointMember(groupId, endpointId)).thenReturn(true);
			Mockito.when(manager.isPrimaryEndpoint(groupId, endpointId)).thenReturn(false);
			Mockito.when(manager.resolveVirtualHost(groupId)).thenReturn(Optional.of(host));

			assertSame(host, BackpackLinkedStorageResolver.resolveCanonicalHost(level, secondaryStack).orElseThrow());
			assertTrue(BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(level, secondaryStack).isEmpty());
			assertSame(IBackpackWrapper.Noop.INSTANCE, BackpackLinkedStorageResolver.resolveForGlobalUpgradeProcessing(level, secondaryStack));
		}
	}

	@Test
	void resolveUsesCachedCanonicalStorageSizeOnClient() {
		UUID groupId = UUID.randomUUID();
		ItemStack secondary = new ItemStack(ModItems.GOLD_BACKPACK.get());
		secondary.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(groupId, UUID.randomUUID()));
		ClientLinkedStorageContents.clear();
		ClientLinkedStorageContents.updateContents(groupId, 1, new CompoundTag(), Component.empty(), ModItems.BACKPACK.get().getNumberOfSlots(),
				ModItems.BACKPACK.get().getNumberOfUpgradeSlots(), 2);

		IBackpackWrapper resolved = BackpackLinkedStorageResolver.resolve(Mockito.mock(Level.class), secondary).orElseThrow();

		assertEquals(ModItems.BACKPACK.get().getNumberOfSlots() - 2 * resolved.getNumberOfSlotRows(), resolved.getInventoryHandler().getSlots());
		assertEquals(ModItems.BACKPACK.get().getNumberOfUpgradeSlots(), resolved.getUpgradeHandler().getSlots());
		ClientLinkedStorageContents.clear();
	}

	@Test
	void inventoryTickSynchronizesProjectionAndBroadcastsOnlyWhenChanged() {
		UUID groupId = UUID.randomUUID();
		ItemStack primary = linkedEndpoint(groupId);
		ItemStack secondary = linkedEndpoint(groupId);
		ServerLevel level = Mockito.mock(ServerLevel.class);
		Player player = Mockito.mock(Player.class);
		InventoryMenu inventoryMenu = Mockito.mock(InventoryMenu.class);
		BlockPos playerPos = new BlockPos(4, 70, 9);
		IBackpackWrapper canonicalHost = Mockito.mock(IBackpackWrapper.class);
		UpgradeHandler upgrades = Mockito.mock(UpgradeHandler.class);
		ITickableUpgrade tickableUpgrade = Mockito.mock(ITickableUpgrade.class);

		Mockito.when(player.isSpectator()).thenReturn(false);
		Mockito.when(player.isDeadOrDying()).thenReturn(false);
		Mockito.when(player.level()).thenReturn(level);
		Mockito.when(player.blockPosition()).thenReturn(playerPos);
		setInventoryMenu(player, inventoryMenu);
		Mockito.when(canonicalHost.getUpgradeHandler()).thenReturn(upgrades);
		Mockito.when(upgrades.getWrappersThatImplement(ITickableUpgrade.class)).thenReturn(List.of(tickableUpgrade));

		try (MockedStatic<BackpackLinkedStorageResolver> resolver = Mockito.mockStatic(BackpackLinkedStorageResolver.class)) {
			resolver.when(() -> BackpackLinkedStorageResolver.synchronizeRenderProjection(level, primary)).thenReturn(true, false);
			resolver.when(() -> BackpackLinkedStorageResolver.synchronizeRenderProjection(level, secondary)).thenReturn(false);
			resolver.when(() -> BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(level, primary)).thenReturn(Optional.of(canonicalHost));
			resolver.when(() -> BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(level, secondary)).thenReturn(Optional.empty());

			ModItems.BACKPACK.get().inventoryTick(primary, level, player, 0, false);
			ModItems.BACKPACK.get().inventoryTick(primary, level, player, 0, false);
			ModItems.BACKPACK.get().inventoryTick(secondary, level, player, 1, false);
		}

		Mockito.verify(inventoryMenu).broadcastChanges();
		Mockito.verify(tickableUpgrade, Mockito.times(2)).tick(player, level, playerPos);
		Mockito.verifyNoMoreInteractions(tickableUpgrade);
	}

	@Test
	void inventoryTickUpdatesClientCaptureProjectionWhenCanonicalUpgradeAvailabilityChanges() {
		ItemStack primary = linkedEndpoint(UUID.randomUUID());
		ServerLevel level = Mockito.mock(ServerLevel.class);
		Player player = Mockito.mock(Player.class);
		InventoryMenu inventoryMenu = Mockito.mock(InventoryMenu.class);
		IBackpackWrapper host = Mockito.mock(IBackpackWrapper.class);
		UpgradeHandler upgrades = Mockito.mock(UpgradeHandler.class);
		Mockito.when(host.getUpgradeHandler()).thenReturn(upgrades);
		setInventoryMenu(player, inventoryMenu);
		try (MockedStatic<BackpackLinkedStorageResolver> resolver = Mockito.mockStatic(BackpackLinkedStorageResolver.class);
				MockedStatic<MobCatcherHandler> catcher = Mockito.mockStatic(MobCatcherHandler.class)) {
			resolver.when(() -> BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(level, primary)).thenReturn(Optional.of(host));
			catcher.when(() -> MobCatcherHandler.getBestUpgrade(host)).thenReturn(Optional.of(Mockito.mock(MobCatcherUpgradeWrapper.class)),
					Optional.of(Mockito.mock(MobCatcherUpgradeWrapper.class)), Optional.empty());

			ModItems.BACKPACK.get().inventoryTick(primary, level, player, 0, false);
			boolean enabledProjection = primary.getOrDefault(ModDataComponents.LINKED_MOB_CATCHER, false);
			ModItems.BACKPACK.get().inventoryTick(primary, level, player, 0, false);
			ModItems.BACKPACK.get().inventoryTick(primary, level, player, 0, false);

			assertTrue(enabledProjection);
			assertFalse(primary.getOrDefault(ModDataComponents.LINKED_MOB_CATCHER, false));
			Mockito.verify(inventoryMenu, Mockito.times(2)).broadcastChanges();
		}
	}

	@Test
	void serverTickDispatchesOnlyPrimaryLinkedEndpoint() throws ReflectiveOperationException {
		UUID groupId = UUID.randomUUID();
		ItemStack primary = linkedEndpoint(groupId);
		ItemStack secondary = linkedEndpoint(groupId);
		ServerLevel level = Mockito.mock(ServerLevel.class);
		BlockPos primaryPos = new BlockPos(1, 64, 1);
		BlockPos secondaryPos = new BlockPos(2, 64, 1);
		IBackpackWrapper canonicalHost = Mockito.mock(IBackpackWrapper.class);
		UpgradeHandler upgrades = Mockito.mock(UpgradeHandler.class);
		ITickableUpgrade tickableUpgrade = Mockito.mock(ITickableUpgrade.class);
		IBackpackWrapper primaryPhysical = Mockito.mock(IBackpackWrapper.class);
		IBackpackWrapper secondaryPhysical = Mockito.mock(IBackpackWrapper.class);

		Mockito.when(canonicalHost.getUpgradeHandler()).thenReturn(upgrades);
		Mockito.when(upgrades.getWrappersThatImplement(ITickableUpgrade.class)).thenReturn(List.of(tickableUpgrade));
		Mockito.when(primaryPhysical.getBackpack()).thenReturn(primary);
		Mockito.when(secondaryPhysical.getBackpack()).thenReturn(secondary);
		BackpackBlockEntity primaryBlock = new BackpackBlockEntity(primaryPos, ModBlocks.BACKPACK.get().defaultBlockState());
		BackpackBlockEntity secondaryBlock = new BackpackBlockEntity(secondaryPos, ModBlocks.BACKPACK.get().defaultBlockState());
		setBackpackWrapper(primaryBlock, primaryPhysical);
		setBackpackWrapper(secondaryBlock, secondaryPhysical);

		try (MockedStatic<BackpackLinkedStorageResolver> resolver = Mockito.mockStatic(BackpackLinkedStorageResolver.class)) {
			resolver.when(() -> BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(level, primary)).thenReturn(Optional.of(canonicalHost));
			resolver.when(() -> BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(level, secondary)).thenReturn(Optional.empty());

			BackpackBlockEntity.serverTick(level, primaryPos, primaryBlock);
			BackpackBlockEntity.serverTick(level, secondaryPos, secondaryBlock);
		}

		Mockito.verify(tickableUpgrade).tick(null, level, primaryPos);
		Mockito.verifyNoMoreInteractions(tickableUpgrade);
	}

	@Test
	void inventoryTickSkipsNonPlayerAndInactiveLinkedEndpoints() {
		UUID groupId = UUID.randomUUID();
		ItemStack primary = linkedEndpoint(groupId);
		ServerLevel level = Mockito.mock(ServerLevel.class);
		Entity nonPlayer = Mockito.mock(Entity.class);
		Player player = Mockito.mock(Player.class);
		IBackpackWrapper canonicalHost = Mockito.mock(IBackpackWrapper.class);
		UpgradeHandler upgrades = Mockito.mock(UpgradeHandler.class);
		ITickableUpgrade tickableUpgrade = Mockito.mock(ITickableUpgrade.class);
		boolean onlyWornBefore = Config.SERVER.nerfsConfig.onlyWornBackpackTriggersUpgrades.get();

		Mockito.when(player.isSpectator()).thenReturn(false);
		Mockito.when(player.isDeadOrDying()).thenReturn(false);
		Mockito.when(player.level()).thenReturn(level);
		Mockito.when(player.blockPosition()).thenReturn(BlockPos.ZERO);
		Mockito.when(canonicalHost.getUpgradeHandler()).thenReturn(upgrades);
		Mockito.when(upgrades.getWrappersThatImplement(ITickableUpgrade.class)).thenReturn(List.of(tickableUpgrade));

		try (MockedStatic<BackpackLinkedStorageResolver> resolver = Mockito.mockStatic(BackpackLinkedStorageResolver.class)) {
			resolver.when(() -> BackpackLinkedStorageResolver.synchronizeRenderProjection(level, primary)).thenReturn(false);
			resolver.when(() -> BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(level, primary)).thenReturn(Optional.of(canonicalHost));

			ModItems.BACKPACK.get().inventoryTick(primary, level, nonPlayer, 0, false);
			Config.SERVER.nerfsConfig.onlyWornBackpackTriggersUpgrades.set(true);
			ModItems.BACKPACK.get().inventoryTick(primary, level, player, 0, false);
		} finally {
			Config.SERVER.nerfsConfig.onlyWornBackpackTriggersUpgrades.set(onlyWornBefore);
		}

		Mockito.verifyNoInteractions(tickableUpgrade);
	}

	@Test
	void playUsesProvidedPrimaryAnchorInsteadOfInitiatingEndpoint() {
		ServerLevel initiatingLevel = Mockito.mock(ServerLevel.class);
		ServerLevel primaryLevel = Mockito.mock(ServerLevel.class);
		BlockPos initiatingPos = new BlockPos(1, 64, 1);
		BlockPos primaryPos = new BlockPos(9, 70, -3);
		UUID storageUuid = UUID.randomUUID();
		IStorageWrapper storageWrapper = Mockito.mock(IStorageWrapper.class, Mockito.withSettings().extraInterfaces(IJukeboxPlaybackLocationProvider.class));
		IJukeboxPlaybackLocationProvider playbackLocationProvider = (IJukeboxPlaybackLocationProvider) storageWrapper;
		RenderInfo renderInfo = Mockito.mock(RenderInfo.class);

		Mockito.when(storageWrapper.getContentsUuid()).thenReturn(Optional.of(storageUuid));
		Mockito.when(storageWrapper.getRenderInfo()).thenReturn(renderInfo);
		Mockito.when(playbackLocationProvider.getJukeboxPlaybackLocation(initiatingLevel))
				.thenReturn(Optional.of(JukeboxPlaybackLocation.forBlock(primaryLevel, primaryPos)));

		TestJukeboxUpgradeWrapper wrapper = new TestJukeboxUpgradeWrapper(storageWrapper, new ItemStack(ModItems.JUKEBOX_UPGRADE.get()));
		AtomicReference<BlockPos> playedAt = new AtomicReference<>();
		IDiscHandler<Object> handler = new IDiscHandler<>() {
			@Override
			public Optional<Object> getSongInfo(ItemStack itemStack, Level level) {
				return Optional.empty();
			}

			@Override
			public void playDisc(ServerLevel level, BlockPos pos, UUID uuid, ItemStack disc, Runnable onFinished) {
				assertEquals(primaryLevel, level);
				assertEquals(storageUuid, uuid);
				playedAt.set(pos);
			}

			@Override
			public void playDisc(ServerLevel level, Vec3 pos, UUID uuid, ItemStack disc, int entityId, Runnable onFinished) {
				throw new AssertionError("Expected block playback");
			}

			@Override
			public Optional<Integer> getMusicLengthInTicks(ItemStack itemStack, Level level) {
				return Optional.empty();
			}

			@Override
			public boolean supports(ItemStack itemStack) {
				return itemStack.is(Items.STICK);
			}

			@Override
			public Optional<ItemStack> getRandomDisc(RandomSource randomSource) {
				return Optional.empty();
			}

			@Override
			public int getMusicDiscSize() {
				return 0;
			}
		};

		DiscHandlerRegistry.registerHandler(handler);
		try {
			((IItemHandlerModifiable) wrapper.getDiscInventory()).setStackInSlot(0, new ItemStack(Items.STICK));
			wrapper.play(initiatingLevel, initiatingPos);
		} finally {
			DiscHandlerRegistry.getHandlers().remove(handler);
		}

		assertEquals(primaryPos, playedAt.get());
	}

	@Test
	void isPrimaryEndpointRejectsSecondaryLinkedBackpack() {
		UUID groupId = UUID.randomUUID();
		UUID endpointId = UUID.randomUUID();
		ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
		endpoint.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(groupId, endpointId));
		ServerLevel level = Mockito.mock(ServerLevel.class);
		LinkedStorageGroupsSavedData savedData = Mockito.mock(LinkedStorageGroupsSavedData.class);
		LinkedStorageGroupManager manager = Mockito.mock(LinkedStorageGroupManager.class);

		Mockito.when(savedData.manager()).thenReturn(manager);
		Mockito.when(manager.isPrimaryEndpoint(groupId, endpointId)).thenReturn(false);
		try (MockedStatic<LinkedStorageGroupsSavedData> groupsSavedData = Mockito.mockStatic(LinkedStorageGroupsSavedData.class)) {
			groupsSavedData.when(() -> LinkedStorageGroupsSavedData.get(level)).thenReturn(savedData);

			assertFalse(LinkedStorageJukeboxPlaybackAnchors.isPrimaryEndpoint(level, endpoint));
		}
	}

	private static ItemStack linkedEndpoint(UUID groupId) {
		ItemStack stack = new ItemStack(ModItems.BACKPACK.get());
		stack.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(groupId, UUID.randomUUID()));
		return stack;
	}

	private static void setInventoryMenu(Player player, InventoryMenu inventoryMenu) {
		try {
			Field field = Player.class.getDeclaredField("inventoryMenu");
			field.setAccessible(true);
			field.set(player, inventoryMenu);
		} catch (ReflectiveOperationException e) {
			throw new IllegalStateException("Could not install the inventory menu needed to observe inventory tick synchronization", e);
		}
	}

	private static void setBackpackWrapper(BackpackBlockEntity blockEntity, IBackpackWrapper backpackWrapper) throws ReflectiveOperationException {
		Field field = BackpackBlockEntity.class.getDeclaredField("backpackWrapper");
		field.setAccessible(true);
		field.set(blockEntity, backpackWrapper);
	}

	private static class TestJukeboxUpgradeWrapper extends JukeboxUpgradeWrapper {
		private TestJukeboxUpgradeWrapper(IStorageWrapper storageWrapper, ItemStack upgrade) {
			super(storageWrapper, upgrade, ignored -> {
			});
		}
	}

	private static void loadDefaultConfig(ModConfigSpec configSpec) throws ReflectiveOperationException {
		if (configSpec.isLoaded()) {
			return;
		}

		CommentedConfig config = CommentedConfig.inMemory();
		configSpec.correct(config);
		Class<?> loadedConfigClass = Class.forName("net.neoforged.fml.config.LoadedConfig");
		Constructor<?> constructor = loadedConfigClass.getDeclaredConstructor(CommentedConfig.class, Path.class, ModConfig.class);
		constructor.setAccessible(true);
		configSpec.acceptConfig((IConfigSpec.ILoadedConfig) constructor.newInstance(config, null, null));
	}

	private static BackpackUpgradeRecipe upgradeRecipe(BackpackItem source, BackpackItem result) {
		return new BackpackUpgradeRecipe(new ShapedRecipe("", CraftingBookCategory.MISC,
				new ShapedRecipePattern(1, 1, NonNullList.of(Ingredient.EMPTY, Ingredient.of(source)), Optional.empty()), new ItemStack(result)));
	}

	private static class TestBackpackDyeRecipe extends BackpackDyeRecipe {
		private TestBackpackDyeRecipe() {
			super(CraftingBookCategory.MISC);
		}

		private void applyColorsForTest(ItemStack stack, List<DyeColor> mainDyes, List<DyeColor> trimDyes) {
			applyColors(stack, mainDyes, trimDyes);
		}
	}

	private static CompoundTag rootWithItemData(String inventoryTag) {
		CompoundTag root = new CompoundTag();
		CompoundTag inventory = new CompoundTag();
		ListTag items = new ListTag();
		items.add(new CompoundTag());
		inventory.put("Items", items);
		root.put(inventoryTag, inventory);
		return root;
	}

	private static class TestContents implements ILinkedStorageContents {
		private final UUID groupId;
		private CompoundTag contents = new CompoundTag();
		private int dirtyCount;
		private int renderDirtyCount;
		private int columnsTaken;

		private TestContents() {
			this(UUID.randomUUID());
		}

		private TestContents(UUID groupId) {
			this.groupId = groupId;
		}

		@Override
		public UUID groupId() {
			return groupId;
		}

		@Override
		public CompoundTag getContents() {
			return contents;
		}

		@Override
		public void setContents(CompoundTag contents) {
			this.contents = contents;
		}

		@Override
		public void markChanged() {
			dirtyCount++;
		}

		@Override
		public void markRenderDirty() {
			renderDirtyCount++;
		}

		@Override
		public int getColumnsTaken() {
			return columnsTaken;
		}

		@Override
		public void setColumnsTaken(int columnsTaken) {
			this.columnsTaken = columnsTaken;
		}
	}
}
