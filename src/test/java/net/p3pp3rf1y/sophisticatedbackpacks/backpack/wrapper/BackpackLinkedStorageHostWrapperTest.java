package net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper;

import com.electronwill.nightconfig.core.CommentedConfig;
import net.minecraft.SharedConstants;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.GlobalPos;
import net.minecraft.core.NonNullList;
import net.minecraft.core.RegistryAccess;
import net.minecraft.core.component.DataComponentMap;
import net.minecraft.core.component.DataComponents;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.NbtOps;
import net.minecraft.nbt.Tag;
import net.minecraft.network.chat.Component;
import net.minecraft.resources.Identifier;
import net.minecraft.resources.RegistryOps;
import net.minecraft.server.Bootstrap;
import net.minecraft.server.MinecraftServer;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.server.players.PlayerList;
import net.minecraft.util.RandomSource;
import net.minecraft.world.SimpleContainer;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.entity.EquipmentSlot;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.inventory.AbstractContainerMenu;
import net.minecraft.world.inventory.InventoryMenu;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.ItemStackTemplate;
import net.minecraft.world.item.Items;
import net.minecraft.world.item.crafting.CraftingBookCategory;
import net.minecraft.world.item.crafting.CraftingInput;
import net.minecraft.world.item.crafting.CraftingRecipe;
import net.minecraft.world.item.crafting.Ingredient;
import net.minecraft.world.item.crafting.Recipe;
import net.minecraft.world.item.crafting.ShapedRecipe;
import net.minecraft.world.item.crafting.ShapedRecipePattern;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.material.Fluids;
import net.minecraft.world.phys.Vec3;
import net.neoforged.fml.config.IConfigSpec;
import net.neoforged.fml.config.ModConfig;
import net.neoforged.neoforge.common.ModConfigSpec;
import net.neoforged.neoforge.event.level.LevelEvent;
import net.neoforged.neoforge.transfer.ResourceHandler;
import net.neoforged.neoforge.transfer.energy.EnergyHandler;
import net.neoforged.neoforge.transfer.fluid.FluidResource;
import net.neoforged.neoforge.transfer.item.ItemResource;
import net.neoforged.neoforge.transfer.transaction.Transaction;
import net.p3pp3rf1y.sophisticatedbackpacks.Config;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackBlockEntity;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackStorage;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackTemplate;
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
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.mobcatcher.CapturedMob;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.mobcatcher.MobCatcherHandler;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.mobcatcher.MobCatcherStorage;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.mobcatcher.MobCatcherUpgradeItem;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.mobcatcher.MobCatcherUpgradeWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagDeployment;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagService;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeWrapper;
import net.p3pp3rf1y.sophisticatedcore.api.IDiscHandler;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageFluidHandler;
import net.p3pp3rf1y.sophisticatedcore.api.IStorageWrapper;
import net.p3pp3rf1y.sophisticatedcore.common.gui.SortBy;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.inventory.ContainerContents;
import net.p3pp3rf1y.sophisticatedcore.inventory.ITrackedContentsItemResourceHandler;
import net.p3pp3rf1y.sophisticatedcore.inventory.InventoryHandler;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ClientLinkedStorageContents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageContents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageEndpointAdapter;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageVirtualHost;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointData;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointRole;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageEndpointStackState;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageGroupManager;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageGroupsSavedData;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageHostDescriptor;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageHostFactories;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageSnapshotProfile;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageStackLifecycle;
import net.p3pp3rf1y.sophisticatedcore.renderdata.RenderData;
import net.p3pp3rf1y.sophisticatedcore.renderdata.TankPosition;
import net.p3pp3rf1y.sophisticatedcore.settings.SettingsHandler;
import net.p3pp3rf1y.sophisticatedcore.settings.itemdisplay.ItemDisplaySettingsCategory;
import net.p3pp3rf1y.sophisticatedcore.settings.itemdisplay.ItemDisplaySettingsCategoryData;
import net.p3pp3rf1y.sophisticatedcore.settings.main.MainSettingsCategory;
import net.p3pp3rf1y.sophisticatedcore.settings.memory.MemorySettingsCategory;
import net.p3pp3rf1y.sophisticatedcore.settings.memory.MemorySettingsCategoryData;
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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class BackpackLinkedStorageHostWrapperTest {
	private static final RegistryAccess REGISTRY_ACCESS = RegistryAccess.fromRegistryOfRegistries(BuiltInRegistries.REGISTRY);

	@BeforeAll
	static void setup() throws ReflectiveOperationException {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
		Bootstrap.validate();
		bindTestComponents(Items.DIAMOND, Items.DIRT, Items.STICK, Items.EXPERIENCE_BOTTLE, Items.POTION, Items.GLASS_BOTTLE, ModItems.BACKPACK.get(),
				ModItems.GOLD_BACKPACK.get(), ModItems.DIAMOND_BACKPACK.get(), ModItems.ADVANCED_REFILL_UPGRADE.get(), ModItems.JUKEBOX_UPGRADE.get(),
				ModItems.TANK_UPGRADE.get(), ModItems.BATTERY_UPGRADE.get(), ModItems.NETHERITE_BACKPACK.get(), ModItems.IRON_BACKPACK.get(),
				ModItems.SLEEPING_UPGRADE.get(), ModItems.INCEPTION_UPGRADE.get());
		Fluids.WATER.builtInRegistryHolder().bindComponents(DataComponentMap.EMPTY);
		loadDefaultConfig(Config.SERVER_SPEC);
	}

	private static void bindTestComponents(net.minecraft.world.item.Item... items) {
		DataComponentMap components = DataComponentMap.builder().set(DataComponents.MAX_STACK_SIZE, 64).build();
		for (net.minecraft.world.item.Item item : items) {
			item.builtInRegistryHolder().bindComponents(components);
		}
	}

	@Test
	void fillFromTemplateRejectsStorageHostsInsteadOfSilentlyIgnoringFamilyOperations() {
		IStorageWrapper storageHost = Mockito.mock(IStorageWrapper.class);
		Mockito.when(storageHost.getStorageType()).thenReturn("chest");
		IStorageFluidHandler fluid = Mockito.mock(IStorageFluidHandler.class);
		Mockito.when(storageHost.getFluidHandler()).thenReturn(Optional.of(fluid));
		IBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), storageHost);

		assertFalse(facade.supportsBackpackContents());
		assertSame(fluid, facade.getItemFluidHandler().orElseThrow());
		assertTrue(facade.getCanonicalBackpackContents().isEmpty());
		assertThrows(IllegalStateException.class, facade::fillFromTemplate);
		assertThrows(IllegalStateException.class, () -> facade.setSlotNumbers(27, 1));
		assertThrows(IllegalStateException.class, () -> facade.copyDataTo(storageHost));
		assertThrows(IllegalStateException.class, () -> facade.fillWithLootAndExtraItems(null, BlockPos.ZERO));
		assertThrows(IllegalStateException.class, () -> facade.setLoot(Identifier.parse("minecraft:test"), 1));
		assertThrows(IllegalStateException.class, () -> facade.setTemplate(Identifier.parse("minecraft:test")));
	}

	@Test
	void reloadFromStorageContentsKeepsBackpackCategoryEditsInTheCurrentRoot() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
		SettingsHandler handler = host.getSettingsHandler();
		MemorySettingsCategory memory = handler.getTypeCategory(MemorySettingsCategory.class);
		ItemDisplaySettingsCategory display = handler.getTypeCategory(ItemDisplaySettingsCategory.class);
		ContainerContents replacement = contents.contents().copy();
		replacement.settings().setSearchPhrase("current-root");
		contents.setContents(contents.groupId(), replacement);

		try (MockedStatic<RegistryHelper> registryHelper = Mockito.mockStatic(RegistryHelper.class, Mockito.CALLS_REAL_METHODS)) {
			registryHelper.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(REGISTRY_ACCESS));
			handler.reloadFrom(contents.contents().settings());
			memory.setFilter(0, new ItemStack(Items.DIAMOND));
			display.selectSlot(0);
		}

		assertEquals("current-root", replacement.settings().searchPhrase());
		assertTrue(memory.getSlotFilterStack(0, false).orElseThrow().is(Items.DIAMOND));
		assertEquals(List.of(0), display.getSlots());
		assertSame(memory, handler.getTypeCategory(MemorySettingsCategory.class));
		assertSame(display, handler.getTypeCategory(ItemDisplaySettingsCategory.class));
		assertSame(replacement.settings(), handler.getSettingsData());
		MemorySettingsCategoryData memoryData = replacement.settings().getCategoryData(MemorySettingsCategory.NAME);
		ItemDisplaySettingsCategoryData displayData = replacement.settings().getCategoryData(ItemDisplaySettingsCategory.NAME);
		assertSame(Items.DIAMOND, memoryData.slotFilterItems().get(0));
		assertEquals(List.of(0), displayData.slotIndexes());
	}

	@Test
	void setBackpackTemplateCopiesCanonicalRootWithoutLookingUpGroupUuidInBackpackStorage() {
		TestContents contents = new TestContents();
		contents.contents().settings().setSearchPhrase("original");
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.BACKPACK.get()));
		IBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		Identifier templateName = Identifier.parse("sophisticatedbackpacks:canonical_export_test");
		BackpackTemplateStorage templateStorage = Mockito.mock(BackpackTemplateStorage.class);

		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class);
				MockedStatic<BackpackTemplateStorage> templates = Mockito.mockStatic(BackpackTemplateStorage.class)) {
			templates.when(BackpackTemplateStorage::get).thenReturn(templateStorage);
			BackpackTemplates.setBackpackTemplate(templateName, facade);

			ArgumentCaptor<BackpackTemplate> captured = ArgumentCaptor.forClass(BackpackTemplate.class);
			Mockito.verify(templateStorage).setBackpackTemplate(Mockito.eq(templateName), captured.capture());
			assertEquals(BuiltInRegistries.ITEM.getKey(ModItems.BACKPACK.get()), captured.getValue().itemRegistryName());
			assertNotSame(contents.contents(), captured.getValue().contents());
			assertEquals("original", captured.getValue().contents().settings().searchPhrase());
			captured.getValue().contents().settings().setSearchPhrase("changed");
			assertEquals("original", contents.contents().settings().searchPhrase());
			backpackStorage.verifyNoInteractions();
		}
	}

	@Test
	void fillFromTemplateReplacesCanonicalRootThroughBackpackFacadeWithoutOrdinaryStorage() {
		TestContents contents = new TestContents();
		ContainerContents initial = contents.contents();
		initial.settings().setSearchPhrase("old");
		ContainerContents templateContents = new ContainerContents();
		templateContents.settings().setSearchPhrase("template");
		Identifier templateName = Identifier.parse("sophisticatedbackpacks:canonical_apply_test");
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.BACKPACK.get()));
		IBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		facade.setTemplate(templateName);

		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class);
				MockedStatic<BackpackTemplates> templates = Mockito.mockStatic(BackpackTemplates.class)) {
			templates.when(() -> BackpackTemplates.getBackpackTemplate(templateName))
					.thenReturn(Optional.of(new BackpackTemplate(BuiltInRegistries.ITEM.getKey(ModItems.BACKPACK.get()), templateContents)));
			facade.fillFromTemplate();

			assertNotSame(initial, contents.contents());
			assertNotSame(templateContents, contents.contents());
			assertEquals("template", contents.contents().settings().searchPhrase());
			assertFalse(host.getBackpack().has(ModDataComponents.TEMPLATE_NAME));
			contents.contents().settings().setSearchPhrase("applied");
			assertEquals("template", templateContents.settings().searchPhrase());
			backpackStorage.verifyNoInteractions();
		}
	}

	@Test
	void getBackpackContentsKeepsCapturedMobsCanonicalAcrossFacadesAndHostReconstruction() {
		TestContents contents = new TestContents();
		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class)) {
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
			IBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
			CapturedMob mob = new CapturedMob(UUID.randomUUID(), Identifier.parse("minecraft:pig"), new CompoundTag(), 0, 1, 1, 1, false, "Pig", 10, 10);

			MobCatcherStorage.addCapturedMob(facade, mob);
			BackpackLinkedStorageHostWrapper restored = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));

			assertSame(contents.contents(), facade.getCanonicalBackpackContents().orElseThrow());
			assertEquals(List.of(mob), MobCatcherStorage.getCapturedMobs(host));
			assertEquals(List.of(mob), MobCatcherStorage.getCapturedMobs(restored));
			assertTrue(contents.dirtyCount > 0);
			backpackStorage.verifyNoInteractions();
		}
	}

	@Test
	void getBackpackContentsReflectsCapturedMobRemovalFromReconstructedHost() {
		TestContents contents = new TestContents();
		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class)) {
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
			IBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
			CapturedMob mob = new CapturedMob(UUID.randomUUID(), Identifier.parse("minecraft:pig"), new CompoundTag(), 0, 1, 1, 1, false, "Pig", 10, 10);
			MobCatcherStorage.addCapturedMob(facade, mob);
			BackpackLinkedStorageHostWrapper restored = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
			int dirtyBeforeRemoval = contents.dirtyCount;

			MobCatcherStorage.removeCapturedMob(restored, mob.id());

			assertTrue(MobCatcherStorage.getCapturedMobs(facade).isEmpty());
			assertTrue(contents.dirtyCount > dirtyBeforeRemoval);
			backpackStorage.verifyNoInteractions();
		}
	}

	@Test
	void getFluidHandlerAndEnergyStoragePersistCanonicalTransfersAndRebindAfterRootReplacement() {
		TestContents contents = new TestContents();
		try (MockedStatic<BackpackStorage> storage = Mockito.mockStatic(BackpackStorage.class)) {
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
			host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
			host.getUpgradeHandler().setStackInSlot(1, new ItemStack(ModItems.BATTERY_UPGRADE.get()));
			ResourceHandler<FluidResource> fluid = host.getFluidHandler().orElseThrow();
			EnergyHandler energy = host.getEnergyHandler().orElseThrow();
			FluidResource water = FluidResource.of(Fluids.WATER);
			int filled;
			int received;
			int drained;
			int extracted;
			try (Transaction tx = Transaction.openRoot()) {
				filled = fluid.insert(0, water, 1000, tx);
				received = energy.insert(100, tx);
				tx.commit();
			}
			try (Transaction tx = Transaction.openRoot()) {
				drained = fluid.extract(0, water, 250, tx);
				extracted = energy.extract(25, tx);
				tx.commit();
			}
			ContainerContents saved = contents.contents().copy();
			contents.setContents(contents.groupId(), saved.copy());
			host.onLinkedStorageContentsChanged();

			assertEquals(1000, filled);
			assertEquals(100, received);
			assertEquals(250, drained);
			assertEquals(25, extracted);
			assertNotSame(fluid, host.getFluidHandler().orElseThrow());
			assertNotSame(energy, host.getEnergyHandler().orElseThrow());
			assertSame(host.getEnergyHandler().orElseThrow(), host.getEnergyHandler().orElseThrow());
			assertEquals(750, host.getFluidHandler().orElseThrow().getAmountAsLong(0));
			assertEquals(75, host.getEnergyHandler().orElseThrow().getAmountAsInt());
			storage.verifyNoInteractions();
		}
	}

	@Test
	void getFluidHandlerAndEnergyStorageRestoreCanonicalTransfersAfterHostReconstruction() {
		TestContents contents = new TestContents();
		try (MockedStatic<BackpackStorage> storage = Mockito.mockStatic(BackpackStorage.class)) {
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
			host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
			host.getUpgradeHandler().setStackInSlot(1, new ItemStack(ModItems.BATTERY_UPGRADE.get()));
			FluidResource water = FluidResource.of(Fluids.WATER);
			try (Transaction tx = Transaction.openRoot()) {
				host.getFluidHandler().orElseThrow().insert(0, water, 1000, tx);
				host.getEnergyHandler().orElseThrow().insert(100, tx);
				tx.commit();
			}
			try (Transaction tx = Transaction.openRoot()) {
				host.getFluidHandler().orElseThrow().extract(0, water, 250, tx);
				host.getEnergyHandler().orElseThrow().extract(25, tx);
				tx.commit();
			}

			BackpackLinkedStorageHostWrapper restarted = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));

			assertEquals(750, restarted.getFluidHandler().orElseThrow().getAmountAsLong(0));
			assertEquals(75, restarted.getEnergyHandler().orElseThrow().getAmountAsInt());
			storage.verifyNoInteractions();
		}
	}

	@Test
	void getFluidHandlerAndEnergyStorageRebindAfterNativeUpgradeRemovalAndReplacement() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
		host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
		host.getUpgradeHandler().setStackInSlot(1, new ItemStack(ModItems.BATTERY_UPGRADE.get()));
		ResourceHandler<FluidResource> fluid = host.getFluidHandler().orElseThrow();
		EnergyHandler energy = host.getEnergyHandler().orElseThrow();

		host.getUpgradeHandler().setStackInSlot(0, ItemStack.EMPTY);
		host.getUpgradeHandler().setStackInSlot(1, ItemStack.EMPTY);
		boolean fluidAbsentAfterRemoval = host.getFluidHandler().isEmpty();
		boolean energyAbsentAfterRemoval = host.getEnergyHandler().isEmpty();
		host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
		host.getUpgradeHandler().setStackInSlot(1, new ItemStack(ModItems.BATTERY_UPGRADE.get()));

		assertTrue(fluidAbsentAfterRemoval);
		assertTrue(energyAbsentAfterRemoval);
		assertNotSame(fluid, host.getFluidHandler().orElseThrow());
		assertNotSame(energy, host.getEnergyHandler().orElseThrow());
		assertSame(host.getFluidHandler().orElseThrow(), host.getFluidHandler().orElseThrow());
		assertSame(host.getEnergyHandler().orElseThrow(), host.getEnergyHandler().orElseThrow());
	}

	@Test
	void upgradeInvalidationNotifiesLinkedContentsAfterResourceCachesAreCleared() {
		AtomicReference<BackpackLinkedStorageHostWrapper> hostRef = new AtomicReference<>();
		AtomicReference<Boolean> removing = new AtomicReference<>(false);
		AtomicReference<Integer> invalidations = new AtomicReference<>(0);
		TestContents contents = new TestContents() {
			@Override
			public void onHandlersInvalidated() {
				if (removing.get()) {
					assertTrue(hostRef.get().getFluidHandler().isEmpty());
				}
				invalidations.set(invalidations.get() + 1);
			}
		};
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
		hostRef.set(host);
		host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
		host.getFluidHandler().orElseThrow();
		int beforeRemoval = invalidations.get();

		removing.set(true);
		host.getUpgradeHandler().setStackInSlot(0, ItemStack.EMPTY);

		assertTrue(invalidations.get() > beforeRemoval);
		assertTrue(host.getFluidHandler().isEmpty());
	}

	@Test
	void onVirtualCarrierChangedRebindsNativeResourcesWithoutLosingCanonicalTransfers() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
		host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
		host.getUpgradeHandler().setStackInSlot(1, new ItemStack(ModItems.BATTERY_UPGRADE.get()));
		ResourceHandler<FluidResource> fluid = host.getFluidHandler().orElseThrow();
		EnergyHandler energy = host.getEnergyHandler().orElseThrow();
		try (Transaction tx = Transaction.openRoot()) {
			fluid.insert(0, FluidResource.of(Fluids.WATER), 1000, tx);
			energy.insert(100, tx);
			tx.commit();
		}

		host.onVirtualCarrierChanged(serialize(new ItemStack(ModItems.NETHERITE_BACKPACK.get())));

		assertNotSame(fluid, host.getFluidHandler().orElseThrow());
		assertNotSame(energy, host.getEnergyHandler().orElseThrow());
		assertEquals(1000, host.getFluidHandler().orElseThrow().getAmountAsLong(0));
		assertEquals(100, host.getEnergyHandler().orElseThrow().getAmountAsInt());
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
			host.getSettingsHandler().getTypeCategory(MainSettingsCategory.class).setValue(data -> data.setAnotherPlayerCanOpen(false));
			host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.ADVANCED_REFILL_UPGRADE.get()));

			assertTrue(contents.contents().inventory().stacks().getFirst().is(Items.DIAMOND));
			assertTrue(contents.contents().settings().getCategoryData(MainSettingsCategory.NAME) != null);
			assertTrue(contents.contents().upgrades().stacks().getFirst().is(ModItems.ADVANCED_REFILL_UPGRADE.get()));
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

		contents.setContents(contents.groupId(), new ContainerContents());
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
		assertSame(physicalBackpack.getRenderDataHandler(), facade.getRenderDataHandler());
		assertEquals("Primary Backpack", facade.getDisplayName().getString());
		assertEquals(0x112233, facade.getMainColor());
		assertEquals(0x445566, facade.getAccentColor());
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

			host.onVirtualCarrierChanged(serialize(renamedPrimary));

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
	void onCanonicalContentsChangedSkipsProjectionHandlerForOrdinaryContentsMove() {
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		int[] projectionCallbacks = {0};
		facade.refreshPhysicalProjection();
		RenderData physicalRenderData = facade.getBackpack().get(ModCoreDataComponents.RENDER_DATA);

		host.getInventoryHandler().setStackInSlot(0, new ItemStack(Items.DIAMOND));
		facade.setCanonicalContentsChangedHandler(() -> projectionCallbacks[0]++);
		facade.onCanonicalContentsChanged();

		assertEquals(0, projectionCallbacks[0]);
		assertSame(physicalRenderData, facade.getBackpack().get(ModCoreDataComponents.RENDER_DATA));
	}

	@Test
	void setColumnsTakenProjectsCanonicalColumnsToEveryLinkedFacade() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper primary = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		LinkedStorageBackpackWrapper secondary = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.GOLD_BACKPACK.get())), host);
		int initialSlots = host.getInventoryHandler().size();
		int[] projectionCallbacks = {0};
		primary.setCanonicalContentsChangedHandler(() -> projectionCallbacks[0]++);

		primary.setColumnsTaken(3, true);
		primary.onContentsUpdated();
		primary.onCanonicalContentsChanged();
		secondary.onCanonicalContentsChanged();

		assertEquals(3, host.getColumnsTaken());
		assertEquals(3, contents.columnsTaken);
		assertEquals(3, primary.getColumnsTaken());
		assertEquals(3, secondary.getColumnsTaken());
		assertEquals(3, primary.getBackpack().getOrDefault(ModDataComponents.COLUMNS_TAKEN, 0));
		assertEquals(3, secondary.getBackpack().getOrDefault(ModDataComponents.COLUMNS_TAKEN, 0));
		assertEquals(initialSlots - (host.getNumberOfSlotRows() * 3), host.getInventoryHandler().size());
		assertEquals(1, projectionCallbacks[0]);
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
		host.getRenderDataHandler().setBatteryRenderData(new RenderData.BatteryRenderData(0.5F));
		int[] notifications = {0};
		facade.setCanonicalContentsChangedHandler(() -> notifications[0]++);

		facade.onCanonicalContentsChanged();

		assertEquals(0.5F, facade.getRenderDataHandler().getBatteryRenderData().orElseThrow().chargeRatio());
		assertEquals(1, notifications[0]);
	}

	@Test
	void onCanonicalContentsChangedProjectsSleepingBagRollChangesToBothPhysicalEndpoints() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper primary = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		LinkedStorageBackpackWrapper secondary = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.IRON_BACKPACK.get())), host);
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, BlockPos.ZERO), BlockPos.ZERO.south(2), Direction.SOUTH,
				UUID.randomUUID());
		host.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.SLEEPING_UPGRADE.get()));
		SleepingUpgradeWrapper upgrade = SleepingBagService.getUpgrade(host).orElseThrow();

		primary.onCanonicalContentsChanged();
		secondary.onCanonicalContentsChanged();

		assertTrue(hasPhysicalRoll(primary));
		assertTrue(hasPhysicalRoll(secondary));

		int revisionBeforeDeployment = contents.renderDirtyCount;

		upgrade.setDeployment(Optional.of(deployment));
		primary.onCanonicalContentsChanged();
		secondary.onCanonicalContentsChanged();

		assertTrue(contents.renderDirtyCount > revisionBeforeDeployment);
		assertFalse(hasPhysicalRoll(primary));
		assertFalse(hasPhysicalRoll(secondary));

		int revisionBeforePacking = contents.renderDirtyCount;

		upgrade.setDeployment(Optional.empty());
		primary.onCanonicalContentsChanged();
		secondary.onCanonicalContentsChanged();

		assertTrue(contents.renderDirtyCount > revisionBeforePacking);
		assertTrue(hasPhysicalRoll(primary));
		assertTrue(hasPhysicalRoll(secondary));
	}

	private static boolean hasPhysicalRoll(LinkedStorageBackpackWrapper endpoint) {
		return SleepingBagService.hasRolledBag(endpoint.getBackpack().getOrDefault(ModCoreDataComponents.RENDER_DATA, RenderData.EMPTY));
	}

	@Test
	void onCanonicalContentsChangedPreservesCustomSleepingBagTint() {
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper endpoint = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		int tint = 0x112233;
		SleepingUpgradeItem.setColor(upgrade, tint);
		host.getRenderDataHandler().setUpgradeItems(List.of(upgrade));

		endpoint.onCanonicalContentsChanged();

		RenderData projected = endpoint.getBackpack().getOrDefault(ModCoreDataComponents.RENDER_DATA, RenderData.EMPTY);
		RegistryOps<Tag> ops = REGISTRY_ACCESS.createSerializationContext(NbtOps.INSTANCE);
		Tag encoded = RenderData.CODEC.encodeStart(ops, projected).getOrThrow();
		RenderData decoded = RenderData.CODEC.parse(ops, encoded).getOrThrow();

		assertEquals(tint, SleepingBagService.getRenderUpgrade(decoded).orElseThrow().get(ModDataComponents.SLEEPING_BAG_COLOR.get()));
		assertEquals(tint, SleepingBagService.getRenderColor(decoded));
	}

	@Test
	void endpointRenderDataChangesArePromotedToCanonicalHost() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);

		facade.getRenderDataHandler().setTankRenderData(TankPosition.LEFT, new RenderData.TankRenderData(net.neoforged.neoforge.fluids.FluidStack.EMPTY, 0.5F));

		assertTrue(host.getRenderDataHandler().getTankRenderData().containsKey(TankPosition.LEFT));
		assertEquals(1, contents.renderDirtyCount);
	}

	@Test
	void onCanonicalContentsChangedProjectsItemDisplayRenderDataToPhysicalFacade() {
		try (MockedStatic<RegistryHelper> registryHelper = Mockito.mockStatic(RegistryHelper.class, Mockito.CALLS_REAL_METHODS)) {
			registryHelper.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(REGISTRY_ACCESS));
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get()));
			LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
			int[] projectionCallbacks = {0};
			host.getInventoryHandler().setStackInSlot(0, new ItemStack(Items.DIAMOND));
			host.getSettingsHandler().getTypeCategory(ItemDisplaySettingsCategory.class).selectSlot(0);
			facade.setCanonicalContentsChangedHandler(() -> projectionCallbacks[0]++);
			facade.onCanonicalContentsChanged();

			assertEquals(1, facade.getRenderDataHandler().getDisplayData().displayItems().size());
			assertEquals(host.getRenderDataHandler().getData(), facade.getRenderDataHandler().getData());
			assertEquals(1, projectionCallbacks[0]);
		}
	}

	@Test
	void fromPhysicalStackReadsProjectedEndpointDisplayDataWithoutResolvingContents() {
		try (MockedStatic<RegistryHelper> registryHelper = Mockito.mockStatic(RegistryHelper.class, Mockito.CALLS_REAL_METHODS)) {
			registryHelper.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(REGISTRY_ACCESS));
			BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get()));
			LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
			host.getInventoryHandler().setStackInSlot(0, new ItemStack(Items.DIAMOND));
			host.getSettingsHandler().getTypeCategory(ItemDisplaySettingsCategory.class).selectSlot(0);
			facade.onCanonicalContentsChanged();

			assertEquals(1, facade.getBackpack().get(ModCoreDataComponents.RENDER_DATA).display().displayItems().size());
		}
	}

	@Test
	void fromPhysicalStackReadsProjectedEndpointTankDataWithoutResolvingContents() {
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(), new ItemStack(ModItems.BACKPACK.get()));
		LinkedStorageBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get())), host);
		int[] projectionCallbacks = {0};
		host.getRenderDataHandler().setTankRenderData(TankPosition.LEFT, new RenderData.TankRenderData(net.neoforged.neoforge.fluids.FluidStack.EMPTY, 0.5F));
		facade.setCanonicalContentsChangedHandler(() -> projectionCallbacks[0]++);
		facade.onCanonicalContentsChanged();

		assertTrue(facade.getBackpack().get(ModCoreDataComponents.RENDER_DATA).tanks().containsKey(TankPosition.LEFT));
		assertEquals(1, projectionCallbacks[0]);
	}

	@Test
	void closeUnsubscribesGroupListenerOnce() {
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
	void synchronizeRenderProjectionProjectsCarriedEndpointRenderDataWithoutOrdinaryWrapper() {
		UUID groupId = UUID.randomUUID();
		ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
		endpoint.set(ModCoreDataComponents.LINKED_STORAGE_ENDPOINT, new LinkedStorageEndpointData(groupId, UUID.randomUUID()));
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(new TestContents(groupId), new ItemStack(ModItems.BACKPACK.get()));
		host.getRenderDataHandler().setBatteryRenderData(new RenderData.BatteryRenderData(0.25F));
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
			host.getRenderDataHandler().setBatteryRenderData(new RenderData.BatteryRenderData(0.75F));
			assertFalse(BackpackLinkedStorageResolver.synchronizeRenderProjection(level, endpoint));
			assertEquals(0.25F, endpoint.get(ModCoreDataComponents.RENDER_DATA).battery().orElseThrow().chargeRatio());
			assertTrue(BackpackLinkedStorageResolver.synchronizeRenderProjection(level, endpoint));
		}

		assertEquals(0.75F, endpoint.get(ModCoreDataComponents.RENDER_DATA).battery().orElseThrow().chargeRatio());
		assertEquals(1L, endpoint.get(ModCoreDataComponents.LINKED_STORAGE_RENDER_REVISION));
	}

	@Test
	void getRenderDataHandlerMarksCanonicalBindingRenderDirtyWhenStateChanges() {
		TestContents contents = new TestContents();
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.BACKPACK.get()));

		host.getRenderDataHandler().setBatteryRenderData(new RenderData.BatteryRenderData(0.5F));

		assertEquals(0, contents.dirtyCount);
		assertEquals(1, contents.renderDirtyCount);
	}

	@Test
	void getUpgradeHandlerRemovingLastTankUpdatesOtherLinkedBackpackRenderData() {
		AtomicReference<LinkedStorageBackpackWrapper> primary = new AtomicReference<>();
		AtomicReference<LinkedStorageBackpackWrapper> secondary = new AtomicReference<>();
		TestContents contents = new TestContents() {
			@Override
			public void markRenderDirty() {
				super.markRenderDirty();
				primary.get().onCanonicalContentsChanged();
				secondary.get().onCanonicalContentsChanged();
			}
		};
		BackpackLinkedStorageHostWrapper host = new BackpackLinkedStorageHostWrapper(contents, new ItemStack(ModItems.DIAMOND_BACKPACK.get()));
		primary.set(new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.DIAMOND_BACKPACK.get())), host));
		secondary.set(new LinkedStorageBackpackWrapper(new BackpackWrapper(new ItemStack(ModItems.DIAMOND_BACKPACK.get())), host));
		host.getUpgradeHandler().getSlotWrappers();
		secondary.get().getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.TANK_UPGRADE.get()));
		assertTrue(primary.get().getBackpack().get(ModCoreDataComponents.RENDER_DATA).tanks().containsKey(TankPosition.LEFT));
		assertTrue(secondary.get().getBackpack().get(ModCoreDataComponents.RENDER_DATA).tanks().containsKey(TankPosition.LEFT));
		int renderDirtyCountAfterInsertion = contents.renderDirtyCount;

		secondary.get().getUpgradeHandler().setStackInSlot(0, ItemStack.EMPTY);

		assertTrue(host.getRenderDataHandler().getTankRenderData().isEmpty());
		assertTrue(contents.renderDirtyCount > renderDirtyCountAfterInsertion);
		assertTrue(primary.get().getBackpack().get(ModCoreDataComponents.RENDER_DATA).tanks().isEmpty());
		assertTrue(secondary.get().getBackpack().get(ModCoreDataComponents.RENDER_DATA).tanks().isEmpty());
	}

	@Test
	void updateContentsReplacesRoots() {
		UUID groupId = UUID.randomUUID();
		ContainerContents currentContents = new ContainerContents();
		currentContents.inventory().stacks().add(new ItemStack(Items.DIAMOND));

		ClientLinkedStorageContents.clear();
		assertTrue(ClientLinkedStorageContents.getContents(groupId).isEmpty());
		ClientLinkedStorageContents.updateContents(groupId, 2, currentContents, Component.literal("Main Backpack"), 36, 4, 0);

		ContainerContents syncedContents = ClientLinkedStorageContents.getContents(groupId).orElseThrow().contents();
		assertTrue(syncedContents.inventory().stacks().getFirst().is(Items.DIAMOND));
		assertEquals("Main Backpack", ClientLinkedStorageContents.getGroupName(groupId).orElseThrow().getString());
		ClientLinkedStorageContents.clear();
	}

	@Test
	void getContentsRetainsLastUpdateAfterCacheClear() {
		UUID groupId = UUID.randomUUID();
		ContainerContents contents = new ContainerContents();
		contents.inventory().stacks().add(new ItemStack(Items.DIAMOND));

		ClientLinkedStorageContents.clear();
		ClientLinkedStorageContents.updateContents(groupId, 1, contents, Component.literal("Main Backpack"), 36, 4, 2);
		ILinkedStorageContents linkedContents = ClientLinkedStorageContents.getContents(groupId).orElseThrow();
		ClientLinkedStorageContents.clear();

		assertTrue(linkedContents.contents().inventory().stacks().getFirst().is(Items.DIAMOND));
		assertEquals(2, linkedContents.getColumnsTaken());
	}

	@Test
	void getGroupNameSharesClientGroupNameAcrossEndpointTooltips() {
		UUID groupId = UUID.randomUUID();

		ClientLinkedStorageContents.clear();
		ClientLinkedStorageContents.updateContents(groupId, 1, new ContainerContents(), Component.literal("Main Backpack"), 36, 4, 0);

		assertEquals("Main Backpack", ClientLinkedStorageContents.getGroupName(groupId).orElseThrow().getString());
		ClientLinkedStorageContents.clear();
	}

	@Test
	void copyCanonicalContentsMigratesOrdinaryRoot() {
		ItemStack physicalStack = new ItemStack(ModItems.BACKPACK.get());
		UUID ordinaryContentsId = UUID.randomUUID();
		ContainerContents ordinaryContents = new ContainerContents();
		ordinaryContents.inventory().stacks().add(new ItemStack(Items.DIAMOND));
		physicalStack.set(ModCoreDataComponents.STORAGE_UUID, ordinaryContentsId);
		BackpackStorage storage = Mockito.mock(BackpackStorage.class);
		ServerLevel level = Mockito.mock(ServerLevel.class);

		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class)) {
			backpackStorage.when(BackpackStorage::get).thenReturn(storage);
			Mockito.when(storage.getOrCreateBackpackContents(ordinaryContentsId)).thenReturn(ordinaryContents);
			BackpackLinkedStorageEndpointAdapter adapter = new BackpackLinkedStorageEndpointAdapter();

			ContainerContents canonicalRoot = adapter.copyCanonicalContents(level, physicalStack);

			assertTrue(canonicalRoot.inventory().stacks().getFirst().is(Items.DIAMOND));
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
		Mockito.when(linkedPlayer.level()).thenReturn(level);
		Mockito.when(unrelatedPlayer.level()).thenReturn(level);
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
		ContainerContents inventoryRoot = new ContainerContents();
		inventoryRoot.inventory().stacks().add(new ItemStack(Items.DIAMOND));
		ContainerContents upgradeRoot = new ContainerContents();
		upgradeRoot.upgrades().stacks().add(new ItemStack(ModItems.ADVANCED_REFILL_UPGRADE.get()));
		ContainerContents emptyRoot = new ContainerContents();
		ContainerContents settingsRoot = new ContainerContents();
		ContainerContents partitionerRoot = new ContainerContents(new ContainerContents.InventoryData(),
				new ContainerContents.PartitionerData(new int[]{0}, List.of("partition")), new ContainerContents.UpgradeData(),
				new ContainerContents.SettingsData());

		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class, Mockito.CALLS_REAL_METHODS)) {
			backpackStorage.when(BackpackStorage::get).thenReturn(storage);
			for (ContainerContents contents : List.of(inventoryRoot, upgradeRoot)) {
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
			Mockito.when(storage.getBackpackContents(emptyContentsId)).thenReturn(Optional.of(emptyRoot));

			assertTrue(adapter.isCompatible(level, emptyEndpoint, descriptor));
			for (ContainerContents contents : List.of(settingsRoot, partitionerRoot)) {
				UUID contentsId = UUID.randomUUID();
				ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
				endpoint.set(ModCoreDataComponents.STORAGE_UUID, contentsId);
				Mockito.when(storage.getBackpackContents(contentsId)).thenReturn(Optional.of(contents));

				assertTrue(adapter.isCompatible(level, endpoint, descriptor));
			}

			Mockito.verify(storage, Mockito.never()).removeBackpackContents(Mockito.any());
		}
	}

	@Test
	void getCompatibilityAllowsAllocatedButEmptyInventoryAndUpgrades() {
		ServerLevel level = Mockito.mock(ServerLevel.class);
		BackpackStorage storage = Mockito.mock(BackpackStorage.class);
		BackpackLinkedStorageEndpointAdapter adapter = new BackpackLinkedStorageEndpointAdapter();
		LinkedStorageHostDescriptor descriptor = new LinkedStorageHostDescriptor(adapter.factoryId(), new CompoundTag());
		ContainerContents allocatedEmptyContents = new ContainerContents(new ContainerContents.InventoryData(NonNullList.withSize(1, ItemStack.EMPTY)),
				new ContainerContents.PartitionerData(), new ContainerContents.UpgradeData(NonNullList.withSize(1, ItemStack.EMPTY)),
				new ContainerContents.SettingsData());
		UUID contentsId = UUID.randomUUID();
		ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
		endpoint.set(ModCoreDataComponents.STORAGE_UUID, contentsId);

		try (MockedStatic<BackpackStorage> backpackStorage = Mockito.mockStatic(BackpackStorage.class, Mockito.CALLS_REAL_METHODS)) {
			backpackStorage.when(BackpackStorage::get).thenReturn(storage);
			Mockito.when(storage.getBackpackContents(contentsId)).thenReturn(Optional.of(allocatedEmptyContents));

			assertTrue(adapter.isCompatible(level, endpoint, descriptor));
			assertEquals(ILinkedStorageEndpointAdapter.Compatibility.COMPATIBLE, adapter.getCompatibility(level, endpoint, descriptor));
		}
	}

	@Test
	void getCompatibilityTreatsUnknownStorageUuidAsEmptyWithoutCreatingOrDirtyingStorage() {
		ServerLevel level = Mockito.mock(ServerLevel.class);
		LevelEvent.Load loadEvent = Mockito.mock(LevelEvent.Load.class);
		Level clientLevel = Mockito.mock(Level.class);
		Mockito.when(loadEvent.getLevel()).thenReturn(clientLevel);
		Mockito.when(clientLevel.isClientSide()).thenReturn(true);
		BackpackStorage.onClientWorldLoad(loadEvent);
		BackpackStorage storage = BackpackStorage.get();
		storage.setDirty(false);
		BackpackLinkedStorageEndpointAdapter adapter = new BackpackLinkedStorageEndpointAdapter();
		ItemStack endpoint = new ItemStack(ModItems.BACKPACK.get());
		UUID unknownStorageId = UUID.randomUUID();
		endpoint.set(ModCoreDataComponents.STORAGE_UUID, unknownStorageId);

		assertEquals(ILinkedStorageEndpointAdapter.Compatibility.COMPATIBLE,
				adapter.getCompatibility(level, endpoint, new LinkedStorageHostDescriptor(adapter.factoryId(), new CompoundTag())));

		assertTrue(storage.getBackpackContents(unknownStorageId).isEmpty());
		assertFalse(storage.isDirty());
	}

	@Test
	void getCompatibilityAcceptsStandardStorageHostsButRejectsLimitedBarrelsWithoutResolvingOrdinaryContents() {
		BackpackLinkedStorageEndpointAdapter adapter = new BackpackLinkedStorageEndpointAdapter();
		ServerLevel level = Mockito.mock(ServerLevel.class);
		Identifier storageFactory = Identifier.parse("sophisticatedstorage:storage");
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
		assertFalse(adapter.acceptsHostFactory(Identifier.parse("other:host")));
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
				.thenReturn(Optional.of(new LinkedStorageHostDescriptor(Identifier.parse("sophisticatedstorage:storage"), new CompoundTag())));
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
		LinkedStorageHostDescriptor descriptor = new LinkedStorageHostDescriptor(adapter.factoryId(), serialize(primary));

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
		assertEquals(primary.get(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS), clientHost.getInventoryHandler().size());
	}

	@Test
	void bindEndpointTransfersPrimaryColumnsTakenToCanonicalContentsBinding() {
		UUID groupId = UUID.randomUUID();
		ItemStack primary = new ItemStack(ModItems.BACKPACK.get());
		primary.set(ModDataComponents.COLUMNS_TAKEN, 3);
		BackpackLinkedStorageEndpointAdapter adapter = new BackpackLinkedStorageEndpointAdapter();
		ServerLevel level = Mockito.mock(ServerLevel.class);
		LinkedStorageGroupsSavedData savedData = Mockito.mock(LinkedStorageGroupsSavedData.class);
		LinkedStorageGroupManager manager = Mockito.mock(LinkedStorageGroupManager.class);
		TestContents canonicalContents = new TestContents(groupId);
		LinkedStorageHostDescriptor descriptor = new LinkedStorageHostDescriptor(adapter.factoryId(), serialize(new ItemStack(ModItems.BACKPACK.get())));

		Mockito.when(level.registryAccess()).thenReturn(REGISTRY_ACCESS);
		Mockito.when(savedData.manager()).thenReturn(manager);
		Mockito.when(manager.getHostDescriptor(groupId)).thenReturn(Optional.of(descriptor));
		Mockito.when(manager.isPrimaryEndpoint(Mockito.eq(groupId), Mockito.any())).thenReturn(true);
		Mockito.when(manager.resolveContents(groupId)).thenReturn(Optional.of(canonicalContents));
		try (MockedStatic<LinkedStorageGroupsSavedData> groupsSavedData = Mockito.mockStatic(LinkedStorageGroupsSavedData.class)) {
			groupsSavedData.when(() -> LinkedStorageGroupsSavedData.get(level)).thenReturn(savedData);
			adapter.bindEndpoint(level, primary, new LinkedStorageEndpointData(groupId, UUID.randomUUID()));
		}

		assertEquals(3, canonicalContents.getColumnsTaken());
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
		LinkedStorageHostDescriptor descriptor = new LinkedStorageHostDescriptor(BackpackLinkedStorageHostWrapper.FACTORY_ID, serialize(source));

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
		ItemStack upgradedCarrier = ItemStack.CODEC.parse(NbtOps.INSTANCE, descriptorCaptor.getValue().virtualCarrier()).getOrThrow();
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
			Mockito.when(manager.getHostDescriptor(groupId)).thenReturn(Optional
					.of(new LinkedStorageHostDescriptor(BackpackLinkedStorageHostWrapper.FACTORY_ID, serialize(new ItemStack(ModItems.BACKPACK.get())))));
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
	void resolveUsesForeignStorageHostForServerEndpoint() {
		UUID groupId = UUID.randomUUID();
		ItemStack stack = linkedEndpoint(groupId);
		ServerLevel level = Mockito.mock(ServerLevel.class);
		LinkedStorageGroupsSavedData savedData = Mockito.mock(LinkedStorageGroupsSavedData.class);
		LinkedStorageGroupManager manager = Mockito.mock(LinkedStorageGroupManager.class);
		IStorageWrapper host = Mockito.mock(IStorageWrapper.class, Mockito.withSettings().extraInterfaces(ILinkedStorageVirtualHost.class));
		InventoryHandler inventory = Mockito.mock(InventoryHandler.class);
		Mockito.when(host.getInventoryHandler()).thenReturn(inventory);
		Mockito.when(manager.isEndpointMember(Mockito.eq(groupId), Mockito.any())).thenReturn(true);
		Mockito.when(manager.resolveVirtualHost(groupId)).thenReturn(Optional.of((ILinkedStorageVirtualHost) host));
		Mockito.when(savedData.manager()).thenReturn(manager);
		Mockito.when(manager.subscribeToGroupChanges(Mockito.eq(groupId), Mockito.any())).thenReturn(() -> {
		});
		try (MockedStatic<LinkedStorageGroupsSavedData> groups = Mockito.mockStatic(LinkedStorageGroupsSavedData.class);
				MockedStatic<BackpackLinkedStorageEndpointAdapter> endpointAdapter = Mockito.mockStatic(BackpackLinkedStorageEndpointAdapter.class)) {
			groups.when(() -> LinkedStorageGroupsSavedData.get(level)).thenReturn(savedData);
			IBackpackWrapper resolved = BackpackLinkedStorageResolver.resolve(level, stack).orElseThrow();

			assertSame(inventory, resolved.getInventoryHandler());
			assertFalse(resolved.supportsBackpackContents());
			assertFalse(BackpackLinkedStorageResolver.resolveCanonicalHost(level, stack).orElseThrow().supportsBackpackContents());
			assertTrue(BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(level, stack).isEmpty());
			endpointAdapter.verify(() -> BackpackLinkedStorageEndpointAdapter.synchronizeEndpointProfile(level, stack));
		}
	}

	@Test
	void cloneBackpackExcludesForeignLinkedChildFromOrdinaryCopy() {
		UUID groupId = UUID.randomUUID();
		ItemStack child = linkedEndpoint(groupId);
		IStorageWrapper host = Mockito.mock(IStorageWrapper.class);
		UpgradeHandler hostUpgrades = Mockito.mock(UpgradeHandler.class);
		Mockito.when(host.getContentsUuid()).thenReturn(Optional.of(groupId));
		Mockito.when(host.getUpgradeHandler()).thenReturn(hostUpgrades);
		IBackpackWrapper facade = new LinkedStorageBackpackWrapper(new BackpackWrapper(child), host);
		BackpackWrapper parent = new BackpackWrapper(new ItemStack(ModItems.BACKPACK.get()));
		InventoryHandler inventory = parent.getInventoryHandler();
		UUID parentId = parent.getContentsUuid().orElseThrow();
		BackpackStorage storage = BackpackStorage.get();
		ItemStack clone = ItemStack.EMPTY;

		try (MockedStatic<BackpackLinkedStorageResolver> resolver = Mockito.mockStatic(BackpackLinkedStorageResolver.class)) {
			resolver.when(() -> BackpackLinkedStorageResolver.resolveServerCanonicalHost(Mockito.any(ItemStack.class))).thenReturn(Optional.of(facade));
			parent.getUpgradeHandler().setStackInSlot(0, new ItemStack(ModItems.INCEPTION_UPGRADE.get()));
			assertTrue(inventory.isItemValid(0, child));
			inventory.setStackInSlotInternal(0, child.copy());
			ItemStack diamonds = new ItemStack(Items.DIAMOND, 7);
			inventory.setStackInSlotInternal(1, diamonds.copy());

			clone = parent.cloneBackpack();

			UUID cloneId = clone.get(ModCoreDataComponents.STORAGE_UUID);
			assertNotEquals(parentId, cloneId);
			ContainerContents clonedContents = storage.getBackpackContents(cloneId).orElseThrow();
			assertTrue(clonedContents.inventory().stacks().getFirst().isEmpty());
			assertTrue(ItemStack.matches(diamonds, clonedContents.inventory().stacks().get(1)));
			ContainerContents originalContents = storage.getBackpackContents(parentId).orElseThrow();
			assertTrue(ItemStack.matches(child, originalContents.inventory().stacks().getFirst()));
			assertTrue(ItemStack.matches(diamonds, originalContents.inventory().stacks().get(1)));
		} finally {
			storage.removeBackpackContents(parentId);
			Optional.ofNullable(clone.get(ModCoreDataComponents.STORAGE_UUID)).ifPresent(storage::removeBackpackContents);
		}
	}

	@Test
	void placedForeignLinkedBackpackExposesCanonicalInventoryWithoutBackpackLootUnpacking() throws ReflectiveOperationException {
		ItemStack stack = new ItemStack(ModItems.BACKPACK.get());
		IBackpackWrapper wrapper = Mockito.mock(IBackpackWrapper.class);
		ITrackedContentsItemResourceHandler inventory = Mockito.mock(ITrackedContentsItemResourceHandler.class);
		Mockito.when(wrapper.getBackpack()).thenReturn(stack);
		Mockito.when(wrapper.getInventoryForInputOutput()).thenReturn(inventory);
		BackpackBlockEntity block = new BackpackBlockEntity(BlockPos.ZERO, ModBlocks.BACKPACK.get().defaultBlockState());
		block.setLevel(Mockito.mock(ServerLevel.class));
		setBackpackWrapper(block, wrapper);

		assertSame(inventory, block.getExternalItemHandler(null));
		Mockito.verify(wrapper, Mockito.never()).fillWithLootAndExtraItems(Mockito.any(), Mockito.any());
	}

	@Test
	void resolveUsesRegisteredForeignHostDescriptorOnClient() {
		UUID groupId = UUID.randomUUID();
		Identifier factoryId = Identifier.parse("sophisticatedbackpacks:test_foreign_client_host");
		IStorageWrapper host = Mockito.mock(IStorageWrapper.class, Mockito.withSettings().extraInterfaces(ILinkedStorageVirtualHost.class));
		InventoryHandler inventory = Mockito.mock(InventoryHandler.class);
		Mockito.when(host.getInventoryHandler()).thenReturn(inventory);
		LinkedStorageHostFactories.register(factoryId, (contents, virtualCarrier) -> (ILinkedStorageVirtualHost) host);
		CompoundTag descriptor = new CompoundTag();
		descriptor.putString(LinkedStorageHostDescriptor.FACTORY_ID_TAG, factoryId.toString());
		descriptor.put(LinkedStorageHostDescriptor.VIRTUAL_CARRIER_TAG, new CompoundTag());
		ClientLinkedStorageContents.clear();
		try {
			ClientLinkedStorageContents.updateContents(groupId, 1, new ContainerContents(), Component.empty(), 27, 1, 0);
			ClientLinkedStorageContents.updateHostDescriptor(groupId, descriptor);
			IBackpackWrapper resolved = BackpackLinkedStorageResolver.resolve(Mockito.mock(Level.class), linkedEndpoint(groupId)).orElseThrow();
			assertSame(inventory, resolved.getInventoryHandler());
			assertFalse(resolved.supportsBackpackContents());
		} finally {
			ClientLinkedStorageContents.clear();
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
		ClientLinkedStorageContents.updateContents(groupId, 1, new ContainerContents(), Component.empty(), ModItems.BACKPACK.get().getNumberOfSlots(),
				ModItems.BACKPACK.get().getNumberOfUpgradeSlots(), 2);

		IBackpackWrapper resolved = BackpackLinkedStorageResolver.resolve(Mockito.mock(Level.class), secondary).orElseThrow();

		assertEquals(ModItems.BACKPACK.get().getNumberOfSlots() - 2 * resolved.getNumberOfSlotRows(), resolved.getInventoryHandler().size());
		assertEquals(ModItems.BACKPACK.get().getNumberOfUpgradeSlots(), resolved.getUpgradeHandler().size());
		ClientLinkedStorageContents.clear();
	}

	@Test
	void inventoryTickUpdatesClientCaptureProjectionWhenCanonicalUpgradeAvailabilityChanges() {
		ItemStack primary = linkedEndpoint(UUID.randomUUID());
		ServerLevel level = Mockito.mock(ServerLevel.class);
		Player player = Mockito.mock(Player.class);
		InventoryMenu inventoryMenu = Mockito.mock(InventoryMenu.class);
		setInventoryMenu(player, inventoryMenu);
		IBackpackWrapper canonicalHost = Mockito.mock(IBackpackWrapper.class);
		UpgradeHandler upgrades = Mockito.mock(UpgradeHandler.class);
		MobCatcherUpgradeWrapper catcher = Mockito.mock(MobCatcherUpgradeWrapper.class);
		Mockito.when(player.isSpectator()).thenReturn(false);
		Mockito.when(player.isDeadOrDying()).thenReturn(false);
		Mockito.when(player.level()).thenReturn(level);
		Mockito.when(player.blockPosition()).thenReturn(BlockPos.ZERO);
		Mockito.when(canonicalHost.getUpgradeHandler()).thenReturn(upgrades);
		Mockito.when(upgrades.getWrappersThatImplement(ITickableUpgrade.class)).thenReturn(List.of());
		try (MockedStatic<BackpackLinkedStorageResolver> resolver = Mockito.mockStatic(BackpackLinkedStorageResolver.class);
				MockedStatic<MobCatcherHandler> mobCatcher = Mockito.mockStatic(MobCatcherHandler.class)) {
			resolver.when(() -> BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(level, primary)).thenReturn(Optional.of(canonicalHost));
			mobCatcher.when(() -> MobCatcherHandler.getBestUpgrade(canonicalHost)).thenReturn(Optional.of(catcher), Optional.of(catcher), Optional.empty());
			ModItems.BACKPACK.get().inventoryTick(primary, level, player, EquipmentSlot.CHEST);
			assertTrue(primary.getOrDefault(ModDataComponents.LINKED_MOB_CATCHER, false));
			ModItems.BACKPACK.get().inventoryTick(primary, level, player, EquipmentSlot.CHEST);
			ModItems.BACKPACK.get().inventoryTick(primary, level, player, EquipmentSlot.CHEST);
			assertFalse(primary.getOrDefault(ModDataComponents.LINKED_MOB_CATCHER, false));
		}
		Mockito.verify(inventoryMenu, Mockito.times(2)).broadcastChanges();
	}

	@Test
	void inventoryTickDispatchesOnlyPrimaryLinkedEndpoint() {
		UUID groupId = UUID.randomUUID();
		ItemStack primary = linkedEndpoint(groupId);
		ItemStack secondary = linkedEndpoint(groupId);
		ServerLevel level = Mockito.mock(ServerLevel.class);
		Player player = Mockito.mock(Player.class);
		BlockPos playerPos = new BlockPos(4, 70, 9);
		IBackpackWrapper canonicalHost = Mockito.mock(IBackpackWrapper.class);
		UpgradeHandler upgrades = Mockito.mock(UpgradeHandler.class);
		ITickableUpgrade tickableUpgrade = Mockito.mock(ITickableUpgrade.class);

		Mockito.when(player.isSpectator()).thenReturn(false);
		Mockito.when(player.isDeadOrDying()).thenReturn(false);
		Mockito.when(player.level()).thenReturn(level);
		Mockito.when(player.blockPosition()).thenReturn(playerPos);
		Mockito.when(canonicalHost.getUpgradeHandler()).thenReturn(upgrades);
		Mockito.when(upgrades.getTypeWrappers(MobCatcherUpgradeItem.TYPE)).thenReturn(List.of());
		Mockito.when(upgrades.getWrappersThatImplement(ITickableUpgrade.class)).thenReturn(List.of(tickableUpgrade));

		try (MockedStatic<BackpackLinkedStorageResolver> resolver = Mockito.mockStatic(BackpackLinkedStorageResolver.class)) {
			resolver.when(() -> BackpackLinkedStorageResolver.synchronizeRenderProjection(level, primary)).thenReturn(false);
			resolver.when(() -> BackpackLinkedStorageResolver.synchronizeRenderProjection(level, secondary)).thenReturn(false);
			resolver.when(() -> BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(level, primary)).thenReturn(Optional.of(canonicalHost));
			resolver.when(() -> BackpackLinkedStorageResolver.resolvePrimaryCanonicalHost(level, secondary)).thenReturn(Optional.empty());

			ModItems.BACKPACK.get().inventoryTick(primary, level, player, null);
			ModItems.BACKPACK.get().inventoryTick(secondary, level, player, EquipmentSlot.CHEST);
		}

		Mockito.verify(tickableUpgrade).tick(player, level, playerPos);
		Mockito.verifyNoMoreInteractions(tickableUpgrade);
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

			ModItems.BACKPACK.get().inventoryTick(primary, level, nonPlayer, null);
			Config.SERVER.nerfsConfig.onlyWornBackpackTriggersUpgrades.set(true);
			ModItems.BACKPACK.get().inventoryTick(primary, level, player, null);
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
		net.p3pp3rf1y.sophisticatedcore.renderdata.RenderDataHandler renderDataHandler = Mockito
				.mock(net.p3pp3rf1y.sophisticatedcore.renderdata.RenderDataHandler.class);

		Mockito.when(storageWrapper.getContentsUuid()).thenReturn(Optional.of(storageUuid));
		Mockito.when(storageWrapper.getRenderDataHandler()).thenReturn(renderDataHandler);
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
			try (Transaction tx = Transaction.openRoot()) {
				wrapper.getDiscInventory().insert(0, ItemResource.of(new ItemStack(Items.STICK)), 1, tx);
				tx.commit();
			}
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
		return new BackpackUpgradeRecipe(new ShapedRecipe(new Recipe.CommonInfo(true), new CraftingRecipe.CraftingBookInfo(CraftingBookCategory.MISC, ""),
				new ShapedRecipePattern(1, 1, NonNullList.of(Optional.empty(), Optional.of(Ingredient.of(source))), Optional.empty()),
				ItemStackTemplate.fromNonEmptyStack(new ItemStack(result))));
	}

	private static CompoundTag serialize(ItemStack stack) {
		return (CompoundTag) ItemStack.CODEC.encodeStart(NbtOps.INSTANCE, stack).getOrThrow();
	}

	private static class TestBackpackDyeRecipe extends BackpackDyeRecipe {
		private TestBackpackDyeRecipe() {
			super(CraftingBookCategory.MISC);
		}

		private void applyColorsForTest(ItemStack stack, List<DyeColor> mainDyes, List<DyeColor> trimDyes) {
			applyColors(stack, mainDyes, trimDyes);
		}
	}

	private static class TestContents implements ILinkedStorageContents {
		private final UUID groupId;
		private ContainerContents contents = new ContainerContents();
		private int dirtyCount;
		private int renderDirtyCount;
		private int columnsTaken;
		private SortBy sortBy = SortBy.NAME;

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
		public ContainerContents getContents(UUID storageId) {
			return contents;
		}

		@Override
		public void setContents(UUID storageId, ContainerContents contents) {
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

		@Override
		public SortBy getSortBy() {
			return sortBy;
		}

		@Override
		public void setSortBy(SortBy sortBy) {
			this.sortBy = sortBy;
		}
	}
}
