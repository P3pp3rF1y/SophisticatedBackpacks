package net.p3pp3rf1y.sophisticatedbackpacks.backpack;

import com.mojang.serialization.Lifecycle;
import net.minecraft.SharedConstants;
import net.minecraft.core.Holder;
import net.minecraft.core.HolderLookup;
import net.minecraft.core.HolderSet;
import net.minecraft.core.Registry;
import net.minecraft.core.RegistryAccess;
import net.minecraft.core.UUIDUtil;
import net.minecraft.core.component.DataComponentMap;
import net.minecraft.core.component.DataComponents;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.core.registries.Registries;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.ListTag;
import net.minecraft.nbt.NbtIo;
import net.minecraft.nbt.NbtOps;
import net.minecraft.nbt.Tag;
import net.minecraft.resources.Identifier;
import net.minecraft.resources.RegistryOps;
import net.minecraft.resources.ResourceKey;
import net.minecraft.server.Bootstrap;
import net.minecraft.server.MinecraftServer;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.tags.TagKey;
import net.minecraft.util.datafix.DataFixers;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.item.component.BundleContents;
import net.minecraft.world.item.component.ItemContainerContents;
import net.minecraft.world.item.component.TooltipDisplay;
import net.minecraft.world.item.enchantment.Enchantment;
import net.minecraft.world.item.enchantment.Enchantments;
import net.minecraft.world.item.enchantment.ItemEnchantments;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.saveddata.SavedDataType;
import net.minecraft.world.level.storage.LevelResource;
import net.minecraft.world.level.storage.SavedDataStorage;
import net.neoforged.neoforge.event.level.LevelEvent;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedcore.SophisticatedCore;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.inventory.ContainerContents;
import net.p3pp3rf1y.sophisticatedcore.inventory.ItemStackKey;
import net.p3pp3rf1y.sophisticatedcore.settings.memory.MemorySettingsCategory;
import net.p3pp3rf1y.sophisticatedcore.settings.memory.MemorySettingsCategoryData;
import net.p3pp3rf1y.sophisticatedcore.util.RegistryHelper;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.UUID;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class BackpackStorageTest {
	private static final int MINECRAFT_1_21_1_DATA_VERSION = 3955;
	private static final int MEMORY_FILTER_SLOT = 1;
	private static final RegistryAccess REGISTRY_ACCESS = RegistryAccess.fromRegistryOfRegistries(BuiltInRegistries.REGISTRY);
	private static final HolderLookup.RegistryLookup<Enchantment> ENCHANTMENT_LOOKUP = new HolderLookup.RegistryLookup<>() {
		private final Holder.Reference<Enchantment> sharpness = Holder.Reference.createStandAlone(this, Enchantments.SHARPNESS);

		@Override
		public ResourceKey<? extends Registry<? extends Enchantment>> key() {
			return Registries.ENCHANTMENT;
		}

		@Override
		public Lifecycle registryLifecycle() {
			return Lifecycle.stable();
		}

		@Override
		public Optional<Holder.Reference<Enchantment>> get(ResourceKey<Enchantment> key) {
			return key.equals(Enchantments.SHARPNESS) ? Optional.of(sharpness) : Optional.empty();
		}

		@Override
		public Stream<Holder.Reference<Enchantment>> listElements() {
			return Stream.of(sharpness);
		}

		@Override
		public Optional<HolderSet.Named<Enchantment>> get(TagKey<Enchantment> tag) {
			return Optional.empty();
		}

		@Override
		public Stream<HolderSet.Named<Enchantment>> listTags() {
			return Stream.empty();
		}
	};

	private final List<Holder.Reference<Item>> temporarilyBoundItems = new ArrayList<>();

	@BeforeAll
	static void bootstrap() {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
		Bootstrap.validate();
	}

	@BeforeEach
	void supplyMissingItemComponents() {
		bindMissingComponents(64, Items.COBBLESTONE);
		bindMissingComponents(1, Items.DIAMOND_SWORD, Items.BUNDLE, Items.SHULKER_BOX, ModItems.CRAFTING_UPGRADE.get(), ModItems.AUTO_SMELTING_UPGRADE.get(),
				ModItems.PICKUP_UPGRADE.get(), ModItems.STONECUTTER_UPGRADE.get());
	}

	private void bindMissingComponents(int maxStackSize, Item... items) {
		DataComponentMap components = DataComponentMap.builder().set(DataComponents.MAX_STACK_SIZE, maxStackSize).build();
		for (Item item : items) {
			Holder.Reference<Item> holder = item.builtInRegistryHolder();
			if (!holder.areComponentsBound()) {
				temporarilyBoundItems.add(holder);
				holder.bindComponents(components);
			}
		}
	}

	@AfterEach
	void restoreUnboundItemComponents() {
		temporarilyBoundItems.forEach(holder -> holder.bindComponents(null));
	}

	@Test
	void legacyBackpackStorageListsDeserializeToCurrentStorage() {
		UUID backpackUuid = new UUID(1, 2);
		CompoundTag legacyStorage = new CompoundTag();
		legacyStorage.put("accessLogRecords", legacyAccessLogs(backpackUuid));
		legacyStorage.put("backpackContents", legacyBackpackContents(backpackUuid));

		BackpackStorage storage = BackpackStorage.legacyDeserialize(legacyStorage);

		assertEquals(1, storage.getAccessLogs().size());
		assertEquals("Player", storage.getAccessLogs().get(backpackUuid).playerName());
		assertEquals(2, storage.getOrCreateBackpackContents(backpackUuid).inventory().stacks().size());
	}

	@Test
	void legacyBackpackStorageKeepsEnchantedItems() {
		UUID backpackUuid = new UUID(1, 2);
		CompoundTag legacyStorage = new CompoundTag();
		CompoundTag backpackContents = new CompoundTag();
		CompoundTag contents = enchantedContents();
		backpackContents.put(backpackUuid.toString(), contents);
		legacyStorage.put("backpackContents", backpackContents);
		legacyStorage.put("accessLogRecords", new CompoundTag());

		RegistryOps<Tag> ops = registryOps();
		BackpackStorage storage = BackpackStorage.deserialize(legacyStorage, ops).orElseThrow();

		assertEquals(Items.DIAMOND_SWORD, storage.getOrCreateBackpackContents(backpackUuid).inventory().stacks().get(0).getItem());
	}

	@Test
	void updateMigratesTypedUuidMapWithoutTouchingUnrelatedNbt() {
		UUID backpackUuid = new UUID(1, 2);
		CompoundTag contents = enchantedContents();
		contents.getCompound("inventory").orElseThrow().put("stacks", stackList(legacyEnchantedSword()));
		CompoundTag unrelatedStack = legacyEnchantedSword();
		contents.put("other", unrelatedStack.copy());
		CompoundTag data = typedBackpackData(backpackUuid, contents);
		migrate1211(data);

		BackpackStorage storage = BackpackStorage.deserialize(data, registryOps()).orElseThrow();
		assertEquals(5, sharpnessLevel(storage.getBackpackContents(backpackUuid).orElseThrow().inventory().stacks().get(0)));
		assertEquals(unrelatedStack, contents.getCompound("other").orElseThrow());
	}

	@Test
	void updateMigratesLegacyCookingInventory() {
		CompoundTag components = new CompoundTag();
		components.put(SophisticatedCore.MOD_ID + ":cooking_inventory", legacyEnchantedSlots(2));
		CompoundTag contents = legacyUpgradeContents(2, legacyInventorySlot(1, upgradeStack("auto_smelting_upgrade", components)));

		ItemStack cooking = migrateLegacyContents(contents).upgrades().stacks().get(1);

		assertEquals(ModItems.AUTO_SMELTING_UPGRADE.get(), cooking.getItem());
		assertEnchantmentsHidden(assertEnchantedSlot(cooking.get(ModCoreDataComponents.COOKING_INVENTORY), 2));
	}

	@Test
	void updateMigratesLegacyUpgradeFilters() {
		UUID backpackUuid = new UUID(1, 2);
		CompoundTag smeltingComponents = new CompoundTag();
		smeltingComponents.put(SophisticatedCore.MOD_ID + ":input_filter_attributes", legacyEnchantedFilter());
		smeltingComponents.put(SophisticatedCore.MOD_ID + ":fuel_filter_attributes", legacyEnchantedFilter());
		CompoundTag pickupComponents = new CompoundTag();
		pickupComponents.put(SophisticatedCore.MOD_ID + ":filter_attributes", legacyEnchantedFilter());
		CompoundTag contents = enchantedContents();
		contents.getCompound("upgrades").orElseThrow().put("stacks",
				stackList(upgradeStack("auto_smelting_upgrade", smeltingComponents), upgradeStack("pickup_upgrade", pickupComponents)));
		CompoundTag data = typedBackpackData(backpackUuid, contents);

		migrate1211(data);
		BackpackStorage storage = BackpackStorage.deserialize(data, registryOps()).orElseThrow();
		List<ItemStack> upgrades = storage.getBackpackContents(backpackUuid).orElseThrow().upgrades().stacks();
		ItemStack cooking = upgrades.get(0);
		ItemStack pickup = upgrades.get(1);

		assertEquals(ModItems.AUTO_SMELTING_UPGRADE.get(), cooking.getItem());
		assertEquals(ModItems.PICKUP_UPGRADE.get(), pickup.getItem());
		assertAll(() -> assertEnchantedSlot(cooking.get(ModCoreDataComponents.INPUT_FILTER_ATTRIBUTES).filterItems(), 1),
				() -> assertEnchantedSlot(cooking.get(ModCoreDataComponents.FUEL_FILTER_ATTRIBUTES).filterItems(), 1),
				() -> assertEnchantedSlot(pickup.get(ModCoreDataComponents.FILTER_ATTRIBUTES).filterItems(), 1));
	}

	@Test
	void onWorldLoadPersistsMigratedLegacyInventory(@TempDir Path dataFolder) throws IOException {
		UUID backpackUuid = new UUID(1, 2);
		CompoundTag cobblestone = new CompoundTag();
		cobblestone.putString("id", "minecraft:cobblestone");
		cobblestone.putInt("count", 256);
		CompoundTag contents = legacyInventoryContents(3, legacyInventorySlot(0, legacyEnchantedSword()), legacyInventorySlot(2, cobblestone));
		Path legacyFile = legacyFile(dataFolder);
		write1211Backpack(dataFolder, backpackUuid, contents);
		byte[] originalFile = Files.readAllBytes(legacyFile);
		RegistryAccess.Frozen registries = diskRegistries();

		SavedDataType<BackpackStorage> type = loadAndSaveLegacyStorage(dataFolder, registries);

		assertTrue(Files.isRegularFile(currentFile(dataFolder)));
		assertArrayEquals(originalFile, Files.readAllBytes(legacyFile));
		try (SavedDataStorage reopened = openDiskStorage(dataFolder, registries)) {
			BackpackStorage current = reopened.get(type);
			assertNotNull(current);
			assertEquals("Player", current.getAccessLogs().get(backpackUuid).playerName());
			List<ItemStack> stacks = current.getBackpackContents(backpackUuid).orElseThrow().inventory().stacks();
			assertEquals(Items.DIAMOND_SWORD, stacks.get(0).getItem());
			assertTrue(stacks.get(1).isEmpty());
			assertEquals(Items.COBBLESTONE, stacks.get(2).getItem());
			assertEquals(256, stacks.get(2).getCount());
			assertEquals(5, sharpnessLevel(stacks.get(0)));
			assertEnchantmentsHidden(stacks.get(0));
		}
	}

	@Test
	void onWorldLoadPrefersCurrentStorageWithoutImportingLegacy(@TempDir Path dataFolder) throws IOException {
		UUID legacyUuid = new UUID(1, 2);
		UUID currentUuid = new UUID(3, 4);
		write1211Backpack(dataFolder, legacyUuid, legacyInventoryContents(1, legacyInventorySlot(0, legacyEnchantedSword())));
		writeCurrentAccessLog(dataFolder, currentUuid);
		RegistryAccess.Frozen registries = diskRegistries();
		ServerLevel level = legacyLevel(dataFolder, registries);

		try (SavedDataStorage diskStorage = spy(openDiskStorage(dataFolder, registries))) {
			SavedDataType<BackpackStorage> type = loadWorldStorage(level, diskStorage, registries);

			BackpackStorage current = diskStorage.get(type);
			assertNotNull(current);
			assertEquals("Current player", current.getAccessLogs().get(currentUuid).playerName());
			assertFalse(current.getAccessLogs().containsKey(legacyUuid));
			assertTrue(current.getBackpackContents(legacyUuid).isEmpty());
			verify(level.getServer(), never()).getFixerUpper();
		}
	}

	@Test
	void onWorldLoadPersistsEnchantedLegacyMemoryFilter(@TempDir Path dataFolder) throws IOException {
		UUID backpackUuid = new UUID(1, 2);
		CompoundTag legacyContents = legacyInventoryContents(2, legacyInventorySlot(0, legacyEnchantedSword()));
		legacyContents.put("settings", legacy1211MemorySettings());
		write1211Backpack(dataFolder, backpackUuid, legacyContents);
		RegistryAccess.Frozen registries = diskRegistries();

		SavedDataType<BackpackStorage> type = loadAndSaveLegacyStorage(dataFolder, registries);

		try (SavedDataStorage reopened = openDiskStorage(dataFolder, registries)) {
			BackpackStorage current = reopened.get(type);
			assertNotNull(current);
			ContainerContents contents = current.getBackpackContents(backpackUuid).orElseThrow();
			assertEnchantedMemoryFilter(contents);
		}
	}

	private static void assertEnchantedMemoryFilter(ContainerContents contents) {
		MemorySettingsCategoryData memory = assertInstanceOf(MemorySettingsCategoryData.class,
				contents.settings().categories().get(MemorySettingsCategory.NAME));
		assertFalse(memory.ignoreNbt());
		assertTrue(memory.slotFilterItems().isEmpty());
		ItemStackKey filter = memory.slotFilterStacks().get(MEMORY_FILTER_SLOT);
		assertNotNull(filter);
		assertEquals(Items.DIAMOND_SWORD, filter.stack().getItem());
		assertEquals(5, sharpnessLevel(filter.stack()));
		assertTrue(contents.inventory().stacks().get(MEMORY_FILTER_SLOT).isEmpty());
		assertTrue(filter.matches(contents.inventory().stacks().get(0)));
		assertFalse(filter.matches(new ItemStack(Items.DIAMOND_SWORD)));
	}

	@Test
	void updateMigratesLegacySwordInsideVanillaBundle() {
		CompoundTag contents = legacyInventoryContents(1, legacyInventorySlot(0, legacyBundleWithStack(legacyEnchantedSword())));

		ItemStack bundle = migrateLegacyContents(contents).inventory().stacks().get(0);

		assertEquals(Items.BUNDLE, bundle.getItem());
		ItemStack sword = bundle.getOrDefault(DataComponents.BUNDLE_CONTENTS, BundleContents.EMPTY).itemCopyStream().findFirst().orElseThrow();
		assertEquals(Items.DIAMOND_SWORD, sword.getItem());
		assertEquals(5, sharpnessLevel(sword));
		assertEnchantmentsHidden(sword);
	}

	@Test
	void updateMigratesLegacyCraftingUpgradeInsideBundleInShulker() {
		CompoundTag contents = legacyInventoryContents(1, legacyInventorySlot(0, legacyShulkerWithBundledStack(legacyCraftingUpgrade())));

		ItemStack shulker = migrateLegacyContents(contents).inventory().stacks().get(0);

		assertEquals(Items.SHULKER_BOX, shulker.getItem());
		ItemStack bundle = shulker.getOrDefault(DataComponents.CONTAINER, ItemContainerContents.EMPTY).copyOne();
		assertEquals(Items.BUNDLE, bundle.getItem());
		ItemStack crafting = bundle.getOrDefault(DataComponents.BUNDLE_CONTENTS, BundleContents.EMPTY).itemCopyStream().findFirst().orElseThrow();
		assertEquals(ModItems.CRAFTING_UPGRADE.get(), crafting.getItem());
		ItemContainerContents craftingSlots = crafting.get(ModCoreDataComponents.LENIENT_CONTAINER);
		assertEnchantmentsHidden(assertEnchantedSlot(craftingSlots, 4));
	}

	@Test
	void updateMigratesLegacyCraftingUpgradeInsideDecoratedPotData() {
		CompoundTag potData = new CompoundTag();
		potData.putString("id", "minecraft:decorated_pot");
		potData.put("item", legacyCraftingUpgrade());
		CompoundTag components = new CompoundTag();
		components.put("minecraft:block_entity_data", potData);
		CompoundTag pot = new CompoundTag();
		pot.putString("id", "minecraft:decorated_pot");
		pot.putInt("count", 1);
		pot.put("components", components);
		CompoundTag contents = legacyInventoryContents(1, legacyInventorySlot(0, pot));
		CompoundTag data = legacyBackpackData(new UUID(1, 2), contents);

		migrate1211(data);

		CompoundTag updatedPot = contents.getCompoundOrEmpty("inventory").getListOrEmpty("Items").getCompound(0).orElseThrow();
		CompoundTag updatedPotData = updatedPot.getCompoundOrEmpty("components").getCompoundOrEmpty("minecraft:block_entity_data");
		ItemStack crafting = ItemStack.CODEC.parse(registryOps(), updatedPotData.getCompoundOrEmpty("item")).getOrThrow();
		assertEquals(ModItems.CRAFTING_UPGRADE.get(), crafting.getItem());
		assertEnchantmentsHidden(assertEnchantedSlot(crafting.get(ModCoreDataComponents.LENIENT_CONTAINER), 4));
	}

	@Test
	void updateMigratesLegacyUpgradeInventoryAndCraftingSlots() {
		CompoundTag contents = legacyUpgradeContents(3, legacyInventorySlot(1, legacyEnchantedSword()), legacyInventorySlot(2, legacyCraftingUpgrade()));

		List<ItemStack> upgrades = migrateLegacyContents(contents).upgrades().stacks();

		assertTrue(upgrades.get(0).isEmpty());
		assertEquals(5, sharpnessLevel(upgrades.get(1)));
		ItemStack crafting = upgrades.get(2);
		assertEquals(ModItems.CRAFTING_UPGRADE.get(), crafting.getItem());
		assertEnchantmentsHidden(assertEnchantedSlot(crafting.get(ModCoreDataComponents.LENIENT_CONTAINER), 4));
	}

	@Test
	void updateMigratesLegacyStonecutterInput() {
		CompoundTag components = new CompoundTag();
		components.put(SophisticatedCore.MOD_ID + ":input_item", legacyEnchantedSword());
		CompoundTag contents = legacyUpgradeContents(1, legacyInventorySlot(0, upgradeStack("stonecutter_upgrade", components)));

		ItemStack stonecutter = migrateLegacyContents(contents).upgrades().stacks().get(0);

		assertEquals(ModItems.STONECUTTER_UPGRADE.get(), stonecutter.getItem());
		ItemStack sword = stonecutter.get(ModCoreDataComponents.INPUT_ITEM).copy();
		assertEquals(Items.DIAMOND_SWORD, sword.getItem());
		assertEquals(5, sharpnessLevel(sword));
		assertEnchantmentsHidden(sword);
	}

	@Test
	void onWorldLoadSkipsMigrationWithoutDataVersion(@TempDir Path dataFolder) throws IOException {
		assertLoadsWithoutFixer(dataFolder, new CompoundTag());
	}

	@Test
	void onWorldLoadSkipsMigrationForNonIntDataVersions(@TempDir Path temp) {
		CompoundTag wrappedLong = new CompoundTag();
		wrappedLong.putLong("DataVersion", 4_294_971_251L);
		CompoundTag fractional = new CompoundTag();
		fractional.putDouble("DataVersion", 3955.9);

		assertAll(() -> assertLoadsWithoutFixer(Files.createDirectory(temp.resolve("long")), wrappedLong),
				() -> assertLoadsWithoutFixer(Files.createDirectory(temp.resolve("double")), fractional));
	}

	@Test
	void needsMigrationAccepts1211ThroughVersionsBeforeTheTarget() {
		int target = currentDataVersion();

		assertFalse(LegacyBackpackItemMigration.needsMigration(MINECRAFT_1_21_1_DATA_VERSION - 1, target));
		assertTrue(LegacyBackpackItemMigration.needsMigration(MINECRAFT_1_21_1_DATA_VERSION, target));
		assertTrue(LegacyBackpackItemMigration.needsMigration(target - 1, target));
		assertFalse(LegacyBackpackItemMigration.needsMigration(target, target));
		assertFalse(LegacyBackpackItemMigration.needsMigration(target + 1, target));
	}

	private static void assertLoadsWithoutFixer(Path dataFolder, CompoundTag root) throws IOException {
		UUID backpackUuid = new UUID(1, 2);
		root.put("data", legacyBackpackData(backpackUuid, legacyInventoryContents(1, legacyInventorySlot(0, legacyEnchantedSword()))));
		NbtIo.writeCompressed(root, legacyFile(dataFolder));
		RegistryAccess.Frozen registries = diskRegistries();
		ServerLevel level = legacyLevel(dataFolder, registries);

		try (SavedDataStorage diskStorage = spy(openDiskStorage(dataFolder, registries))) {
			BackpackStorage storage = diskStorage.get(loadWorldStorage(level, diskStorage, registries));

			verify(level.getServer(), never()).getFixerUpper();
			assertNotNull(storage);
			assertEquals("Player", storage.getAccessLogs().get(backpackUuid).playerName());
			ItemStack stack = storage.getBackpackContents(backpackUuid).orElseThrow().inventory().stacks().get(0);
			assertEquals(Items.DIAMOND_SWORD, stack.getItem());
			assertEquals(0, sharpnessLevel(stack));
		}
	}

	private static RegistryAccess.Frozen diskRegistries() {
		RegistryAccess.Frozen registries = mock(RegistryAccess.Frozen.class);
		when(registries.createSerializationContext(NbtOps.INSTANCE)).thenReturn(registryOps());
		return registries;
	}

	private static ServerLevel legacyLevel(Path dataFolder, RegistryAccess.Frozen registries) {
		MinecraftServer server = mock(MinecraftServer.class);
		when(server.getFixerUpper()).thenReturn(DataFixers.getDataFixer());
		when(server.getWorldPath(LevelResource.DATA)).thenReturn(dataFolder);
		when(server.registryAccess()).thenReturn(registries);
		ServerLevel level = mock(ServerLevel.class);
		when(level.dimension()).thenReturn(Level.OVERWORLD);
		when(level.getServer()).thenReturn(server);
		return level;
	}

	private static SavedDataStorage openDiskStorage(Path dataFolder, RegistryAccess.Frozen registries) {
		return new SavedDataStorage(null, dataFolder, DataFixers.getDataFixer(), registries);
	}

	private static SavedDataType<BackpackStorage> loadAndSaveLegacyStorage(Path dataFolder, RegistryAccess.Frozen registries) {
		ServerLevel level = legacyLevel(dataFolder, registries);
		try (SavedDataStorage diskStorage = spy(openDiskStorage(dataFolder, registries))) {
			SavedDataType<BackpackStorage> type = loadWorldStorage(level, diskStorage, registries);
			diskStorage.saveAndJoin();
			return type;
		}
	}

	private static SavedDataType<BackpackStorage> loadWorldStorage(ServerLevel level, SavedDataStorage diskStorage, RegistryAccess.Frozen registries) {
		when(level.getDataStorage()).thenReturn(diskStorage);
		try (MockedStatic<RegistryHelper> registryHelper = mockStatic(RegistryHelper.class)) {
			registryHelper.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(registries));
			BackpackStorage.onWorldLoad(new LevelEvent.Load(level));
		}
		ArgumentCaptor<SavedDataType<BackpackStorage>> type = ArgumentCaptor.captor();
		verify(diskStorage, atLeastOnce()).get(type.capture());
		return type.getValue();
	}

	private static void migrate1211(CompoundTag data) {
		new LegacyBackpackItemMigration(DataFixers.getDataFixer(), MINECRAFT_1_21_1_DATA_VERSION, currentDataVersion()).update(data);
	}

	private static int currentDataVersion() {
		return SharedConstants.getCurrentVersion().dataVersion().version();
	}

	private static ContainerContents migrateLegacyContents(CompoundTag contents) {
		UUID backpackUuid = new UUID(1, 2);
		CompoundTag data = legacyBackpackData(backpackUuid, contents);
		migrate1211(data);
		RegistryAccess.Frozen registries = diskRegistries();
		try (MockedStatic<RegistryHelper> registryHelper = mockStatic(RegistryHelper.class)) {
			registryHelper.when(RegistryHelper::getRegistryAccess).thenReturn(Optional.of(registries));
			return BackpackStorage.deserialize(data, registryOps()).orElseThrow().getBackpackContents(backpackUuid).orElseThrow();
		}
	}

	private static ItemStack assertEnchantedSlot(ItemContainerContents container, int slot) {
		assertNotNull(container);
		List<ItemStack> slots = container.allItemsCopyStream().toList();
		assertEquals(slot + 1, slots.size());
		assertTrue(slots.get(0).isEmpty());
		assertEquals(Items.DIAMOND_SWORD, slots.get(slot).getItem());
		assertEquals(5, sharpnessLevel(slots.get(slot)));
		return slots.get(slot);
	}

	private static void assertEnchantmentsHidden(ItemStack stack) {
		TooltipDisplay tooltip = stack.getOrDefault(DataComponents.TOOLTIP_DISPLAY, TooltipDisplay.DEFAULT);
		assertFalse(tooltip.shows(DataComponents.ENCHANTMENTS));
		assertFalse(tooltip.hideTooltip());
	}

	private static int sharpnessLevel(ItemStack stack) {
		Holder<Enchantment> sharpness = ENCHANTMENT_LOOKUP.get(Enchantments.SHARPNESS).orElseThrow();
		return stack.getOrDefault(DataComponents.ENCHANTMENTS, ItemEnchantments.EMPTY).getLevel(sharpness);
	}

	private static CompoundTag enchantedContents() {
		CompoundTag contents = (CompoundTag) ContainerContents.CODEC.encodeStart(registryOps(), new ContainerContents()).getOrThrow();
		ListTag stacks = new ListTag();
		stacks.add(enchantedSword(sharpnessLevels()));
		contents.getCompound("inventory").orElseThrow().put("stacks", stacks);
		return contents;
	}

	private static CompoundTag sharpnessLevels() {
		CompoundTag levels = new CompoundTag();
		levels.putInt("minecraft:sharpness", 5);
		return levels;
	}

	private static CompoundTag legacyEnchantedSword() {
		CompoundTag enchantments = new CompoundTag();
		enchantments.put("levels", sharpnessLevels());
		enchantments.putBoolean("show_in_tooltip", false);
		return enchantedSword(enchantments);
	}

	private static ListTag legacyEnchantedSlots(int slotIndex) {
		CompoundTag slot = new CompoundTag();
		slot.putInt("slot", slotIndex);
		slot.put("item", legacyEnchantedSword());
		return stackList(slot);
	}

	private static CompoundTag legacyBackpackData(UUID backpackUuid, CompoundTag contents) {
		CompoundTag data = new CompoundTag();
		data.put("backpackContents", legacyBackpackContents(backpackUuid, contents));
		data.put("accessLogRecords", legacyAccessLogs(backpackUuid));
		return data;
	}

	private static CompoundTag typedBackpackData(UUID backpackUuid, CompoundTag contents) {
		CompoundTag backpacks = new CompoundTag();
		backpacks.put(backpackUuid.toString(), contents);
		CompoundTag data = new CompoundTag();
		data.put("backpackContents", backpacks);
		data.put("accessLogRecords", new CompoundTag());
		return data;
	}

	private static void write1211Backpack(Path dataFolder, UUID backpackUuid, CompoundTag contents) throws IOException {
		NbtIo.writeCompressed(savedDataRoot(MINECRAFT_1_21_1_DATA_VERSION, legacyBackpackData(backpackUuid, contents)), legacyFile(dataFolder));
	}

	private static CompoundTag savedDataRoot(int dataVersion, CompoundTag data) {
		CompoundTag root = new CompoundTag();
		root.putInt("DataVersion", dataVersion);
		root.put("data", data);
		return root;
	}

	private static void writeCurrentAccessLog(Path dataFolder, UUID backpackUuid) throws IOException {
		AccessLogRecord log = new AccessLogRecord(Identifier.fromNamespaceAndPath(SophisticatedBackpacks.MOD_ID, "backpack"), backpackUuid, "Current player",
				"Backpack", -1, -1, 123L, 9);
		CompoundTag logs = new CompoundTag();
		logs.put(backpackUuid.toString(), AccessLogRecord.CODEC.encodeStart(NbtOps.INSTANCE, log).getOrThrow());
		CompoundTag data = new CompoundTag();
		data.put("accessLogRecords", logs);
		data.put("backpackContents", new CompoundTag());
		Path file = currentFile(dataFolder);
		Files.createDirectories(file.getParent());
		NbtIo.writeCompressed(savedDataRoot(currentDataVersion(), data), file);
	}

	private static Path legacyFile(Path dataFolder) {
		return dataFolder.resolve(SophisticatedBackpacks.MOD_ID + ".dat");
	}

	private static Path currentFile(Path dataFolder) {
		return dataFolder.resolve(SophisticatedBackpacks.MOD_ID).resolve("backpack_storage.dat");
	}

	private static CompoundTag legacy1211MemorySettings() {
		CompoundTag stackFilters = new CompoundTag();
		stackFilters.put(Integer.toString(MEMORY_FILTER_SLOT), legacyEnchantedSword());
		CompoundTag memory = new CompoundTag();
		memory.put("slotFilterItems", new CompoundTag());
		memory.put("slotFilterStacks", stackFilters);
		memory.putBoolean("ignoreNbt", false);
		CompoundTag settings = new CompoundTag();
		settings.put("memory", memory);
		return settings;
	}

	private static CompoundTag legacyInventorySlot(int slot, CompoundTag stack) {
		stack.putInt("Slot", slot);
		return stack;
	}

	private static CompoundTag legacyCraftingUpgrade() {
		CompoundTag components = new CompoundTag();
		components.put(SophisticatedCore.MOD_ID + ":lenient_container", legacyEnchantedSlots(4));
		return upgradeStack("crafting_upgrade", components);
	}

	private static CompoundTag legacyBundleWithStack(CompoundTag bundledStack) {
		CompoundTag bundle = new CompoundTag();
		bundle.putString("id", "minecraft:bundle");
		bundle.putInt("count", 1);
		CompoundTag bundleComponents = new CompoundTag();
		bundleComponents.put("minecraft:bundle_contents", stackList(bundledStack));
		bundle.put("components", bundleComponents);
		return bundle;
	}

	private static CompoundTag legacyShulkerWithBundledStack(CompoundTag bundledStack) {
		CompoundTag slot = new CompoundTag();
		slot.putInt("slot", 0);
		slot.put("item", legacyBundleWithStack(bundledStack));
		CompoundTag shulker = new CompoundTag();
		shulker.putString("id", "minecraft:shulker_box");
		shulker.putInt("count", 1);
		CompoundTag shulkerComponents = new CompoundTag();
		shulkerComponents.put("minecraft:container", stackList(slot));
		shulker.put("components", shulkerComponents);
		return shulker;
	}

	private static CompoundTag legacyEnchantedFilter() {
		CompoundTag filter = new CompoundTag();
		filter.putBoolean("match_components", true);
		filter.put("filter_items", legacyEnchantedSlots(1));
		return filter;
	}

	private static CompoundTag upgradeStack(String path, CompoundTag components) {
		CompoundTag stack = new CompoundTag();
		stack.putString("id", SophisticatedBackpacks.MOD_ID + ":" + path);
		stack.putInt("count", 1);
		stack.put("components", components);
		return stack;
	}

	private static CompoundTag enchantedSword(CompoundTag enchantments) {
		CompoundTag stack = new CompoundTag();
		stack.putString("id", "minecraft:diamond_sword");
		stack.putInt("count", 1);
		CompoundTag components = new CompoundTag();
		components.put("minecraft:enchantments", enchantments);
		stack.put("components", components);
		return stack;
	}

	private static RegistryOps<Tag> registryOps() {
		return RegistryOps.create(NbtOps.INSTANCE, BackpackStorageTest::lookupRegistry);
	}

	@SuppressWarnings("unchecked")
	private static <T> Optional<RegistryOps.RegistryInfo<T>> lookupRegistry(ResourceKey<? extends Registry<? extends T>> registryKey) {
		if (registryKey.equals(Registries.ENCHANTMENT)) {
			return Optional.of((RegistryOps.RegistryInfo<T>) RegistryOps.RegistryInfo.fromRegistryLookup(ENCHANTMENT_LOOKUP));
		}
		return REGISTRY_ACCESS.lookup(registryKey).map(RegistryOps.RegistryInfo::fromRegistryLookup);
	}

	private static ListTag legacyAccessLogs(UUID backpackUuid) {
		ListTag accessLogs = new ListTag();
		CompoundTag accessLog = new CompoundTag();
		accessLog.putString("backpackItemRegistryName", SophisticatedBackpacks.MOD_ID + ":backpack");
		accessLog.put("backpackUuid", UUIDUtil.CODEC.encodeStart(NbtOps.INSTANCE, backpackUuid).getOrThrow());
		accessLog.putString("playerName", "Player");
		accessLog.putString("backpackName", "Backpack");
		accessLog.putInt("clothColor", -1);
		accessLog.putInt("trimColor", -1);
		accessLog.putLong("accessTime", 123L);
		accessLog.putInt("columnsTaken", 9);
		accessLogs.add(accessLog);
		return accessLogs;
	}

	private static ListTag legacyBackpackContents(UUID backpackUuid) {
		return legacyBackpackContents(backpackUuid, legacyInventoryContents(2));
	}

	private static ListTag legacyBackpackContents(UUID backpackUuid, CompoundTag contents) {
		CompoundTag uuidContentsPair = new CompoundTag();
		uuidContentsPair.put("uuid", UUIDUtil.CODEC.encodeStart(NbtOps.INSTANCE, backpackUuid).getOrThrow());
		uuidContentsPair.put("contents", contents);
		return stackList(uuidContentsPair);
	}

	private static CompoundTag legacyInventoryContents(int size, CompoundTag... stacks) {
		return legacyContentsWithSlots("inventory", size, stacks);
	}

	private static CompoundTag legacyUpgradeContents(int size, CompoundTag... stacks) {
		return legacyContentsWithSlots("upgradeInventory", size, stacks);
	}

	private static CompoundTag legacyContentsWithSlots(String key, int size, CompoundTag... stacks) {
		CompoundTag contents = new CompoundTag();
		CompoundTag inventory = new CompoundTag();
		inventory.putInt("Size", size);
		inventory.put("Items", stackList(stacks));
		contents.put(key, inventory);
		return contents;
	}

	private static ListTag stackList(CompoundTag... stacks) {
		ListTag items = new ListTag();
		items.addAll(List.of(stacks));
		return items;
	}
}
