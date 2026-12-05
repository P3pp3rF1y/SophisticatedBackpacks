package net.p3pp3rf1y.sophisticatedbackpacks.backpack;

import net.minecraft.SharedConstants;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.Registry;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.server.Bootstrap;
import net.minecraft.world.InteractionHand;
import net.minecraft.world.InteractionResult;
import net.minecraft.world.entity.EquipmentSlot;
import net.minecraft.world.entity.player.Inventory;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.ItemCooldowns;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.block.Blocks;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.phys.BlockHitResult;
import net.minecraft.world.phys.Vec3;
import net.minecraftforge.event.entity.player.PlayerEvent;
import net.minecraftforge.eventbus.ListenerList;
import net.minecraftforge.eventbus.api.EventListenerHelper;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackLinkedStorageHostWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;
import net.p3pp3rf1y.sophisticatedbackpacks.settings.BackpackMainSettingsCategory;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeTestBootstrap;
import net.p3pp3rf1y.sophisticatedbackpacks.util.PlayerInventoryProvider;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageBlockEndpoint;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageEndpointAdapter;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageHostFactories;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.mockito.InOrder;
import org.mockito.MockedStatic;
import sun.misc.Unsafe;

import java.lang.reflect.Field;
import java.util.List;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class BackpackBlockEntityTest {
	private static BackpackItem testBackpack;

	@BeforeAll
	static void setup() throws ReflectiveOperationException {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
		testBackpack = registerBackpack("backpack_block_entity_persistence_test", 36, 4);
		SleepingUpgradeTestBootstrap.bootstrap();
		// Plain Forge JVM tests do not transform the Clone event constructor.
		try (MockedStatic<EventListenerHelper> listeners = mockStatic(EventListenerHelper.class, CALLS_REAL_METHODS)) {
			listeners.when(() -> EventListenerHelper.getListenerList(PlayerEvent.Clone.class)).thenReturn(new ListenerList());
			Class.forName(BackpackMainSettingsCategory.class.getName(), true, BackpackMainSettingsCategory.class.getClassLoader());
		}
	}

	@Test
	void getLinkedStorageBlockEndpointAdapterAcceptsStorageHostsLikeTheBackpackItemAdapter() throws ReflectiveOperationException {
		LinkedStorageHostFactories.registerCompatibility(BackpackLinkedStorageHostWrapper.FACTORY_ID, new ResourceLocation("sophisticatedstorage", "storage"));
		ILinkedStorageEndpointAdapter<ILinkedStorageBlockEndpoint> adapter = uninitializedBackpackBlockEntity().getLinkedStorageBlockEndpointAdapter();
		assertTrue(adapter.acceptsHostFactory(new ResourceLocation("sophisticatedstorage", "storage")));
		assertTrue(adapter.acceptsHostFactory(BackpackLinkedStorageHostWrapper.FACTORY_ID));
		assertFalse(adapter.acceptsHostFactory(new ResourceLocation("other", "host")));
	}

	@Test
	void loadPreservesPendingBackpackAndTints() throws ReflectiveOperationException {
		ItemStack backpack = new ItemStack(testBackpack);
		BackpackItem.setColors(backpack, 0xFF112233, 0xFF445566);
		backpack.getOrCreateTag().putUUID(BackpackWrapper.CONTENTS_UUID_TAG, UUID.randomUUID());
		CompoundTag loadedTag = new CompoundTag();
		loadedTag.put(BackpackBlockEntity.BACKPACK_DATA_TAG, backpack.save(new CompoundTag()));
		BackpackBlockEntity blockEntity = uninitializedBackpackBlockEntity();

		blockEntity.load(loadedTag);
		assertEquals(0xFF112233, blockEntity.getMainColor());
		assertEquals(0xFF445566, blockEntity.getAccentColor());
		CompoundTag savedTag = blockEntity.saveWithoutMetadata();
		ItemStack savedBackpack = ItemStack.of(savedTag.getCompound(BackpackBlockEntity.BACKPACK_DATA_TAG));

		assertTrue(ItemStack.matches(backpack, savedBackpack));
	}

	@Test
	void refreshRenderStateDoesNotRestoreReplacedBackpack() {
		Level level = mock(Level.class);
		when(level.getBlockState(BlockPos.ZERO)).thenReturn(Blocks.AIR.defaultBlockState());
		BackpackBlockEntity backpack = new BackpackBlockEntity(BlockPos.ZERO, ModBlocks.BACKPACK.get().defaultBlockState());
		backpack.setLevel(level);

		backpack.refreshRenderState();

		verify(level, never()).setBlockAndUpdate(eq(BlockPos.ZERO), any());
	}

	@Test
	void refreshRenderStateRequestsClientModelRebuildWhenBlockStateIsUnchanged() {
		BackpackBlockEntity backpack = createRenderRefreshBackpack(false);
		backpack.getUpdateTag();
		assertFalse(backpack.getUpdateTag().getBoolean("updateBlockRender"));

		backpack.refreshRenderState();
		boolean requested = backpack.getUpdateTag().getBoolean("updateBlockRender");
		boolean requestedAgain = backpack.getUpdateTag().getBoolean("updateBlockRender");

		assertTrue(requested);
		assertFalse(requestedAgain);
		verify(backpack.getLevel()).setBlockAndUpdate(BlockPos.ZERO, backpack.getBlockState());
	}

	@Test
	void refreshRenderStateClearsRollAfterUpgradeRemoval() {
		BackpackBlockEntity backpack = createRenderRefreshBackpack(true);

		backpack.refreshRenderState();

		verify(backpack.getLevel()).setBlockAndUpdate(BlockPos.ZERO, backpack.getBlockState().setValue(BackpackBlock.SLEEPING_BAG, false));
	}

	private static BackpackBlockEntity createRenderRefreshBackpack(boolean rollAttached) {
		BlockState state = ModBlocks.BACKPACK.get().defaultBlockState().setValue(BackpackBlock.SLEEPING_BAG, rollAttached);
		BackpackBlockEntity backpack = new BackpackBlockEntity(BlockPos.ZERO, state);
		backpack.setBackpack(new ItemStack(testBackpack));
		Level level = mock(Level.class);
		when(level.getBlockState(BlockPos.ZERO)).thenReturn(state);
		backpack.setLevel(level);
		return backpack;
	}

	@Test
	void useRestoresSavedChestSlotAfterRemovingBackpack() {
		UUID playerId = UUID.randomUUID();
		PickupFixture fixture = createPickupFixture(playerId, playerId, true);

		InteractionResult result = fixture.pickUp();

		assertEquals(InteractionResult.SUCCESS, result);
		InOrder order = inOrder(fixture.level(), fixture.player());
		order.verify(fixture.level()).removeBlock(BlockPos.ZERO, false);
		order.verify(fixture.player()).setItemSlot(eq(EquipmentSlot.CHEST), any(ItemStack.class));
		assertPickedUpBackpack(fixture.chestStack());
		assertTrue(fixture.inventory().getSelected().isEmpty());
	}

	@Test
	void useFallsBackToHandIfChestSlotIsOccupied() {
		UUID playerId = UUID.randomUUID();
		PickupFixture fixture = createPickupFixture(playerId, playerId, true);
		ItemStack chestplate = new ItemStack(Items.IRON_CHESTPLATE);
		fixture.inventory().armor.set(EquipmentSlot.CHEST.getIndex(), chestplate);

		InteractionResult result = fixture.pickUp();

		assertEquals(InteractionResult.SUCCESS, result);
		assertEquals(chestplate, fixture.chestStack());
		assertPickedUpBackpack(fixture.inventory().getSelected());
	}

	@Test
	void useFallsBackToHandForAnotherPlayer() {
		PickupFixture fixture = createPickupFixture(UUID.randomUUID(), UUID.randomUUID(), true);

		InteractionResult result = fixture.pickUp();

		assertEquals(InteractionResult.SUCCESS, result);
		assertTrue(fixture.chestStack().isEmpty());
		assertPickedUpBackpack(fixture.inventory().getSelected());
	}

	@Test
	void useDoesNotReturnBackpackIfBlockRemovalFails() {
		UUID playerId = UUID.randomUUID();
		PickupFixture fixture = createPickupFixture(playerId, playerId, false);

		InteractionResult result = fixture.pickUp();

		assertEquals(InteractionResult.FAIL, result);
		assertTrue(fixture.chestStack().isEmpty());
		assertTrue(fixture.inventory().getSelected().isEmpty());
	}

	private static void assertPickedUpBackpack(ItemStack stack) {
		assertTrue(stack.is(testBackpack));
		assertEquals(1, stack.getCount());
		assertEquals(0xFF112233, BackpackItem.getMainColor(stack));
	}

	private static PickupFixture createPickupFixture(UUID depositor, UUID picker, boolean removalSucceeds) {
		BackpackBlock block = ModBlocks.BACKPACK.get();
		BlockState state = block.defaultBlockState();
		ItemStack backpack = new ItemStack(testBackpack);
		BackpackItem.setColors(backpack, 0xFF112233, BackpackItem.DEFAULT_ACCENT_COLOR);
		BackpackBlockEntity placed = new BackpackBlockEntity(BlockPos.ZERO, state);
		placed.setBackpack(backpack);
		placed.setPickupReturnSlot(new BackpackPickupSlot(depositor, PlayerInventoryProvider.ARMOR_INVENTORY, "", 0));
		BackpackBlockEntity restored = new BackpackBlockEntity(BlockPos.ZERO, state);
		CompoundTag saved = placed.saveWithoutMetadata();
		restored.load(saved);
		restored.setBackpack(ItemStack.of(saved.getCompound(BackpackBlockEntity.BACKPACK_DATA_TAG)));

		Level level = mock(Level.class);
		when(level.getBlockEntity(BlockPos.ZERO)).thenReturn(restored);
		when(level.getBlockState(BlockPos.ZERO)).thenReturn(state);
		when(level.removeBlock(BlockPos.ZERO, false)).thenReturn(removalSucceeds);
		Player player = mock(Player.class);
		Inventory inventory = new Inventory(player);
		when(player.level()).thenReturn(level);
		when(player.getUUID()).thenReturn(picker);
		when(player.isShiftKeyDown()).thenReturn(true);
		when(player.getInventory()).thenReturn(inventory);
		when(player.getMainHandItem()).thenAnswer(invocation -> inventory.getSelected());
		when(player.getItemInHand(InteractionHand.MAIN_HAND)).thenAnswer(invocation -> inventory.getSelected());
		when(player.getCooldowns()).thenReturn(new ItemCooldowns());
		doAnswer(invocation -> {
			inventory.armor.set(EquipmentSlot.CHEST.getIndex(), invocation.getArgument(1));
			return null;
		}).when(player).setItemSlot(eq(EquipmentSlot.CHEST), any(ItemStack.class));
		doAnswer(invocation -> {
			inventory.setItem(inventory.selected, invocation.getArgument(1));
			return null;
		}).when(player).setItemInHand(eq(InteractionHand.MAIN_HAND), any(ItemStack.class));
		return new PickupFixture(block, state, level, player, inventory);
	}

	private record PickupFixture(BackpackBlock block, BlockState state, Level level, Player player, Inventory inventory) {
		private InteractionResult pickUp() {
			return block.use(state, level, BlockPos.ZERO, player, InteractionHand.MAIN_HAND,
					new BlockHitResult(Vec3.atCenterOf(BlockPos.ZERO), Direction.NORTH, BlockPos.ZERO, false));
		}

		private ItemStack chestStack() {
			return inventory.armor.get(EquipmentSlot.CHEST.getIndex());
		}
	}

	private static BackpackBlockEntity uninitializedBackpackBlockEntity() throws ReflectiveOperationException {
		Field unsafeField = Unsafe.class.getDeclaredField("theUnsafe");
		unsafeField.setAccessible(true);
		return (BackpackBlockEntity) ((Unsafe) unsafeField.get(null)).allocateInstance(BackpackBlockEntity.class);
	}

	private static BackpackItem registerBackpack(String name, int inventorySlots, int upgradeSlots) {
		setItemRegistryFrozen(false);
		BackpackItem backpack = new BackpackItem(() -> inventorySlots, () -> upgradeSlots, () -> null);
		Registry.register(BuiltInRegistries.ITEM, "sophisticatedbackpacks:" + name, backpack);
		setItemRegistryFrozen(true);
		return backpack;
	}

	private static void setItemRegistryFrozen(boolean frozen) {
		boolean foundFrozen = false;
		boolean foundLocked = false;
		for (Class<?> type = BuiltInRegistries.ITEM.getClass(); type != null; type = type.getSuperclass()) {
			for (String name : List.of("frozen", "locked")) {
				try {
					Field field = type.getDeclaredField(name);
					field.setAccessible(true);
					field.setBoolean(BuiltInRegistries.ITEM, frozen);
					foundFrozen |= name.equals("frozen");
					foundLocked |= name.equals("locked");
				} catch (NoSuchFieldException ignored) {
					// The Forge registry wrapper owns these guards on 1.20.1.
				} catch (IllegalAccessException e) {
					throw new IllegalStateException("Unable to register serialized backpack test fixture", e);
				}
			}
		}
		if (!foundFrozen || !foundLocked) {
			throw new IllegalStateException("Unable to locate the item registry write guards");
		}
	}
}
