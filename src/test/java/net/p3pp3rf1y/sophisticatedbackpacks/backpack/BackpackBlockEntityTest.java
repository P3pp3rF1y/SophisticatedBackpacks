package net.p3pp3rf1y.sophisticatedbackpacks.backpack;

import net.minecraft.SharedConstants;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.RegistryAccess;
import net.minecraft.core.component.DataComponentMap;
import net.minecraft.core.component.DataComponents;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.resources.Identifier;
import net.minecraft.server.Bootstrap;
import net.minecraft.world.InteractionHand;
import net.minecraft.world.InteractionResult;
import net.minecraft.world.entity.EntityEquipment;
import net.minecraft.world.entity.EquipmentSlot;
import net.minecraft.world.entity.player.Inventory;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.item.ItemCooldowns;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.item.equipment.Equippable;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.block.Blocks;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.phys.BlockHitResult;
import net.minecraft.world.phys.Vec3;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackLinkedStorageHostWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.compat.CompatModIds;
import net.p3pp3rf1y.sophisticatedbackpacks.compat.curios.CuriosCompat;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;
import net.p3pp3rf1y.sophisticatedbackpacks.util.PlayerInventoryProvider;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageBlockEndpoint;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageEndpointAdapter;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageHostFactories;
import net.p3pp3rf1y.sophisticatedcore.util.ValueIOHelper;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.mockito.InOrder;
import org.mockito.MockedStatic;
import top.theillusivec4.curios.api.CuriosApi;
import top.theillusivec4.curios.api.CuriosSlotTypes;
import top.theillusivec4.curios.api.type.ISlotType;
import top.theillusivec4.curios.api.type.capability.ICuriosItemHandler;
import top.theillusivec4.curios.api.type.inventory.ICurioStacksHandler;
import top.theillusivec4.curios.api.type.inventory.IDynamicStackHandler;

import java.lang.reflect.Constructor;
import java.util.Map;
import java.util.Optional;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class BackpackBlockEntityTest {
	private static final RegistryAccess REGISTRY_ACCESS = RegistryAccess.fromRegistryOfRegistries(BuiltInRegistries.REGISTRY);
	private static BackpackItem testBackpack;

	@BeforeAll
	static void setup() {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
		Bootstrap.validate();
		testBackpack = (BackpackItem) BuiltInRegistries.ITEM.getValue(Identifier.fromNamespaceAndPath("sophisticatedbackpacks", "backpack"));
		testBackpack.builtInRegistryHolder().bindComponents(DataComponentMap.builder().set(DataComponents.MAX_STACK_SIZE, 1)
				.set(DataComponents.EQUIPPABLE, Equippable.builder(EquipmentSlot.CHEST).build()).build());
		Items.AIR.builtInRegistryHolder().bindComponents(DataComponentMap.EMPTY);
		Items.IRON_CHESTPLATE.builtInRegistryHolder().bindComponents(DataComponentMap.builder().set(DataComponents.MAX_STACK_SIZE, 1).build());
	}

	@Test
	void getLinkedStorageBlockEndpointAdapterAcceptsStorageHostsLikeTheBackpackItemAdapter() {
		BackpackBlockEntity blockEntity = new BackpackBlockEntity(BlockPos.ZERO, ModBlocks.BACKPACK.get().defaultBlockState());
		LinkedStorageHostFactories.registerCompatibility(BackpackLinkedStorageHostWrapper.FACTORY_ID, Identifier.parse("sophisticatedstorage:storage"));

		ILinkedStorageEndpointAdapter<ILinkedStorageBlockEndpoint> adapter = blockEntity.getLinkedStorageBlockEndpointAdapter();

		assertTrue(adapter.acceptsHostFactory(Identifier.parse("sophisticatedstorage:storage")));
		assertTrue(adapter.acceptsHostFactory(Identifier.parse("sophisticatedbackpacks:backpack")));
		assertFalse(adapter.acceptsHostFactory(Identifier.parse("other:host")));
	}

	@Test
	void loadAdditionalPreservesPendingBackpackAndTints() {
		ItemStack backpack = new ItemStack(testBackpack);
		backpack.set(ModCoreDataComponents.MAIN_COLOR, 0xFF112233);
		backpack.set(ModCoreDataComponents.ACCENT_COLOR, 0xFF445566);
		backpack.set(ModCoreDataComponents.STORAGE_UUID, UUID.randomUUID());
		CompoundTag loadedTag = ValueIOHelper.collectOutputToTag(REGISTRY_ACCESS,
				out -> out.store(BackpackBlockEntity.BACKPACK_DATA, ItemStack.CODEC, backpack));
		BackpackBlockEntity blockEntity = new BackpackBlockEntity(BlockPos.ZERO, ModBlocks.BACKPACK.get().defaultBlockState());

		blockEntity.loadAdditional(ValueIOHelper.inputFromCompoundTag(REGISTRY_ACCESS, loadedTag));
		assertEquals(0xFF112233, blockEntity.getMainColor());
		assertEquals(0xFF445566, blockEntity.getAccentColor());
		CompoundTag savedTag = blockEntity.saveCustomOnly(REGISTRY_ACCESS);
		ItemStack savedBackpack = ValueIOHelper.inputFromCompoundTag(REGISTRY_ACCESS, savedTag).read(BackpackBlockEntity.BACKPACK_DATA, ItemStack.CODEC)
				.orElse(ItemStack.EMPTY);

		assertTrue(ItemStack.isSameItemSameComponents(backpack, savedBackpack));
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
		backpack.getUpdateTag(REGISTRY_ACCESS);
		assertFalse(rebuildRequested(backpack));

		backpack.refreshRenderState();
		boolean requested = rebuildRequested(backpack);
		boolean requestedAgain = rebuildRequested(backpack);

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

	private static boolean rebuildRequested(BackpackBlockEntity backpack) {
		return backpack.getUpdateTag(REGISTRY_ACCESS).getBooleanOr("updateBlockRender", false);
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
	void useWithoutItemRestoresSavedChestSlotAfterRemovingBackpack() {
		UUID playerId = UUID.randomUUID();
		PickupFixture fixture = createPickupFixture(playerId, playerId, true);

		InteractionResult result = fixture.pickUp();

		assertEquals(InteractionResult.SUCCESS, result);
		InOrder order = inOrder(fixture.level(), fixture.player());
		order.verify(fixture.level()).removeBlock(BlockPos.ZERO, false);
		order.verify(fixture.player()).setItemSlot(eq(EquipmentSlot.CHEST), any(ItemStack.class));
		assertPickedUpBackpack(fixture.chestStack());
		assertTrue(fixture.inventory().getSelectedItem().isEmpty());
	}

	@Test
	void useWithoutItemFallsBackToHandIfChestSlotIsOccupied() {
		UUID playerId = UUID.randomUUID();
		PickupFixture fixture = createPickupFixture(playerId, playerId, true);
		ItemStack chestplate = new ItemStack(Items.IRON_CHESTPLATE);
		fixture.equipment().set(EquipmentSlot.CHEST, chestplate);

		InteractionResult result = fixture.pickUp();

		assertEquals(InteractionResult.SUCCESS, result);
		assertEquals(chestplate, fixture.chestStack());
		assertPickedUpBackpack(fixture.inventory().getSelectedItem());
	}

	@Test
	void useWithoutItemFallsBackToHandForAnotherPlayer() {
		PickupFixture fixture = createPickupFixture(UUID.randomUUID(), UUID.randomUUID(), true);

		InteractionResult result = fixture.pickUp();

		assertEquals(InteractionResult.SUCCESS, result);
		assertTrue(fixture.chestStack().isEmpty());
		assertPickedUpBackpack(fixture.inventory().getSelectedItem());
	}

	@Test
	void useWithoutItemDoesNotReturnBackpackIfBlockRemovalFails() {
		UUID playerId = UUID.randomUUID();
		PickupFixture fixture = createPickupFixture(playerId, playerId, false);

		InteractionResult result = fixture.pickUp();

		assertEquals(InteractionResult.FAIL, result);
		assertTrue(fixture.chestStack().isEmpty());
		assertTrue(fixture.inventory().getSelectedItem().isEmpty());
	}

	@Test
	void useWithoutItemRestoresSavedCuriosIdentifierAndIndexAfterRemovingBackpack() throws ReflectiveOperationException {
		UUID playerId = UUID.randomUUID();
		BackpackPickupSlot origin = new BackpackPickupSlot(playerId, CompatModIds.CURIOS, "back", 1);
		PickupFixture fixture = createPickupFixture(origin, playerId, true);
		ItemStack worn = new ItemStack(testBackpack);
		try (CuriosFixture curios = new CuriosFixture(fixture)) {
			curios.slots[1] = worn;
			AtomicReference<BackpackPickupSlot> discovered = new AtomicReference<>();
			ItemStack found = PlayerInventoryProvider.get().findBackpack(fixture.player(), (stack, inventory, identifier, slot) -> {
				discovered.set(new BackpackPickupSlot(playerId, inventory, identifier, slot));
				return true;
			}).orElseThrow();
			assertEquals(origin, discovered.get());
			assertSame(worn, found);
			assertSame(worn, origin.getStack(fixture.player()));
			curios.slots[1] = ItemStack.EMPTY;

			InteractionResult result = fixture.pickUp();

			assertEquals(InteractionResult.SUCCESS, result);
			InOrder order = inOrder(fixture.level(), curios.handler);
			order.verify(fixture.level()).removeBlock(BlockPos.ZERO, false);
			order.verify(curios.handler).insertItem(eq(1), any(ItemStack.class), eq(false));
			assertPickedUpBackpack(curios.slots[1]);
			assertTrue(curios.slots[0].isEmpty());
			assertTrue(fixture.inventory().getSelectedItem().isEmpty());
		}
	}

	@Test
	void useWithoutItemFallsBackToHandIfSavedCuriosSlotIsOccupied() throws ReflectiveOperationException {
		UUID playerId = UUID.randomUUID();
		BackpackPickupSlot origin = new BackpackPickupSlot(playerId, CompatModIds.CURIOS, "back", 1);
		PickupFixture fixture = createPickupFixture(origin, playerId, true);
		ItemStack replacement = new ItemStack(Items.IRON_CHESTPLATE);
		try (CuriosFixture curios = new CuriosFixture(fixture)) {
			curios.slots[1] = replacement;

			InteractionResult result = fixture.pickUp();

			assertEquals(InteractionResult.SUCCESS, result);
			verify(curios.handler, never()).insertItem(anyInt(), any(ItemStack.class), anyBoolean());
			assertSame(replacement, curios.slots[1]);
			assertTrue(curios.slots[0].isEmpty());
			assertPickedUpBackpack(fixture.inventory().getSelectedItem());
		}
	}

	private static void assertPickedUpBackpack(ItemStack stack) {
		assertTrue(stack.is(testBackpack));
		assertEquals(1, stack.getCount());
		assertEquals(0xFF112233, stack.get(ModCoreDataComponents.MAIN_COLOR));
	}

	private static PickupFixture createPickupFixture(UUID depositor, UUID picker, boolean removalSucceeds) {
		return createPickupFixture(new BackpackPickupSlot(depositor, PlayerInventoryProvider.ARMOR_INVENTORY, "", 0), picker, removalSucceeds);
	}

	private static PickupFixture createPickupFixture(BackpackPickupSlot pickupSlot, UUID picker, boolean removalSucceeds) {
		BackpackBlock block = ModBlocks.BACKPACK.get();
		BlockState state = block.defaultBlockState();
		ItemStack backpack = new ItemStack(testBackpack);
		backpack.set(ModCoreDataComponents.MAIN_COLOR, 0xFF112233);
		BackpackBlockEntity placed = new BackpackBlockEntity(BlockPos.ZERO, state);
		placed.setBackpack(backpack);
		placed.setPickupReturnSlot(pickupSlot);
		BackpackBlockEntity restored = new BackpackBlockEntity(BlockPos.ZERO, state);
		CompoundTag saved = placed.saveCustomOnly(REGISTRY_ACCESS);
		restored.loadAdditional(ValueIOHelper.inputFromCompoundTag(REGISTRY_ACCESS, saved));
		restored.setBackpack(ValueIOHelper.inputFromCompoundTag(REGISTRY_ACCESS, saved).read(BackpackBlockEntity.BACKPACK_DATA, ItemStack.CODEC).orElseThrow());

		Level level = mock(Level.class);
		when(level.getBlockEntity(BlockPos.ZERO)).thenReturn(restored);
		when(level.getBlockState(BlockPos.ZERO)).thenReturn(state);
		when(level.removeBlock(BlockPos.ZERO, false)).thenReturn(removalSucceeds);
		Player player = mock(Player.class);
		EntityEquipment equipment = new EntityEquipment();
		Inventory inventory = new Inventory(player, equipment);
		when(player.level()).thenReturn(level);
		when(player.getUUID()).thenReturn(picker);
		when(player.isShiftKeyDown()).thenReturn(true);
		when(player.getInventory()).thenReturn(inventory);
		when(player.isEquippableInSlot(any(ItemStack.class), eq(EquipmentSlot.CHEST))).thenCallRealMethod();
		when(player.canUseSlot(EquipmentSlot.CHEST)).thenReturn(true);
		when(player.getItemBySlot(EquipmentSlot.CHEST)).thenAnswer(invocation -> equipment.get(EquipmentSlot.CHEST));
		when(player.getMainHandItem()).thenAnswer(invocation -> inventory.getSelectedItem());
		when(player.getItemInHand(InteractionHand.MAIN_HAND)).thenAnswer(invocation -> inventory.getSelectedItem());
		when(player.getCooldowns()).thenReturn(new ItemCooldowns());
		doAnswer(invocation -> {
			equipment.set(EquipmentSlot.CHEST, invocation.getArgument(1));
			return null;
		}).when(player).setItemSlot(eq(EquipmentSlot.CHEST), any(ItemStack.class));
		doAnswer(invocation -> {
			inventory.setItem(inventory.getSelectedSlot(), invocation.getArgument(1));
			return null;
		}).when(player).setItemInHand(eq(InteractionHand.MAIN_HAND), any(ItemStack.class));
		return new PickupFixture(block, state, level, player, inventory, equipment);
	}

	private static final class CuriosFixture implements AutoCloseable {
		private final ItemStack[] slots = {ItemStack.EMPTY, ItemStack.EMPTY};
		private final IDynamicStackHandler handler = mock(IDynamicStackHandler.class);
		private final MockedStatic<PlayerInventoryProvider> providers;
		private final MockedStatic<CuriosApi> curiosApi;
		private final MockedStatic<CuriosSlotTypes> slotTypes;

		private CuriosFixture(PickupFixture fixture) throws ReflectiveOperationException {
			Constructor<PlayerInventoryProvider> constructor = PlayerInventoryProvider.class.getDeclaredConstructor();
			constructor.setAccessible(true);
			PlayerInventoryProvider provider = constructor.newInstance();
			when(fixture.level().getGameTime()).thenReturn(200L);
			when(handler.getStackInSlot(anyInt())).thenAnswer(call -> slots[call.getArgument(0, Integer.class)]);
			when(handler.insertItem(anyInt(), any(ItemStack.class), eq(false))).thenAnswer(call -> {
				slots[call.getArgument(0, Integer.class)] = call.getArgument(1);
				return ItemStack.EMPTY;
			});
			ICurioStacksHandler back = mock(ICurioStacksHandler.class);
			when(back.getSlots()).thenReturn(slots.length);
			when(back.getStacks()).thenReturn(handler);
			ICuriosItemHandler inventory = mock(ICuriosItemHandler.class);
			when(inventory.getStacksHandler("back")).thenReturn(Optional.of(back));
			ISlotType backSlotType = mock(ISlotType.class);
			providers = mockStatic(PlayerInventoryProvider.class);
			curiosApi = mockStatic(CuriosApi.class);
			slotTypes = mockStatic(CuriosSlotTypes.class);
			providers.when(PlayerInventoryProvider::get).thenReturn(provider);
			curiosApi.when(() -> CuriosApi.getCuriosInventory(fixture.player())).thenReturn(Optional.of(inventory));
			slotTypes.when(() -> CuriosSlotTypes.getItemSlotTypes(any(ItemStack.class), anyBoolean())).thenReturn(Map.of("back", backSlotType));
			new CuriosCompat().setup();
		}

		@Override
		public void close() {
			slotTypes.close();
			curiosApi.close();
			providers.close();
		}
	}

	private record PickupFixture(BackpackBlock block, BlockState state, Level level, Player player, Inventory inventory, EntityEquipment equipment) {
		private InteractionResult pickUp() {
			return block.useWithoutItem(state, level, BlockPos.ZERO, player,
					new BlockHitResult(Vec3.atCenterOf(BlockPos.ZERO), Direction.NORTH, BlockPos.ZERO, false));
		}

		private ItemStack chestStack() {
			return equipment.get(EquipmentSlot.CHEST);
		}
	}
}
