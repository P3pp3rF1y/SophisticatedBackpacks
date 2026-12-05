package net.p3pp3rf1y.sophisticatedbackpacks.backpack;

import net.minecraft.SharedConstants;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.RegistryAccess;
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
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackLinkedStorageHostWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModBlocks;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.util.PlayerInventoryProvider;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageBlockEndpoint;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.ILinkedStorageEndpointAdapter;
import net.p3pp3rf1y.sophisticatedcore.linkedstorage.LinkedStorageHostFactories;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.mockito.InOrder;

import java.util.UUID;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class BackpackBlockEntityTest {
	private static final RegistryAccess REGISTRY_ACCESS = RegistryAccess.fromRegistryOfRegistries(BuiltInRegistries.REGISTRY);

	@BeforeAll
	static void setup() {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
	}

	@Test
	void getLinkedStorageBlockEndpointAdapterAcceptsStorageHostsLikeTheBackpackItemAdapter() {
		BackpackBlockEntity blockEntity = new BackpackBlockEntity(BlockPos.ZERO, ModBlocks.BACKPACK.get().defaultBlockState());
		LinkedStorageHostFactories.registerCompatibility(BackpackLinkedStorageHostWrapper.FACTORY_ID, ResourceLocation.parse("sophisticatedstorage:storage"));

		ILinkedStorageEndpointAdapter<ILinkedStorageBlockEndpoint> adapter = blockEntity.getLinkedStorageBlockEndpointAdapter();

		assertTrue(adapter.acceptsHostFactory(ResourceLocation.parse("sophisticatedstorage:storage")));
		assertTrue(adapter.acceptsHostFactory(ResourceLocation.parse("sophisticatedbackpacks:backpack")));
		assertFalse(adapter.acceptsHostFactory(ResourceLocation.parse("other:host")));
	}

	@Test
	void refreshRenderStateDoesNotRestoreReplacedBackpack() {
		Level level = mock(Level.class);
		when(level.getBlockState(BlockPos.ZERO)).thenReturn(Blocks.AIR.defaultBlockState());
		BackpackBlockEntity blockEntity = new BackpackBlockEntity(BlockPos.ZERO, ModBlocks.BACKPACK.get().defaultBlockState());
		blockEntity.setLevel(level);

		blockEntity.refreshRenderState();

		verify(level, never()).setBlockAndUpdate(eq(BlockPos.ZERO), any());
	}

	@Test
	void refreshRenderStateRequestsClientModelRebuildWhenBlockStateIsUnchanged() {
		BackpackBlockEntity blockEntity = createRenderRefreshBackpack(false);
		blockEntity.getUpdateTag(REGISTRY_ACCESS);
		assertFalse(blockEntity.getUpdateTag(REGISTRY_ACCESS).getBoolean("updateBlockRender"));

		blockEntity.refreshRenderState();
		boolean rebuildRequested = blockEntity.getUpdateTag(REGISTRY_ACCESS).getBoolean("updateBlockRender");
		boolean rebuildRequestedAgain = blockEntity.getUpdateTag(REGISTRY_ACCESS).getBoolean("updateBlockRender");

		assertTrue(rebuildRequested);
		assertFalse(rebuildRequestedAgain);
		verify(blockEntity.getLevel()).setBlockAndUpdate(BlockPos.ZERO, blockEntity.getBlockState());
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
		backpack.setBackpack(new ItemStack(ModItems.BACKPACK.get()));
		Level level = mock(Level.class);
		when(level.getBlockState(BlockPos.ZERO)).thenReturn(state);
		backpack.setLevel(level);
		return backpack;
	}

	@Test
	void loadAdditionalPreservesPendingBackpackAndTints() {
		ItemStack backpack = new ItemStack(ModItems.NETHERITE_BACKPACK.get());
		backpack.set(ModCoreDataComponents.MAIN_COLOR, 0xFF112233);
		backpack.set(ModCoreDataComponents.ACCENT_COLOR, 0xFF445566);
		backpack.set(ModCoreDataComponents.STORAGE_UUID, UUID.randomUUID());
		CompoundTag loadedTag = new CompoundTag();
		loadedTag.put(BackpackBlockEntity.BACKPACK_DATA_TAG, backpack.save(REGISTRY_ACCESS));
		BackpackBlockEntity blockEntity = new BackpackBlockEntity(BlockPos.ZERO, ModBlocks.BACKPACK.get().defaultBlockState());

		blockEntity.loadAdditional(loadedTag, REGISTRY_ACCESS);
		assertEquals(0xFF112233, blockEntity.getMainColor());
		assertEquals(0xFF445566, blockEntity.getAccentColor());
		CompoundTag savedTag = blockEntity.saveCustomOnly(REGISTRY_ACCESS);
		ItemStack savedBackpack = ItemStack.parseOptional(REGISTRY_ACCESS, savedTag.getCompound(BackpackBlockEntity.BACKPACK_DATA_TAG));

		assertTrue(ItemStack.isSameItemSameComponents(backpack, savedBackpack));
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
		assertTrue(fixture.inventory().getSelected().isEmpty());
	}

	@Test
	void useWithoutItemFallsBackToHandIfChestSlotIsOccupied() {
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
	void useWithoutItemFallsBackToHandForAnotherPlayer() {
		PickupFixture fixture = createPickupFixture(UUID.randomUUID(), UUID.randomUUID(), true);

		InteractionResult result = fixture.pickUp();

		assertEquals(InteractionResult.SUCCESS, result);
		assertTrue(fixture.chestStack().isEmpty());
		assertPickedUpBackpack(fixture.inventory().getSelected());
	}

	@Test
	void useWithoutItemDoesNotReturnBackpackIfBlockRemovalFails() {
		UUID playerId = UUID.randomUUID();
		PickupFixture fixture = createPickupFixture(playerId, playerId, false);

		InteractionResult result = fixture.pickUp();

		assertEquals(InteractionResult.FAIL, result);
		assertTrue(fixture.chestStack().isEmpty());
		assertTrue(fixture.inventory().getSelected().isEmpty());
	}

	private static void assertPickedUpBackpack(ItemStack stack) {
		assertTrue(stack.is(ModItems.BACKPACK.get()));
		assertEquals(1, stack.getCount());
		assertEquals(0xFF112233, stack.get(ModCoreDataComponents.MAIN_COLOR));
	}

	private static PickupFixture createPickupFixture(UUID depositor, UUID picker, boolean removalSucceeds) {
		BackpackBlock block = ModBlocks.BACKPACK.get();
		BlockState state = block.defaultBlockState();
		ItemStack backpack = new ItemStack(ModItems.BACKPACK.get());
		backpack.set(ModCoreDataComponents.MAIN_COLOR, 0xFF112233);
		BackpackBlockEntity placed = new BackpackBlockEntity(BlockPos.ZERO, state);
		placed.setBackpack(backpack);
		placed.setPickupReturnSlot(new BackpackPickupSlot(depositor, PlayerInventoryProvider.ARMOR_INVENTORY, "", 0));
		BackpackBlockEntity restored = new BackpackBlockEntity(BlockPos.ZERO, state);
		CompoundTag saved = placed.saveCustomOnly(REGISTRY_ACCESS);
		restored.loadAdditional(saved, REGISTRY_ACCESS);
		restored.setBackpack(ItemStack.parseOptional(REGISTRY_ACCESS, saved.getCompound(BackpackBlockEntity.BACKPACK_DATA_TAG)));

		Level level = mock(Level.class);
		when(level.getBlockEntity(BlockPos.ZERO)).thenReturn(restored);
		when(level.getBlockState(BlockPos.ZERO)).thenReturn(state);
		when(level.removeBlock(BlockPos.ZERO, false)).thenReturn(removalSucceeds);
		Player player = mock(Player.class);
		var inventory = new Inventory(player);
		when(player.level()).thenReturn(level);
		when(player.getUUID()).thenReturn(picker);
		when(player.isShiftKeyDown()).thenReturn(true);
		when(player.getInventory()).thenReturn(inventory);
		when(player.getEquipmentSlotForItem(any(ItemStack.class))).thenCallRealMethod();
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
			return block.useWithoutItem(state, level, BlockPos.ZERO, player,
					new BlockHitResult(Vec3.atCenterOf(BlockPos.ZERO), Direction.UP, BlockPos.ZERO, false));
		}

		private ItemStack chestStack() {
			return inventory.armor.get(EquipmentSlot.CHEST.getIndex());
		}
	}
}
