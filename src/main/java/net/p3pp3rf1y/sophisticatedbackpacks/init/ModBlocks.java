package net.p3pp3rf1y.sophisticatedbackpacks.init;

import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.world.level.block.entity.BlockEntityType;
import net.minecraft.world.level.block.sounds.BlockSoundSets;
import net.minecraft.world.level.material.PushReaction;
import net.neoforged.bus.api.EventPriority;
import net.neoforged.bus.api.IEventBus;
import net.neoforged.neoforge.capabilities.Capabilities;
import net.neoforged.neoforge.capabilities.RegisterCapabilitiesEvent;
import net.neoforged.neoforge.common.NeoForge;
import net.neoforged.neoforge.registries.DeferredHolder;
import net.neoforged.neoforge.registries.DeferredRegister;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackBlock;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackBlockEntity;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagBlock;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagBlockEntity;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagService;

import java.util.function.Supplier;

public class ModBlocks {
	private static final DeferredRegister.Blocks BLOCKS = DeferredRegister.createBlocks(SophisticatedBackpacks.MOD_ID);
	private static final DeferredRegister<BlockEntityType<?>> BLOCK_ENTITY_TYPES = DeferredRegister.create(BuiltInRegistries.BLOCK_ENTITY_TYPE,
			SophisticatedBackpacks.MOD_ID);

	private ModBlocks() {
	}

	public static final Supplier<BackpackBlock> BACKPACK = BLOCKS.registerBlock("backpack", BackpackBlock::new);
	public static final Supplier<BackpackBlock> COPPER_BACKPACK = BLOCKS.registerBlock("copper_backpack", BackpackBlock::new);
	public static final Supplier<BackpackBlock> IRON_BACKPACK = BLOCKS.registerBlock("iron_backpack", BackpackBlock::new);
	public static final Supplier<BackpackBlock> GOLD_BACKPACK = BLOCKS.registerBlock("gold_backpack", BackpackBlock::new);
	public static final Supplier<BackpackBlock> DIAMOND_BACKPACK = BLOCKS.registerBlock("diamond_backpack", BackpackBlock::new);
	public static final Supplier<BackpackBlock> NETHERITE_BACKPACK = BLOCKS.registerBlock("netherite_backpack",
			properties -> new BackpackBlock(1200, properties));
	public static final Supplier<SleepingBagBlock> SLEEPING_BAG = BLOCKS.registerBlock("sleeping_bag", properties -> new SleepingBagBlock(
			properties.strength(0.2F).sound(BlockSoundSets.WOOL).noOcclusion().noLootTable().pushReaction(PushReaction.POPPED)));
	public static final Supplier<BlockEntityType<SleepingBagBlockEntity>> SLEEPING_BAG_BLOCK_ENTITY = BLOCK_ENTITY_TYPES.register("sleeping_bag",
			() -> new BlockEntityType<>(SleepingBagBlockEntity::new, SLEEPING_BAG.get()));

	@SuppressWarnings("ConstantConditions") // no datafixer type needed
	public static final DeferredHolder<BlockEntityType<?>, BlockEntityType<BackpackBlockEntity>> BACKPACK_TILE_TYPE = BLOCK_ENTITY_TYPES.register("backpack",
			() -> new BlockEntityType<>(BackpackBlockEntity::new, BACKPACK.get(), COPPER_BACKPACK.get(), IRON_BACKPACK.get(), GOLD_BACKPACK.get(),
					DIAMOND_BACKPACK.get(), NETHERITE_BACKPACK.get()));

	public static void registerHandlers(IEventBus modBus) {
		BLOCKS.register(modBus);
		BLOCK_ENTITY_TYPES.register(modBus);
		NeoForge.EVENT_BUS.addListener(EventPriority.LOWEST, BackpackBlock::playerInteract);
		SleepingBagService.registerEvents();
		modBus.addListener(ModBlocks::registerCapabilities);
	}

	private static void registerCapabilities(RegisterCapabilitiesEvent event) {
		event.registerBlockEntity(Capabilities.Item.BLOCK, BACKPACK_TILE_TYPE.get(), BackpackBlockEntity::getExternalItemHandler);
		event.registerBlockEntity(Capabilities.Fluid.BLOCK, BACKPACK_TILE_TYPE.get(), BackpackBlockEntity::getExternalFluidHandler);
		event.registerBlockEntity(Capabilities.Energy.BLOCK, BACKPACK_TILE_TYPE.get(), BackpackBlockEntity::getExternalEnergyHandler);
	}
}
